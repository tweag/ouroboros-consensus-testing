{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | A 'TestSuite' data structure for quick access to 'ConformanceTest' values.
-- It encodes a hierarchical nested structure allowing it to compile into a
-- tasty 'TestTree'.
-- It's purpose is interfacing between property test execution and the
-- conformance testing harness.
module Test.Consensus.Genesis.TestSuite (
    -- * 'SmallKey' class
    --
    -- $deriveSmallkey
    Generic
  , Generically (..)
  , SmallKey
    -- * 'TestSuite' API
  , TestSuite
  , at
  , getTest
  , group
  , grouping
  , mkTestSuite
  , newTestSuite
  , suiteKeys
  , toTestTree
    -- * Key type rendering and serialization
  , Key
  , KeyType (..)
  , keyName
  , makeKey
  , parseJSONKeyType
  , superKey
  , toJSONKeyType
    -- * Deriving via support
  , WrappedKeyType(..)
  ) where

import           Data.Aeson (FromJSON (..), ToJSON (..), Value)
import qualified Data.Aeson.Types as Aeson
import           Data.Coerce (coerce)
import           Data.Foldable (toList)
import           Data.List (intercalate)
import           Data.Map.Monoidal (MonoidalMap)
import qualified Data.Map.Monoidal as MMap
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Monoid (Endo (..))
import           GHC.Generics (Generic, Generically (..))
import           Ouroboros.Consensus.Block (BlockSupportsDiffusionPipelining,
                     ConvertRawHash, Header)
import           Ouroboros.Consensus.Config.SupportsNode (ConfigSupportsNode)
import           Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory)
import           Ouroboros.Consensus.Ledger.Basics (LedgerState)
import           Ouroboros.Consensus.Ledger.Inspect (InspectLedger)
import           Ouroboros.Consensus.Ledger.SupportsProtocol
                     (LedgerSupportsProtocol)
import           Ouroboros.Consensus.Storage.ChainDB (SerialiseDiskConstraints)
import           Ouroboros.Consensus.Storage.LedgerDB.API
                     (CanUpgradeLedgerTables)
import           Ouroboros.Consensus.Util.Condense (Condense, CondenseList)
import           Ouroboros.Network.Util.ShowProxy (ShowProxy)
import           Test.Consensus.Genesis.Setup (ConformanceTest (..),
                     runConformanceTest)
import           Test.Consensus.Genesis.TestSuite.SmallKey
import           Test.Consensus.PeerSimulator.StateView (StateView, Internals)
import           Test.Consensus.PointSchedule (HasPointScheduleTestParams)
import           Test.Consensus.PointSchedule.NodeState (NodeState)
import           Test.Tasty (TestTree, testGroup)
import           Test.Util.TersePrinting (Terse)

{-------------------------------------------------------------------------------
  Key type rendering and serialization
-------------------------------------------------------------------------------}

-- | A typeclass for types used as structured test keys.
-- Instances convert a domain-specific key type @k@ into a 'Key'.
class KeyType k where
   toKey :: k -> Key

-- | A structured test key representation to produce a stable, human-readable
-- hierarchical name for a test, suitable for rendering and JSON serialization.
--
-- Keys can be nested by combining them with '<>'.
newtype Key = Key {getKeySegments :: [String]}
  deriving newtype (Eq, Semigroup, Monoid)

instance ToJSON Key where
  toJSON = toJSON . getKeySegments

instance FromJSON Key where
  parseJSON = fmap Key . parseJSON

-- | Serialize a 'KeyType' to JSON by means of the 'Key' representation of its value.
toJSONKeyType :: KeyType key => key -> Value
toJSONKeyType = toJSON . toKey

-- | Parse a JSON 'Value' as a 'SmallKey' by comparing it against the 'Key'
-- representation of all its values.
parseJSONKeyType :: (KeyType key, SmallKey key) => Value -> Aeson.Parser key
parseJSONKeyType v = do
  key <- parseJSON v
  case filter (\k -> toKey k == key) getAllKeys of
    [k] -> pure k
    []  -> fail $ "parseJSONKeyType: unknown key " <> renderKeyName key
    _   -> fail $ "parseJSONKeyType: ambiguous key " <> renderKeyName key

-- | Helper newtype for deriving via of 'ToJSON' and 'FromJSON' in terms of the
-- 'KeyType' class.
newtype WrappedKeyType a = WrappedKeyType { getWrappedKeyType :: a }

instance KeyType a => ToJSON (WrappedKeyType a) where
  toJSON = coerce $ toJSONKeyType @a

instance (KeyType a, SmallKey a) => FromJSON (WrappedKeyType a) where
  parseJSON = coerce $ parseJSONKeyType @a

-- | Create a 'Key' from a 'String'.
makeKey :: String -> Key
makeKey = Key . pure

-- | Render a 'Key' as a human-readable string.
renderKeyName :: Key -> String
-- Produce a dot-separated string, e.g. @"group.subgroup.case"@.
renderKeyName = intercalate "." . getKeySegments

-- | Render the name of a 'KeyType' value as a human-readable string.
keyName :: KeyType k => k -> String
keyName = renderKeyName . toKey

-- | Nest a key under a named group.
--
-- Useful for grouping related test keys under a common prefix.
superKey :: KeyType k => String -> k -> Key
superKey name x = makeKey name <> toKey x

{-------------------------------------------------------------------------------
  TestSuite API
-------------------------------------------------------------------------------}

data TestSuiteData blk t = TestSuiteData
  { -- | A prefix representing a path through the test group tree.
    -- The convention is to nest by appending, i.e. the head of the prefix
    -- corresponds to the top-level test group.
    tsPrefix :: [String]

    -- | The test itself.
  , tsTest   :: ConformanceTest blk t
  }

-- | A @TestSuite blk key@ contains one 'ConformanceTest'@blk@ for each @key@.
newtype TestSuite blk key t = TestSuite (Map key (TestSuiteData blk t))

-- | Build a 'TestSuite' by looking 'at' 'TestSuiteData', allowing to preserve the
-- hierarchical structure of a previously constructed 'TestSuite'.
--
-- See NOTE [DeriveSmallKey]
--
mkTestSuite :: (Ord key, SmallKey key)
                 => (key -> TestSuiteData blk t)
                 -> TestSuite blk key t
mkTestSuite toData =
  TestSuite . Map.fromList . fmap ((,) <$> id <*> toData) $ getAllKeys

-- | Build a 'TestSuite' from a function mapping a @key@ type to 'ConformanceTest'
-- making all tests top-level.
--
-- See NOTE [DeriveSmallKey]
--
newTestSuite :: (Ord key, SmallKey key)
            => (key -> ConformanceTest blk t)
            -> TestSuite blk key t
newTestSuite toConformanceTest =
  let toData k = TestSuiteData { tsPrefix = []
                               , tsTest = toConformanceTest k
                               }
   in mkTestSuite toData

-- $deriveSmallKey
--
-- NOTE [DeriveSmallKey]
-- The 'SmallKey' constraint on 'TestSuite' @key@s is meant to be derived
-- @via Generically@ only; because of this, some its class methods are not
-- exported to prevent users of this class from instantiating it for large
-- finite data types (such as 'Int' or 'Word32'), which are likely to flood the
-- memory when constructing a 'TestSuite' because 'allKeys' are used
-- operationally to drive its exhaustive construction. As precaution, product
-- and syntactically-recursive types are forbidden from instanciating it and
-- some large types have been explicitly black-listed.
--
-- The rationale behind the enforced restrictions is that @keys@ are expected
-- to be constructed /primarily/ from user defined enumeration types (i.e.
-- coproducts of nullary constructors) corresponding to single tests
-- module wise, but this is not a hard requirement. For instance, keys can be
-- aggregated into higher order types to define hierarchical 'TestSuite's
-- by means of 'mkTestSuite' and 'at'.

at :: Ord key => TestSuite blk key t -> key ->  TestSuiteData blk t
at (TestSuite m) k = case Map.lookup k m of
  Just t  -> t
  Nothing -> error "TestSuite.at: Impossible! A TestSuite is a total map."

getTest :: TestSuiteData blk t -> ConformanceTest blk t
getTest = tsTest

-- | Appends the given string to the prefix of all tests in the 'TestSuite',
-- effectively grouping them on a `TestTree` of the given name when compiled.
group :: String -> TestSuite blk key t -> TestSuite blk key t
group name = grouping (const name)

-- | A more general version of 'group' that allows to group tests by a key
-- specific prefix.
grouping :: (key -> String) -> TestSuite blk key t -> TestSuite blk key t
grouping f (TestSuite m) =
  TestSuite $
    Map.mapWithKey
      (\k testData -> testData{tsPrefix = f k : tsPrefix testData})
      m

-- | Produce the list of test keys contained in a 'TestSuite'.
suiteKeys :: TestSuite blk key t -> [key]
suiteKeys (TestSuite m) = Map.keys m

{-------------------------------------------------------------------------------
   Compile a TestSuite into a TestTree
-------------------------------------------------------------------------------}

-- | Intermediary representation for a 'TestSuite' to be compiled into a 'TestTree'.
data TestTrie = TestTrie
  { _here     :: ![TestTree] -- ^ Top level tests (whose prefix ends here).
  , _children :: !(MonoidalMap String TestTrie) -- ^ Grouped tests correspond to prefix maps.
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically TestTrie)

-- | Create a 'TestTrie' with a single value.
mkTestTrie :: [String] -> TestTree -> TestTrie
mkTestTrie pfs t =
  let nest :: String -> Endo TestTrie
      nest pf = Endo $ \tt -> TestTrie [] (MMap.singleton pf tt)
      leaf = TestTrie [t] mempty
  in appEndo (foldMap nest pfs) leaf

-- | Fold a 'TestTrie' into a list of 'TestTree's by recursively
-- rendering each trie node as a 'testGroup'.
render :: TestTrie -> [TestTree]
render (TestTrie here children) =
  here <>
    fmap
      (\(p,tt) -> testGroup p (render tt))
      (MMap.toList children)

-- | Compile a 'TestSuite' into a list of tasty 'TestTree'.
toTestTree ::
  ( Condense (StateView blk (Internals blk))
  , CondenseList (NodeState blk)
  , ShowProxy blk
  , ShowProxy (Header blk)
  , ConfigSupportsNode blk
  , LedgerSupportsProtocol blk
  , SerialiseDiskConstraints blk
  , BlockSupportsDiffusionPipelining blk
  , InspectLedger blk
  , HasHardForkHistory blk
  , ConvertRawHash blk
  , CanUpgradeLedgerTables (LedgerState blk)
  , HasPointScheduleTestParams blk
  , Eq (Header blk)
  , Eq blk
  , Terse blk
  , Condense (NodeState blk)
  ) =>
  TestSuite blk key (Internals blk) -> [TestTree]
toTestTree (TestSuite m) =
  render $ mconcat $ do
    TestSuiteData {tsPrefix, tsTest} <- toList m
    pure $ mkTestTrie tsPrefix $ runConformanceTest tsTest
