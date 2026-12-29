{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

module Test.Consensus.PeerSimulator.Tests (
    TestKey
  , testSuite
  , tests
  ) where

import           Data.Aeson (ToJSON, FromJSON)
import           Ouroboros.Consensus.Block.Abstract (HasHeader, Header,
                     HeaderHash)
import           Ouroboros.Consensus.Util.Condense (Condense)
import           Test.Consensus.Genesis.Setup
import           Test.Consensus.Genesis.TestSuite
import qualified Test.Consensus.PeerSimulator.Tests.LinkedThreads as LinkedThreads
import qualified Test.Consensus.PeerSimulator.Tests.Rollback as Rollback
import qualified Test.Consensus.PeerSimulator.Tests.Timeouts as Timeouts
import           Test.Tasty
import           Test.Util.TestBlock (TestBlock)
import           Test.Consensus.PeerSimulator.StateView (Internals)

tests :: TestTree
tests = testGroup "PeerSimulator" $ toTestTree @TestBlock testSuite

-- | Each value of this type uniquely corresponds to a basic functionality test.
data TestKey = LinkedThreads !LinkedThreads.TestKey
             | Rollback !Rollback.TestKey
             | Timeouts !Timeouts.TestKey
  deriving stock (Show, Eq, Ord, Generic)
  deriving SmallKey via Generically TestKey
  deriving (ToJSON, FromJSON) via WrappedKeyType TestKey

instance KeyType TestKey where
  toKey = \case
    LinkedThreads k -> superKey "LinkedThreads" k
    Rollback k -> superKey "Rollback" k
    Timeouts k -> superKey "Timeouts" k

testSuite ::
  ( IssueTestBlock blk
  , HasHeader blk
  , HasHeader (Header blk)
  , Condense (HeaderHash blk)
  , Condense (Header blk)
  , Eq blk
  ) => TestSuite blk TestKey (Internals blk)
testSuite = mkTestSuite $ \case
  LinkedThreads k -> at LinkedThreads.testSuite k
  Rollback k -> at Rollback.testSuite k
  Timeouts k -> at Timeouts.testSuite k
