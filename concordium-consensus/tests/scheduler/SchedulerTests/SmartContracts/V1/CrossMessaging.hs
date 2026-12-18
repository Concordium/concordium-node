{-# LANGUAGE GADTs #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | This module tests calling a V0 contract from a V1 contract and sending a message from a V0 to V1 contract.
module SchedulerTests.SmartContracts.V1.CrossMessaging (tests) where

import Test.HUnit (Assertion, assertEqual, assertFailure)
import Test.Hspec

import Control.Monad
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as BSS
import Data.Serialize (putByteString, putWord16le, putWord64le, runPut)
import Data.Word (Word64)

import qualified Concordium.Crypto.SignatureScheme as SigScheme
import qualified Concordium.GlobalState.BlockState as BS
import qualified Concordium.GlobalState.ContractStateV1 as StateV1
import qualified Concordium.GlobalState.Persistent.BlockState as BS
import qualified Concordium.ID.Types as ID
import Concordium.Scheduler.DummyData
import Concordium.Scheduler.Runner
import qualified Concordium.Scheduler.Types as Types
import Concordium.Wasm
import qualified SchedulerTests.Helpers as Helpers
import qualified SchedulerTests.SmartContracts.V1.InvokeHelpers as InvokeHelpers

initialBlockState ::
    (Types.IsProtocolVersion pv) =>
    Types.SProtocolVersion pv ->
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockState spv = do
    genesis <- Helpers.createTestBlockStateWithAccountsM [Helpers.makeTestAccountFromSeed 100_000_000 0]
    state <- BS.thawBlockState genesis
    -- Seed the counter before the proxy to preserve their addresses in the update parameter.
    (counterModule, stateWithCounterModule) <- InvokeHelpers.deployModuleV1 spv counterSourceFile state
    (_, stateWithCounter) <- InvokeHelpers.initContractV1 accountAddress0 (InitName "init_counter") (Parameter "") 0 stateWithCounterModule counterModule
    (proxyModule, stateWithProxyModule) <- InvokeHelpers.deployModuleV0 proxySourceFile stateWithCounter
    (_, stateWithProxy) <- InvokeHelpers.initContractV0 accountAddress0 (InitName "init_proxy") (Parameter "") 0 stateWithProxyModule proxyModule
    BS.freezeBlockState stateWithProxy

accountAddress0 :: ID.AccountAddress
accountAddress0 = Helpers.accountAddressFromSeed 0

keyPair0 :: SigScheme.KeyPair
keyPair0 = Helpers.keyPairFromSeed 0

counterSourceFile :: FilePath
counterSourceFile = "../concordium-base/smart-contracts/testdata/contracts/v1/call-counter.wasm"

proxySourceFile :: FilePath
proxySourceFile = "../concordium-base/smart-contracts/testdata/contracts/v1/send-message-v1.wasm"

-- This test sets up two contracts. The counter contract on address 0,0 and the
-- proxy contract on address 1,0. Then it invokes a single method on the counter
-- contract. That method calls the forward method on the proxy contract which
-- forwards the call to the inc method of the counter contract, which finally
-- increments the counter.
test1 ::
    forall pv.
    (Types.IsProtocolVersion pv) =>
    Types.SProtocolVersion pv ->
    Spec
test1 spv =
    when (Types.supportsV1Contracts spv) $
        specify (pvString ++ ": CrossMessaging via a proxy") $
            Helpers.runSchedulerTestAssertIntermediateStates
                @pv
                Helpers.defaultTestConfig
                (initialBlockState spv)
                transactionsAndAssertions
  where
    pvString = show (Types.demoteProtocolVersion spv)
    transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
    transactionsAndAssertions =
        [ Helpers.BlockItemAndAssertion
            { biaaTransaction =
                AccountTx $
                    TJSON
                        { payload = Update 0 (Types.ContractAddress 0 0) "counter.inc10nocheck" callArgs,
                          metadata = makeDummyHeader accountAddress0 1 700_000,
                          keys = [(0, [(0, keyPair0)])]
                        },
              biaaAssertion = \result state -> do
                doAssertState <- assertCounterState 10 state
                return $ do
                    Helpers.assertSuccess result
                    doAssertState
            }
        ]
    forwardParameter = runPut $ do
        putWord64le 0 -- index of the counter
        putWord64le 0 -- subindex of the counter contract
        putWord16le (fromIntegral (BSS.length "counter.inc"))
        putByteString "counter.inc" -- receive name, actions for V0 contracts must still use the full name
        putWord16le 0 -- length of parameter
    callArgs = BSS.toShort $ runPut $ do
        putWord64le 1 -- contract index (the proxy contract)
        putWord64le 0 -- contract subindex
        putWord16le (fromIntegral (BS.length forwardParameter)) -- length of parameter
        putByteString forwardParameter
        putWord16le (fromIntegral (BSS.length "forward"))
        putByteString "forward" -- entrypoint name, calls for V1 contracts use just the entrypoint name
        putWord64le 0 -- amount

    -- Check that the contract state contains n.
    assertCounterState ::
        Word64 ->
        BS.PersistentBlockState pv ->
        Helpers.PersistentBSM pv Assertion
    assertCounterState expectedCount blockState = do
        BS.bsoGetInstance blockState (Types.ContractAddress 0 0) >>= \case
            Nothing -> return $ assertFailure "Missing instance."
            Just (BS.InstanceInfoV0 _) -> return $ assertFailure "Expected V1 instance, but got V0."
            Just (BS.InstanceInfoV1 ii) -> do
                contractState <- BS.externalContractState $ BS.iiState ii
                -- the contract stores the state at key = [0u8; 8]
                maybeValue <- StateV1.lookupKey contractState (runPut (putWord64le 0))
                return $ case maybeValue of
                    Nothing -> assertFailure "Failed to find key [0,0,0,0,0,0,0,0]"
                    Just stateContents ->
                        assertEqual
                            ("State contains " ++ show expectedCount ++ ".")
                            (runPut (putWord64le expectedCount))
                            stateContents

tests :: Spec
tests =
    describe "V1: Counter with cross-messaging." $
        Helpers.forLatestProtocolVersion test1
