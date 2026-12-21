{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module SchedulerTests.SmartContracts.V0.Deprecation (tests) where

import Control.Monad.IO.Class (liftIO)
import Test.HUnit (assertEqual, assertFailure)

import qualified Concordium.GlobalState.BlockState as BS
import qualified Concordium.GlobalState.Wasm as GSWasm
import qualified Concordium.Scheduler as Scheduler
import Concordium.Scheduler.DummyData (makeDummyHeader)
import qualified Concordium.Scheduler.Runner as Runner
import qualified Concordium.Scheduler.Types as Types
import qualified Concordium.Wasm as Wasm

import qualified SchedulerTests.Helpers as Helpers
import qualified SchedulerTests.SmartContracts.V1.InvokeHelpers as InvokeHelpers
import Test.Hspec (Spec, specify)

legacySource, newV0Source :: FilePath
legacySource = "../concordium-base/smart-contracts/testdata/contracts/send-tokens-test.wasm"
newV0Source = "../concordium-base/smart-contracts/testdata/contracts/chain-meta-test.wasm"

sender :: Types.AccountAddress
sender = Helpers.accountAddressFromSeed 0

transaction :: Types.Nonce -> Runner.PayloadJSON -> Runner.TransactionJSON
transaction nonce payload =
    Runner.TJSON
        { Runner.payload = payload,
          Runner.metadata = makeDummyHeader sender nonce 100_000,
          Runner.keys = [(0, [(0, Helpers.keyPairFromSeed 0)])]
        }

tests :: Spec
tests = Helpers.forLatestProtocolVersion testV0Compatibility

testV0Compatibility :: forall pv. (Types.IsProtocolVersion pv) => Types.SProtocolVersion pv -> Spec
testV0Compatibility spv = specify (show (Types.demoteProtocolVersion spv) ++ " rejects new V0 deployments and initializations but still runs existing V0 instances") $
    Helpers.runTestBlockState @pv $ do
        genesis <- Helpers.createTestBlockStateWithAccountsM [Helpers.makeTestAccountFromSeed 1_000_000_000 0]
        initialState <- BS.thawBlockState genesis
        -- Seed legacy contracts without sending deploy or init transactions.
        (legacyModule, stateWithModule) <- InvokeHelpers.deployModuleV0 legacySource initialState
        let initName = Wasm.InitName "init_send"
        (legacyInstance, seededState) <- InvokeHelpers.initContractV0 sender initName (Wasm.Parameter "") 0 stateWithModule legacyModule
        before <- BS.freezeBlockState seededState
        moduleCountBefore <- BS.getModuleCount before
        instanceCountBefore <- length <$> BS.getContractInstanceList before

        creationTransactions <-
            liftIO $
                Runner.processUngroupedTransactions
                    [ transaction 1 (Runner.DeployModule Wasm.V0 newV0Source),
                      transaction 2 (Runner.InitContract 0 Wasm.V0 legacySource "init_send" "")
                    ]
        (creationResult, stateAfterRejections) <- Helpers.runScheduler Helpers.defaultTestConfig before creationTransactions
        after <- BS.freezeBlockState stateAfterRejections
        moduleCountAfter <- BS.getModuleCount after
        instanceCountAfter <- length <$> BS.getContractInstanceList after
        liftIO $ do
            let outcomes = map snd $ Helpers.getResults $ Scheduler.ftAdded $ Helpers.srTransactions creationResult
            case outcomes of
                [Types.TxReject deployReject, Types.TxReject initReject] -> do
                    assertEqual "V0 deployment rejection" Types.ModuleNotWF deployReject
                    assertEqual "V0 initialization rejection" (Types.InvalidInitMethod (GSWasm.miModuleRef (fst legacyModule)) initName) initReject
                _ -> assertFailure $ "Unexpected V0 creation outcomes: " ++ show outcomes
            assertEqual "The rejected deployment added no module" moduleCountBefore moduleCountAfter
            assertEqual "The rejected initialization added no instance" instanceCountBefore instanceCountAfter

        updateTransaction <- liftIO $ Runner.processUngroupedTransactions [transaction 3 (Runner.Update 11 legacyInstance "send.receive" "")]
        (updateResult, _) <- Helpers.runScheduler Helpers.defaultTestConfig after updateTransaction
        liftIO $
            Helpers.assertSuccessWhere
                ( \case
                    Types.Updated{Types.euAddress = address, Types.euContractVersion = version} : _ -> do
                        assertEqual "The existing V0 instance was updated" legacyInstance address
                        assertEqual "The updated instance is still V0" Wasm.V0 version
                    events -> assertFailure $ "Unexpected V0 update events: " ++ show events
                )
                updateResult
