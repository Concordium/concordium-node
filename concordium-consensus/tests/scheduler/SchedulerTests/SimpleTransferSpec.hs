{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- Testing the SimpleTransfer transaction.
NOTE: See also 'SchedulerTests.SimpleTransfersTest'.
-}
module SchedulerTests.SimpleTransferSpec (tests) where

import Test.HUnit
import Test.Hspec

import qualified Concordium.Crypto.SignatureScheme as SigScheme
import qualified Concordium.GlobalState.BlockState as BS
import qualified Concordium.GlobalState.Persistent.BlockState as BS
import Concordium.Scheduler.DummyData
import Concordium.Scheduler.Runner
import qualified Concordium.Scheduler.Types as Types
import Concordium.Types.ProtocolVersion
import Concordium.Wasm
import qualified SchedulerTests.Helpers as Helpers
import qualified SchedulerTests.SmartContracts.V1.InvokeHelpers as InvokeHelpers

initialBlockState ::
    (IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockState = do
    genesis <- Helpers.createTestBlockStateWithAccountsM [Helpers.makeTestAccountFromSeed 1_000_000_000 0]
    state <- BS.thawBlockState genesis
    -- Seed an existing V0 instance without submitting creation transactions.
    let sourceFile = "../concordium-base/smart-contracts/testdata/contracts/send-tokens-test.wasm"
    (legacyModule, stateWithModule) <- InvokeHelpers.deployModuleV0 sourceFile state
    (_, stateWithInstance) <- InvokeHelpers.initContractV0 accountAddress0 (InitName "init_send") (Parameter "") 0 stateWithModule legacyModule
    BS.freezeBlockState stateWithInstance

accountAddress0 :: Types.AccountAddress
accountAddress0 = Helpers.accountAddressFromSeed 0

keyPair0 :: SigScheme.KeyPair
keyPair0 = Helpers.keyPairFromSeed 0

updateTransaction :: TransactionJSON
updateTransaction =
    TJSON
        { payload = Update 11 (Types.ContractAddress 0 0) "send.receive" "",
          metadata = makeDummyHeader accountAddress0 1 70_000,
          keys = [(0, [(0, keyPair0)])]
        }

testCase0 ::
    forall pv.
    (Types.IsProtocolVersion pv) =>
    Types.SProtocolVersion pv ->
    Spec
testCase0 spv = specify
    (show (Types.demoteProtocolVersion spv) ++ ": Transfers from an existing V0 contract to an account.")
    $ do
        (result, doBlockStateAssertions) <-
            Helpers.runSchedulerTestTransactionJson
                Helpers.defaultTestConfig
                (initialBlockState @pv)
                (Helpers.checkReloadCheck checkState)
                [updateTransaction]
        Helpers.assertSuccessWithEvents
            [ Types.Updated
                { euAddress = Types.ContractAddress 0 0,
                  euInstigator = Types.AddressAccount accountAddress0,
                  euAmount = 11,
                  euMessage = Parameter "",
                  euReceiveName = ReceiveName "send.receive",
                  euContractVersion = V0,
                  euEvents = []
                },
              Types.Transferred
                { etFrom = Types.AddressContract (Types.ContractAddress 0 0),
                  etAmount = 11,
                  etTo = Types.AddressAccount accountAddress0
                }
            ]
            result
        doBlockStateAssertions
  where
    checkState ::
        Helpers.SchedulerResult (Types.TransactionOutcomesVersionFor pv) ->
        BS.PersistentBlockState pv ->
        Helpers.PersistentBSM pv Assertion
    checkState result state =
        -- NOTE: Could also check resulting balances on each affected account or contract, but
        -- the block state invariant at least tests that the total amount is preserved.
        Helpers.assertBlockStateInvariantsH state (Helpers.srExecutionCosts result)

tests :: Spec
tests =
    describe "SimpleTransfer from contract to account." $
        Helpers.forLatestProtocolVersion testCase0
