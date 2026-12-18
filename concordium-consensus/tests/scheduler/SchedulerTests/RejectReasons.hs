{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module SchedulerTests.RejectReasons (tests) where

import Test.HUnit
import Test.Hspec

import qualified Concordium.Crypto.SignatureScheme as SigScheme
import qualified Concordium.GlobalState.BlockState as BS
import qualified Concordium.GlobalState.Persistent.BlockState as BS
import qualified Concordium.Scheduler as Sch
import Concordium.Scheduler.DummyData
import Concordium.Scheduler.Runner
import qualified Concordium.Scheduler.Types as Types
import Concordium.Wasm (InitName (..), Parameter (..), ReceiveName (..), WasmVersion (..))
import qualified SchedulerTests.Helpers as Helpers
import qualified SchedulerTests.SmartContracts.V1.InvokeHelpers as InvokeHelpers

initialBlockState ::
    (Types.IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockState =
    Helpers.createTestBlockStateWithAccountsM
        [Helpers.makeTestAccountFromSeed 1_000_000_000 0]

stateWithInstance ::
    (Types.IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
stateWithInstance = do
    state <- BS.thawBlockState =<< initialBlockState
    (legacyModule, stateWithModule) <- InvokeHelpers.deployModuleV0 wasmPath state
    (_, seededState) <- InvokeHelpers.initContractV0 accountAddress0 (InitName "init_success") (Parameter "") 0 stateWithModule legacyModule
    BS.freezeBlockState seededState

accountAddress0 :: Types.AccountAddress
accountAddress0 = Helpers.accountAddressFromSeed 0

keyPair0 :: SigScheme.KeyPair
keyPair0 = Helpers.keyPairFromSeed 0

wasmPath :: String
wasmPath = "../concordium-base/smart-contracts/testdata/contracts/reject-reasons.wasm"

legacyInstance :: Types.ContractAddress
legacyInstance = Types.ContractAddress 0 0

-- A missing reject reason means the transaction must succeed.
initCases :: [(PayloadJSON, Maybe Types.RejectReason)]
initCases =
    [ (DeployModule V0 wasmPath, Nothing),
      (InitContract 0 V0 wasmPath "init_success" "", Nothing),
      (InitContract 0 V0 wasmPath "init_error_pos" "", Just Types.RuntimeFailure),
      (InitContract 0 V0 wasmPath "init_fail_minus2" "", Just (Types.RejectedInit (-2))),
      (InitContract 0 V0 wasmPath "init_fail_big" "", Just (Types.RejectedInit (-2_147_483_648)))
    ]

receiveCases :: [(PayloadJSON, Maybe Types.RejectReason)]
receiveCases =
    [ (Update 0 legacyInstance "success.receive_error_no_action" "", Just Types.RuntimeFailure),
      (Update 0 legacyInstance "success.receive_success" "", Nothing),
      (Update 0 legacyInstance "success.receive_error_pos" "", Just Types.RuntimeFailure),
      (Update 0 legacyInstance "success.receive_fail_minus5" "", rejectedReceive (-5) "success.receive_fail_minus5"),
      (Update 0 legacyInstance "success.receive_fail_big" "", rejectedReceive (-2_147_483_648) "success.receive_fail_big")
    ]
  where
    rejectedReceive reason name = Just (Types.RejectedReceive reason legacyInstance (ReceiveName name) (Parameter ""))

testRejectReasons ::
    forall pv.
    (Types.IsProtocolVersion pv) =>
    Types.SProtocolVersion pv ->
    String ->
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv) ->
    [(PayloadJSON, Maybe Types.RejectReason)] ->
    Spec
testRejectReasons spv label initialState cases =
    specify (show (Types.demoteProtocolVersion spv) ++ ": " ++ label) $ do
        (result, doBlockStateAssertions) <-
            Helpers.runSchedulerTestTransactionJson
                Helpers.defaultTestConfig
                initialState
                (Helpers.checkReloadCheck checkState)
                (zipWith transaction [1 ..] (map fst cases))
        let Sch.FilteredTransactions{..} = Helpers.srTransactions result
        assertEqual "There should be no failed transactions." [] ftFailed
        assertEqual "Transaction outcomes match the expected rejection reasons." (map snd cases) $
            map (rejectReason . snd) (Helpers.getResults ftAdded)
        doBlockStateAssertions
  where
    transaction nonce txPayload =
        TJSON
            { metadata = makeDummyHeader accountAddress0 nonce 100_000,
              payload = txPayload,
              keys = [(0, [(0, keyPair0)])]
            }
    rejectReason = \case
        Types.TxSuccess{} -> Nothing
        Types.TxReject reason -> Just reason

    checkState ::
        Helpers.SchedulerResult (Types.TransactionOutcomesVersionFor pv) ->
        BS.PersistentBlockState pv ->
        Helpers.PersistentBSM pv Assertion
    checkState result state = do
        hashedState <- BS.hashBlockState state
        doInvariantAssertions <-
            Helpers.assertBlockStateInvariants
                hashedState
                (Helpers.srExecutionCosts result)
        instances <- BS.getContractInstanceList hashedState
        return $ do
            doInvariantAssertions
            assertEqual "There should be 1 instance." 1 (length instances)

tests :: Spec
tests =
    describe "Testing error codes in rejected smart contracts." $ do
        -- P10 still runs V0 init entrypoints in initialization transactions.
        testRejectReasons Types.SP10 "V0 init rejection reasons" initialBlockState initCases
        Helpers.forLatestProtocolVersion $
            \spv -> testRejectReasons spv "V0 receive rejection reasons" stateWithInstance receiveCases
