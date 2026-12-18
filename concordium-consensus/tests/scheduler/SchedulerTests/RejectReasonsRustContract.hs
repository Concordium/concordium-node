{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module SchedulerTests.RejectReasonsRustContract (tests) where

import Lens.Micro.Platform ((&), (?~))
import Test.HUnit
import Test.Hspec

import qualified Concordium.Crypto.SignatureScheme as SigScheme
import Concordium.GlobalState.Account (auAmount, emptyAccountUpdate)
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

stateWithInstances ::
    (Types.IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
stateWithInstances = do
    state <- BS.thawBlockState =<< initialBlockState
    (legacyModule, stateWithModule) <- InvokeHelpers.deployModuleV0 wasmPath state
    let initName = InitName "init_error_codes"
    (_, stateWithFirst) <- InvokeHelpers.initContractV0 accountAddress0 initName (Parameter "") initialContractBalance stateWithModule legacyModule
    (_, stateWithSecond) <- InvokeHelpers.initContractV0 accountAddress0 initName (Parameter "") initialContractBalance stateWithFirst legacyModule
    -- Move the initial balances from the owner to the two seeded instances.
    fundedState <- BS.bsoModifyAccount stateWithSecond (emptyAccountUpdate 0 & auAmount ?~ Types.amountDiff 0 (2 * initialContractBalance))
    BS.freezeBlockState fundedState

accountAddress0 :: Types.AccountAddress
accountAddress0 = Helpers.accountAddressFromSeed 0

keyPair0 :: SigScheme.KeyPair
keyPair0 = Helpers.keyPairFromSeed 0

wasmPath :: String
wasmPath = "../concordium-base/smart-contracts/testdata/contracts/error_code/target/concordium/wasm32-unknown-unknown/release/error_code.wasm"

initialContractBalance :: Types.Amount
initialContractBalance = 7

firstAddress :: Types.ContractAddress
firstAddress = Types.ContractAddress 0 0

-- A missing reject reason means the transaction must succeed.
initCases :: [(PayloadJSON, Maybe Types.RejectReason)]
initCases =
    [(DeployModule V0 wasmPath, Nothing)]
        ++ zipWith rejectedInit [1 .. 6] [-1, -2, -2, -2, -3, -3]
        ++ replicate 2 (initialize initialContractBalance, Nothing)
  where
    initialize amount = InitContract amount V0 wasmPath "init_error_codes" ""
    rejectedInit amount reason = (initialize amount, Just (Types.RejectedInit reason))

receiveCases :: [(PayloadJSON, Maybe Types.RejectReason)]
receiveCases =
    [ rejectedReceive 1 "error_codes.receive" (-1),
      rejectedReceive 2 "error_codes.receive" (-2),
      rejectedReceive 3 "error_codes.receive" (-2),
      rejectedReceive 4 "error_codes.receive" (-2),
      rejectedReceive 0 "error_codes.receive2" (minBound + 2),
      rejectedReceive 0 "error_codes.receive3" (minBound + 1),
      -- The second instance forwards to the first, which supplies the rejection.
        ( Update 0 (Types.ContractAddress 1 0) "error_codes.receive_send" "",
          rejectReason "error_codes.receive2" (minBound + 2)
        )
    ]
  where
    rejectedReceive amount name reason = (Update amount firstAddress name "", rejectReason name reason)
    rejectReason name reason = Just (Types.RejectedReceive reason firstAddress (ReceiveName name) (Parameter ""))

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
            assertEqual "There should be 2 instances." 2 (length instances)

tests :: Spec
tests =
    describe "Testing error codes in Rust smart contracts." $ do
        -- P10 still runs V0 init entrypoints in initialization transactions.
        testRejectReasons Types.SP10 "Rust V0 init rejection reasons" initialBlockState initCases
        Helpers.forLatestProtocolVersion $
            \spv -> testRejectReasons spv "Rust V0 receive rejection reasons" stateWithInstances receiveCases
