{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of runtime copy metering. On protocols that have the appropriate costs, code
-- compiled to many copy operations should not fail when called. On protocols, where the cost
-- does not reflect the number of copy operations, the call should fail.
module SchedulerTests.SmartContracts.V1.CopyMetering (tests) where

import Control.Monad
import qualified Data.ByteString.Short as BSS
import Test.Hspec

import qualified Concordium.Crypto.SignatureScheme as SigScheme
import qualified Concordium.GlobalState.Persistent.BlockState as BS
import qualified Concordium.ID.Types as ID
import Concordium.Scheduler.DummyData
import Concordium.Scheduler.Runner
import qualified Concordium.Scheduler.Types as Types
import Concordium.Wasm
import qualified SchedulerTests.Helpers as Helpers

initialBlockState ::
    (Types.IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockState =
    Helpers.createTestBlockStateWithAccountsM
        [Helpers.makeTestAccountFromSeed 100_000_000 0]

accountAddress0 :: ID.AccountAddress
accountAddress0 = Helpers.accountAddressFromSeed 0

keyPair0 :: SigScheme.KeyPair
keyPair0 = Helpers.keyPairFromSeed 0

sourceFile :: FilePath
sourceFile = "../concordium-base/smart-contracts/testdata/contracts/v1/copy-runtime-metering.wasm"

-- Tests in this module use version 1, creating V1 instances.
wasmModVersion :: WasmVersion
wasmModVersion = V1

-- | Deploy, init and invoke @loop_local_set@. Expect 'Types.RuntimeFailure' if we are not on P10, where runtime copy metering is enabled,
-- and where the cost configuration has not yet been updated with non-zero costs of local set/tee.
testCopyCompiledFromLocalSetTee ::
    forall pv.
    (Types.IsProtocolVersion pv) =>
    Types.SProtocolVersion pv ->
    String ->
    Spec
testCopyCompiledFromLocalSetTee spv pvString =
    when (Types.supportsV1Contracts spv) $
        specify (pvString ++ ": Copy instructions in loop") $
            Helpers.runSchedulerTestAssertIntermediateStates
                @pv
                Helpers.defaultTestConfig
                initialBlockState
                transactionsAndAssertions
  where
    transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
    transactionsAndAssertions =
        [ Helpers.BlockItemAndAssertion
            { biaaTransaction =
                AccountTx $
                    TJSON
                        { payload = DeployModule wasmModVersion sourceFile,
                          metadata = makeDummyHeader accountAddress0 1 100_000,
                          keys = [(0, [(0, keyPair0)])]
                        },
              biaaAssertion = \result _ -> return $ Helpers.assertSuccess result
            },
          Helpers.BlockItemAndAssertion
            { biaaTransaction =
                AccountTx $
                    TJSON
                        { payload = InitContract 0 wasmModVersion sourceFile "init_copy_metering" "",
                          metadata = makeDummyHeader accountAddress0 2 100_000,
                          keys = [(0, [(0, keyPair0)])]
                        },
              biaaAssertion = \result _ -> return $ Helpers.assertSuccess result
            },
          Helpers.BlockItemAndAssertion
            { biaaTransaction =
                AccountTx $
                    TJSON
                        { payload = Update 0 (Types.ContractAddress 0 0) "copy_metering.loop_local_set" BSS.empty,
                          metadata = makeDummyHeader accountAddress0 3 100_000,
                          keys = [(0, [(0, keyPair0)])]
                        },
              biaaAssertion = \result _ ->
                return $
                    if Types.applyCopyMetering spv && not (isCSV2 (pvCostSemanticsVersion spv))
                        then Helpers.assertRejectWithReason Types.RuntimeFailure result
                        else Helpers.assertSuccess result
            }
        ]
    isCSV2 CSV2 = True
    isCSV2 _ = False

tests :: Spec
tests =
    describe "V1: Runtime copy metering, local set/tee instructions" $
        sequence_ $
            Helpers.forEveryProtocolVersion testCopyCompiledFromLocalSetTee
