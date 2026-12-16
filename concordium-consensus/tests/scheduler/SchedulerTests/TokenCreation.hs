{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for creating PLTs.
module SchedulerTests.TokenCreation (tests) where

import qualified Codec.CBOR.Term as CBOR
import Data.Bool.Singletons
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Vector as Vec
import qualified SchedulerTests.Helpers as Helpers
import Test.HUnit
import Test.Hspec

import qualified Concordium.Crypto.DummyData as DummyData
import qualified Concordium.Crypto.SHA256 as Hash
import Concordium.ID.Types as ID
import qualified Concordium.Types.DummyData as DummyData
import qualified Concordium.Types.ProtocolLevelTokens.CBOR as CBOR
import Concordium.Types.Queries.Tokens
import Concordium.Types.Updates

import qualified Concordium.GlobalState.BlockState as BS
import qualified Concordium.GlobalState.DummyData as DummyData
import qualified Concordium.GlobalState.Persistent.Account as BS
import qualified Concordium.GlobalState.Persistent.BlobStore as Blob
import qualified Concordium.GlobalState.Persistent.BlockState as BS
import Concordium.Scheduler.ProtocolLevelTokens.Queries
import qualified Concordium.Scheduler.Runner as Runner
import Concordium.Scheduler.Types
import qualified Concordium.Scheduler.Types as Types

-- | Token module reference used for testing. Should be the same as 'tokenModuleV0Ref'.
testModuleRef :: TokenModuleRef
testModuleRef = TokenModuleRef $ read "5c5c2645db84a7026d78f2501740f60a8ccb8fae5c166dc2428077fd9a699a4a"

dummyAddress2 :: AccountAddress
dummyAddress2 = Helpers.accountAddressFromSeed 2

dummyTokenHolder :: TokenHolder
dummyTokenHolder = HolderAccount dummyAddress2

dummyCborAccountAddress :: CBOR.CborAccountAddress
dummyCborAccountAddress = CBOR.accountTokenHolder dummyAddress2

dummyCborAccountAddressShort :: CBOR.CborAccountAddress
dummyCborAccountAddressShort = CBOR.accountTokenHolderShort dummyAddress2

dummyAccount ::
    (IsAccountVersion av, Blob.MonadBlobStore m) =>
    m (BS.PersistentAccount av)
dummyAccount = Helpers.makeTestAccountFromSeed 20_000_000 1

dummyAccount2 ::
    (IsAccountVersion av, Blob.MonadBlobStore m) =>
    m (BS.PersistentAccount av)
dummyAccount2 = Helpers.makeTestAccountFromSeed 20_000_000 2

-- | Create initial block state
initialBlockState ::
    (IsProtocolVersion pv) =>
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockState =
    Helpers.createTestBlockStateWithAccountsM
        [ dummyAccount,
          dummyAccount2
        ]

initialBlockStateWithCustomKeys ::
    forall pv.
    (IsProtocolVersion pv, PVSupportsPLT pv) =>
    -- | Number of keys
    Int ->
    -- | Which key indices are authorized for CreatePLT
    [UpdateKeyIndex] ->
    -- | Threshold for CreatePLT
    UpdateKeysThreshold ->
    Helpers.PersistentBSM pv (BS.HashedPersistentBlockState pv)
initialBlockStateWithCustomKeys numKeys authorizedKeys threshold = do
    accounts <- sequence [dummyAccount, dummyAccount2]
    let auths0 = DummyData.dummyAuthorizations @(AuthorizationsVersionFor pv)
    let createPLT = AccessStructure (Set.fromList authorizedKeys) threshold
    let keys =
            UpdateKeysCollection
                { rootKeys = DummyData.dummyHigherLevelKeys,
                  level1Keys = DummyData.dummyHigherLevelKeys,
                  level2Keys =
                    auths0
                        { asKeys = Vec.fromList (DummyData.deterministicVK <$> [0 .. numKeys - 1]),
                          asCreatePLT = createPLT <$ asCreatePLT auths0
                        }
                }
    Helpers.createTestBlockStateWithAccountsAndKeys accounts keys

testCreatePLT :: forall pv. (IsProtocolVersion pv, PVSupportsPLT pv) => SProtocolVersion pv -> String -> Spec
testCreatePLT spv pvString = describe pvString $ do
    -- Test without initial supply
    it "Create PLT - no initial supply" $ do
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt1 st
                        return $ do
                            Helpers.assertSuccessWithEvents [TokenCreated{etcPayload = createPLT1}] result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                            assertEqual
                                "Token info"
                                ( Right $
                                    expectedTokenInfo
                                        plt1
                                        (expectModuleState params1)
                                        (TokenAmount 0 0)
                                )
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    -- P11 requires coin info on the initial governance account.
    it "Create PLT - initial supply - no coin info" $ do
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT2,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt2 st
                        return $
                            if demoteProtocolVersion spv >= P11
                                then do
                                    Helpers.assertUpdateFailureWithReason
                                        (TokenInitializeFailure "Could not decode token initialization parameters: map value for key Positive(1) not present and cannot be null")
                                        result
                                    assertEqual "PLT list" [] pltList
                                    assertEqual "Token info" (Left QTMEUnknownToken) tokenInfo
                                else do
                                    Helpers.assertSuccessWithEvents
                                        [ TokenCreated{etcPayload = createPLT2},
                                          TokenMint{etmTokenId = plt2, etmAmount = TokenAmount 10 0, etmTarget = dummyTokenHolder}
                                        ]
                                        result
                                    assertEqual "PLT list" [plt2] pltList
                                    assertEqual
                                        "Token info"
                                        ( Right $
                                            expectedTokenInfo
                                                plt2
                                                (expectModuleState params2)
                                                (TokenAmount 10 0)
                                        )
                                        tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    -- Tests initialization with as few parameters specified as possible
    it "Create PLT - minimal parameters" $ do
        let createPLT1MinimalParameters =
                Types.CreatePLT
                    { _cpltTokenModule = testModuleRef,
                      _cpltTokenId = plt1,
                      -- set parameters that are allowed to be not set to Nothing
                      _cpltInitializationParameters =
                        toTokenParam
                            params1
                                { CBOR.tipMintable = Nothing,
                                  CBOR.tipBurnable = Nothing,
                                  CBOR.tipDenyList = Nothing,
                                  CBOR.tipAllowList = Nothing
                                },
                      _cpltDecimals = 0
                    }

        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1MinimalParameters,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt1 st
                        return $ do
                            Helpers.assertSuccessWithEvents [TokenCreated{etcPayload = createPLT1MinimalParameters}] result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                            assertEqual
                                "Token info"
                                ( Right $
                                    expectedTokenInfo
                                        plt1
                                        ( expectModuleState
                                            params1
                                                { CBOR.tipMintable = Just False,
                                                  CBOR.tipBurnable = Just False,
                                                  CBOR.tipDenyList = Just False,
                                                  CBOR.tipAllowList = Just False
                                                }
                                        )
                                        (TokenAmount 0 0)
                                )
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    it "Create PLT - missing parameter" $ do
        let createPLT1MissingNameParameter =
                Types.CreatePLT
                    { _cpltTokenModule = testModuleRef,
                      _cpltTokenId = plt1,
                      _cpltInitializationParameters = toTokenParam params1{CBOR.tipName = Nothing},
                      _cpltDecimals = 0
                    }

        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1MissingNameParameter,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        tokenInfo <- queryTokenInfo plt1 st
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertUpdateFailureWithReason (TokenInitializeFailure "Token initialization parameters could not be deserialized: Token name is missing") result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                            assertEqual
                                "Token info"
                                (Left QTMEUnknownToken)
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    it "Create PLT - additional parameter" $ do
        let createPLT1AdditionalNameParameter =
                Types.CreatePLT
                    { _cpltTokenModule = testModuleRef,
                      _cpltTokenId = plt1,
                      _cpltInitializationParameters =
                        toTokenParam
                            params1
                                { CBOR.tipAdditional =
                                    Map.fromList
                                        [ ("_param1", CBOR.TString "extravalue1")
                                        ]
                                },
                      _cpltDecimals = 0
                    }

        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1AdditionalNameParameter,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt1 st
                        return $ do
                            Helpers.assertUpdateFailureWhere
                                ( \case
                                    TokenInitializeFailure _ -> return ()
                                    _ -> assertFailure "not TokenInitializeFailure"
                                )
                                result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                            assertEqual
                                "Token info"
                                (Left QTMEUnknownToken)
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    it "Create PLT - duplicate" $ do
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt1 st
                        return $ do
                            Helpers.assertSuccessWithEvents [TokenCreated{etcPayload = createPLT1}] result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                            assertEqual
                                "Token info"
                                ( Right $
                                    expectedTokenInfo
                                        plt1
                                        (expectModuleState params1)
                                        (TokenAmount 0 0)
                                )
                                tokenInfo
                    },
                  Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 2 createPLT1,
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt2 st
                        return $ do
                            Helpers.assertUpdateFailureWithReason (DuplicateTokenId plt1) result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                            assertEqual
                                "Token info"
                                (Left QTMEUnknownToken)
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
    it "Create PLT - multiple keys" $ do
        let numKeys = 3
            authorizedKeys = [1, 2]
            threshold = 2
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(1, DummyData.deterministicKP 1), (2, DummyData.deterministicKP 2)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertSuccessWithEvents [TokenCreated{etcPayload = createPLT1}] result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - additional authorized" $ do
        let numKeys = 3
            authorizedKeys = [1, 2]
            threshold = 1
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(1, DummyData.deterministicKP 1), (2, DummyData.deterministicKP 2)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertSuccessWithEvents [TokenCreated{etcPayload = createPLT1}] result
                            assertEqual
                                "PLT list"
                                [plt1]
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - incorrect signature" $ do
        let numKeys = 3
            authorizedKeys = [1, 2]
            threshold = 2
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(1, DummyData.deterministicKP 1), (2, DummyData.deterministicKP 23)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertUpdateFailureWithReason IncorrectSignature result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - incorrect key" $ do
        let numKeys = 3
            authorizedKeys = [1, 2]
            threshold = 1
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(0, DummyData.deterministicKP 0)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertUpdateFailureWithReason IncorrectSignature result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - additional unauthorized" $ do
        let numKeys = 3
            authorizedKeys = [0, 1]
            threshold = 1
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(1, DummyData.deterministicKP 1), (2, DummyData.deterministicKP 2)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertUpdateFailureWithReason IncorrectSignature result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - first unauthorized" $ do
        let numKeys = 3
            authorizedKeys = [1, 2]
            threshold = 1
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(0, DummyData.deterministicKP 0)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            assertEqual
                                "PLT list"
                                []
                                pltList
                            Helpers.assertUpdateFailureWithReason IncorrectSignature result
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - multiple keys - first incorrect key" $ do
        let numKeys = 3
            authorizedKeys = [0, 1, 2]
            threshold = 1
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction =
                        txCreatePLTWithKeys
                            1
                            createPLT1
                            [(0, DummyData.deterministicKP 1)],
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        return $ do
                            Helpers.assertUpdateFailureWithReason IncorrectSignature result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            (initialBlockStateWithCustomKeys numKeys authorizedKeys threshold)
            transactionsAndAssertions
    it "Create PLT - invalid module reference" $ do
        let invalidRef = TokenModuleRef (Hash.hash "invalid")
        let transactionsAndAssertions :: [Helpers.BlockItemAndAssertion pv]
            transactionsAndAssertions =
                [ Helpers.BlockItemAndAssertion
                    { biaaTransaction = txCreatePLT 1 createPLT1{_cpltTokenModule = invalidRef},
                      biaaAssertion = \result ust -> do
                        st <- BS.freezeBlockState ust
                        pltList <- queryPLTList st
                        tokenInfo <- queryTokenInfo plt1 st
                        return $ do
                            Helpers.assertUpdateFailureWithReason
                                (InvalidTokenModuleRef invalidRef)
                                result
                            assertEqual
                                "PLT list"
                                []
                                pltList
                            assertEqual
                                "Token info"
                                (Left QTMEUnknownToken)
                                tokenInfo
                    }
                ]
        Helpers.runSchedulerTestAssertIntermediateStates
            @pv
            Helpers.defaultTestConfig
            initialBlockState
            transactionsAndAssertions
  where
    txCreatePLTWithKeys ctSeqNumber createPLT ctKeys =
        Runner.ChainUpdateTx
            Runner.ChainUpdateTransaction
                { ctEffectiveTime = 0,
                  ctTimeout = DummyData.dummyMaxTransactionExpiryTime,
                  ctPayload = Types.CreatePLTUpdatePayload createPLT,
                  ..
                }
    txCreatePLT ctSeqNumber createPLT =
        txCreatePLTWithKeys
            ctSeqNumber
            createPLT
            [(0, DummyData.dummyAuthorizationKeyPair)]
    plt1 = Types.TokenId "PLT1"
    plt2 = Types.TokenId "PLT2"
    params1 =
        CBOR.TokenInitializationParameters
            { tipName = Just "Protocol-level token",
              tipMetadata = Just $ CBOR.createTokenMetadataUrl "https://plt.token",
              tipGovernanceAccount = Just dummyCborAccountAddress,
              tipAllowList = Just False,
              tipDenyList = Just False,
              tipInitialSupply = Nothing,
              tipMintable = Just True,
              tipBurnable = Just True,
              tipAdditional = Map.empty
            }
    toTokenParam = Types.rawCborFromBytes . CBOR.tokenInitializationParametersToBytes
    createPLT1 =
        Types.CreatePLT
            { _cpltTokenModule = testModuleRef,
              _cpltTokenId = plt1,
              _cpltInitializationParameters = toTokenParam params1,
              _cpltDecimals = 0
            }
    params2 =
        CBOR.TokenInitializationParameters
            { tipName = Just "Protocol-level token",
              tipMetadata = Just $ CBOR.createTokenMetadataUrl "https://plt.token",
              -- Uses cbor account address without coin info
              tipGovernanceAccount = Just dummyCborAccountAddressShort,
              tipAllowList = Just False,
              tipDenyList = Just False,
              -- Has initial supply
              tipInitialSupply = Just (TokenAmount 10 0),
              tipMintable = Just True,
              tipBurnable = Just True,
              tipAdditional = Map.empty
            }
    createPLT2 =
        Types.CreatePLT
            { _cpltTokenModule = testModuleRef,
              _cpltTokenId = plt2,
              _cpltInitializationParameters = toTokenParam params2,
              _cpltDecimals = 0
            }
    expectedTokenInfo tiTokenId tsModuleState tsTotalSupply =
        TokenInfo
            { tiTokenState =
                TokenState
                    { tsTokenModuleRef = _cpltTokenModule createPLT2,
                      tsDecimals = _cpltDecimals createPLT2,
                      ..
                    },
              ..
            }
    expectModuleState params =
        CBOR.tokenModuleStateToBytes $
            CBOR.TokenModuleState
                { tmsName = CBOR.tipName params,
                  tmsMetadata = CBOR.tipMetadata params,
                  tmsGovernanceAccount = CBOR.accountTokenHolder <$> CBOR.chaAccount <$> CBOR.tipGovernanceAccount params,
                  tmsPaused = Just False,
                  tmsAllowList = CBOR.tipAllowList params,
                  tmsDenyList = CBOR.tipDenyList params,
                  tmsMintable = CBOR.tipMintable params,
                  tmsBurnable = CBOR.tipBurnable params,
                  tmsAdditional = mempty
                }

tests :: Spec
tests =
    describe "Token creation" . sequence_ $
        Helpers.forEveryProtocolVersion testCases
  where
    testCases :: forall pv. (IsProtocolVersion pv) => SProtocolVersion pv -> String -> Spec
    testCases spv pvString = case sSupportsPLT (sAccountVersionFor spv) of
        STrue -> testCreatePLT spv pvString
        SFalse -> return ()
