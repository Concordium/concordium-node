{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
-- We suppress redundant constraint warnings since GHC does not detect when a constraint is used
-- for pattern matching. (See: https://gitlab.haskell.org/ghc/ghc/-/issues/20896)
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- |
-- The scheduler executes transactions (including credential deployment), updating the current block state.
-- It can
--
--   * Execute a given list of transactions until failure ('runTransactions' / 'execTransactions'), used to execute a given block.
--   * Select transactions to create a new block ('filterTransactions').
--
-- = Processing of transactions
--
--   * Processing happens in the 'SchedulerMonad'.
--
--   * The processing of a transaction can end in three different ways (see also 'TxResult'):
--
--      1. The transaction is invalid and can not be part of a block. The block state is thus not
--         changed. This can for example be because the transaction has an invalid
--         header (e.g. incorrect signatures). For all possible kinds of this failure see 'FailureKind'.
--      2. The transaction is valid and can be part of a block. The block state is updated with the effects
--         of the transaction, including the sender being charged for execution. A 'ValidResult' is
--         returned.
--
--          2a. The transaction is executed successfully - 'TxSuccess' with a list of events is returned.
--
--          2b. Execution of the transaction fails - 'TxReject' with the reason (see 'RejectReason')
--              is returned.
--              This can for example happen when the deposited energy is not sufficient to cover the
--              execution cost of the transaction ('OutOfEnergy') or some specific conditions of the
--              respective transaction are not satisfied.
module Concordium.Scheduler (
    filterTransactions,
    runTransactions,
    execTransactions,
    CheckHeaderResult,
    CheckHeaderResult' (..),
    dispatchTransactionBody,
    handleContractUpdateV1,
    handleContractUpdateV0,
    checkAndGetBalanceInstanceV1,
    checkAndGetBalanceInstanceV0,
    checkAndGetBalanceAccountV1,
    checkAndGetBalanceAccountV0,
    getCurrentContractInstanceTicking,
    FilteredTransactions (..),
) where

import qualified Concordium.GlobalState.Wasm as GSWasm
import Concordium.Scheduler.Environment
import Concordium.Scheduler.Types
import qualified Concordium.Scheduler.WasmIntegration as WasmV0
import qualified Concordium.Scheduler.WasmIntegration.V1 as WasmV1
import Concordium.TimeMonad
import qualified Concordium.Wasm as Wasm
import Data.Bool.Singletons
import qualified Data.ByteString as BS
import qualified Data.Serialize as S
import Data.Time

import qualified Concordium.ID.Account as AH
import qualified Concordium.ID.Types as ID
import qualified Concordium.Utils.Serialization as S

import qualified Concordium.Cost as Cost
import Concordium.Crypto.EncryptedTransfers
import qualified Concordium.GlobalState.BakerInfo as BI
import Concordium.GlobalState.BlockState (
    AccountAllowance (..),
    AccountOperations (..),
    BlockStateOperations,
    ContractStateOperations (..),
    InstanceInfoType (..),
    InstanceInfoTypeV (..),
    ModuleQuery (..),
    NewInstanceData (..),
 )
import qualified Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens as Token
import Concordium.GlobalState.Types

import Concordium.Logger
import Control.Applicative
import Control.Monad
import Control.Monad.Except
import Control.Monad.Trans.Class
import Data.Function (on)
import Data.List (find)
import qualified Data.Map.Strict as OrdMap
import Data.Maybe
import Data.Ord
import qualified Data.Set as Set

import qualified Concordium.Crypto.BlsSignature as Bls
import qualified Concordium.Crypto.Ed25519Signature as Ed25519
import qualified Concordium.Crypto.Proofs as Proofs
import qualified Concordium.Crypto.SignatureScheme as SigScheme
import qualified Concordium.TransactionVerification as TVer
import qualified Concordium.Types.ProtocolLevelTokens.CBOR as PLTTypes

import Lens.Micro.Platform

import qualified Concordium.GlobalState.ContractStateV1 as StateV1
import Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens (PLTConfiguration (..))
import Concordium.Scheduler.ProtocolLevelTokens.KernelImplementation (PLTExecutionError (..))
import qualified Concordium.Scheduler.ProtocolLevelTokens.Module as TokenModule
import qualified Concordium.Scheduler.ProtocolLevelTokens.RustPLTScheduler as RustScheduler
import Concordium.Scheduler.WasmIntegration.V1 (ReceiveResultData (rrdCurrentState))
import Concordium.Types.Accounts
import Concordium.Types.Option
import Concordium.Wasm (IsWasmVersion)
import qualified Concordium.Wasm as GSWasm
import Data.Either (isLeft)
import Data.Proxy
import Prelude hiding (exp, mod)

-- | The result type of 'checkHeader', parametrised by the account type.
data CheckHeaderResult' acct = CheckHeaderResult
    { -- | The sender account for the transaction.
      chrSenderAccount :: !acct,
      -- | The account that is paying the transaction fees for the transaction.
      --  For a sponsored transaction, this is the sponsor. Otherwise, it is the sender.
      chrPayerAccount :: !acct,
      -- | The energy cost to charge for checking the header.
      chrCheckHeaderCost :: !Energy
    }

-- | The result type of 'checkHeader', parameterised by the monad.
type CheckHeaderResult m = CheckHeaderResult' (IndexedAccount m)

-- | The function asserts the following
--   * if the transaction is an 'AccountTransactionV1', then the protocol version supports sponsored transactions.
--   * the transaction has a valid sender,
--   * the amount corresponding to the deposited energy is on the sender/sponsor account,
--   * the transaction is not expired,
--   * the transaction nonce is the sender account's next nonce,
--   * the transaction is signed with the sender and optionally sponsor account's verification keys.
--  "Valid sender" means that the sender account exists and has at least one valid credential,
--  where currently valid means non-expired.
--
--  Throws 'Nothing' if the remaining block energy is not sufficient to cover the cost of checking the
--  header and @Just fk@ if any of the checks fail, with the respective 'FailureKind'.
--
--  Important! If @mVerRes@ is `Just VerificationResult` then it MUST be the `VerificationResult` matching the provided transaction.
--
--  Returns the sender account and the cost to be charged for checking the header.
checkHeader ::
    forall msg m.
    (TransactionData msg, BlockStateOperations m) =>
    msg ->
    Maybe TVer.VerificationResult ->
    ExceptT (Maybe FailureKind) (SchedulerT m) (CheckHeaderResult m)
checkHeader meta mVerRes = do
    case sSupportsSponsoredTransactions (protocolVersion @(MPV m)) of
        SFalse
            | transactionIsExtended meta ->
                throwError $ Just NotSupportedAtCurrentProtocolVersion
        _ -> return ()
    unless (validatePayloadSize (protocolVersion @(MPV m)) (thPayloadSize (transactionHeader meta))) $ throwError $ Just InvalidPayloadSize
    -- Before even checking the header we calculate the cost that will be charged for this
    -- and check that at least that much energy is deposited and remaining from the maximum block energy.
    let cost = transactionBaseCost meta
    remainingBlockEnergy <- lift getRemainingEnergy
    -- check that enough energy is remaining for the block.
    unless (remainingBlockEnergy >= cost) $ throwError Nothing

    -- check that the transaction is not expired
    cm <- lift getChainMetadata
    when (transactionExpired (thExpiry $ transactionHeader meta) $ slotTime cm) $ throwError . Just $ ExpiredTransaction

    let senderAddr = transactionSender meta
    -- Check that the sender is present on the chain.
    senderAccount <-
        lift (getStateAccount senderAddr) >>= \case
            Nothing -> throwError (Just $ UnknownAccount senderAddr)
            Just senderAccount -> return senderAccount
    -- Check that the sponsor (if any) is present on the chain.
    -- If there is no sponsor, payerAccount will be the senderAccount.
    payerAccount <- case transactionSponsor meta of
        Nothing -> return senderAccount
        Just sponsorAddr ->
            lift (getStateAccount sponsorAddr) >>= \case
                Nothing -> throwError (Just $ UnknownAccount sponsorAddr)
                Just sponsorAccount -> return sponsorAccount
    -- The sender exists and thus we continue verifying the transaction.

    -- We check if we previously have deemed the transaction valid and check if the
    -- current account information matches with one at the point of verification.
    -- Also we check that the nonce is valid and that the sender has enough funds to cover his transfer.
    let bodyHash = transactionSignHashToByteString (transactionSignHash meta)
        -- Raise an error if the account keys have changed since the previous verification and
        -- the signature cannot be verified with the updated keys.
        validateAccountKeys account expectedKeys signature = do
            actualKeys <- lift (TVer.getAccountVerificationKeys (snd account))
            unless (ID.matchesAccountInformation actualKeys expectedKeys) $ do
                -- The account keys have changed, so we re-verify the signature.
                -- Note, the keys changing does not automatically mean the signature is invalid,
                -- since it could be a subset of keys that have not changed.
                unless (verifyAccountSignature bodyHash (tsSignatures signature) actualKeys) $
                    throwError (Just IncorrectSignature)
        -- Raise an error if the sender's nonce is incorrect or the payer has insufficient funds.
        checkNonceAndFunds = do
            -- Check that the sender's nonce is OK.
            nextNonce <- lift (TVer.getNextAccountNonce (snd senderAccount))
            let nonce = transactionNonce meta
            unless (nonce == nextNonce) $ throwError (Just $ NonSequentialNonce nonce)
            -- Check that the payer account still has enough funds to cover the deposit
            amnt <- lift (TVer.getAccountAvailableAmount (snd payerAccount))
            depositedAmount <- lift (TVer.energyToCcd (transactionGasAmount meta))
            unless (depositedAmount <= amnt) $ throwError $ Just InsufficientFunds
    case mVerRes of
        Just (TVer.Ok (TVer.NormalTransactionSuccess keysHash _))
            | Nothing <- transactionSponsorSignature meta -> do
                validateAccountKeys senderAccount keysHash (transactionSignature meta)
                checkNonceAndFunds
        Just (TVer.Ok (TVer.ExtendedTransactionSuccess{sponsorKeysHash = Absent, ..}))
            | Nothing <- transactionSponsorSignature meta -> do
                validateAccountKeys senderAccount senderKeysHash (transactionSignature meta)
                checkNonceAndFunds
        Just (TVer.Ok (TVer.ExtendedTransactionSuccess{sponsorKeysHash = Present sponsorHash, ..}))
            | Just sponsorSig <- transactionSponsorSignature meta -> do
                validateAccountKeys senderAccount senderKeysHash (transactionSignature meta)
                validateAccountKeys payerAccount sponsorHash sponsorSig
                checkNonceAndFunds
        -- An invalid verification result or `Nothing` was supplied to this function.
        -- In either case we verify the transaction now.
        -- Note: we do not have special handling for 'TVer.TrustedSuccess'.
        -- Since the case is uncommon, it is reasonable to redo the verification.
        _ -> do
            -- Although the transaction may be a normal (non-extended) transaction, we verify it
            -- as an extended transaction, which should produce the same result
            newVerRes <- lift (TVer.verifyExtendedTransaction meta)
            case checkTransactionVerificationResult newVerRes of
                Left failure -> throwError . Just $ failure
                Right _ -> return ()
    return (CheckHeaderResult senderAccount payerAccount cost)

-- | Maps transaction verification results into Either `FailureKind`s. or `OkResult`s
checkTransactionVerificationResult :: TVer.VerificationResult -> Either FailureKind TVer.OkResult
-- 'Ok' mappings
checkTransactionVerificationResult (TVer.Ok res) = Right res
-- 'MaybeOK' mappings
checkTransactionVerificationResult (TVer.MaybeOk (TVer.CredentialDeploymentInvalidIdentityProvider ipid)) = Left $ NonExistentIdentityProvider ipid
checkTransactionVerificationResult (TVer.MaybeOk TVer.CredentialDeploymentInvalidAnonymityRevokers) = Left UnsupportedAnonymityRevokers
checkTransactionVerificationResult (TVer.MaybeOk (TVer.ChainUpdateInvalidNonce expectedSequenceNumber)) = Left $ NonSequentialNonce expectedSequenceNumber
checkTransactionVerificationResult (TVer.MaybeOk TVer.ChainUpdateInvalidSignatures) = Left IncorrectSignature
checkTransactionVerificationResult (TVer.MaybeOk (TVer.NormalTransactionInvalidSender aaddr)) = Left $ UnknownAccount aaddr
checkTransactionVerificationResult (TVer.MaybeOk (TVer.NormalTransactionInvalidNonce nonce)) = Left $ NonSequentialNonce nonce
checkTransactionVerificationResult (TVer.MaybeOk TVer.NormalTransactionInvalidSignatures) = Left IncorrectSignature
checkTransactionVerificationResult (TVer.MaybeOk TVer.NormalTransactionInsufficientFunds) = Left InsufficientFunds
checkTransactionVerificationResult (TVer.MaybeOk TVer.NormalTransactionEnergyExceeded) = Left ExceedsMaxBlockEnergy
checkTransactionVerificationResult (TVer.MaybeOk (TVer.ExtendedTransactionInvalidSponsor aaddr)) = Left $ UnknownAccount aaddr
-- 'NotOk' mappings
checkTransactionVerificationResult (TVer.NotOk (TVer.CredentialDeploymentDuplicateAccountRegistrationID regId)) = Left $ DuplicateAccountRegistrationID regId
checkTransactionVerificationResult (TVer.NotOk TVer.CredentialDeploymentInvalidSignatures) = Left AccountCredentialInvalid
checkTransactionVerificationResult (TVer.NotOk TVer.CredentialDeploymentExpired) = Left AccountCredentialInvalid
checkTransactionVerificationResult (TVer.NotOk (TVer.ChainUpdateSequenceNumberTooOld nonce)) = Left $ NonSequentialNonce nonce
checkTransactionVerificationResult (TVer.NotOk TVer.ChainUpdateEffectiveTimeBeforeTimeout) = Left InvalidUpdateTime
checkTransactionVerificationResult (TVer.NotOk TVer.NormalTransactionDepositInsufficient) = Left DepositInsufficient
checkTransactionVerificationResult (TVer.NotOk (TVer.NormalTransactionDuplicateNonce nonce)) = Left $ NonSequentialNonce nonce
checkTransactionVerificationResult (TVer.NotOk TVer.Expired) = Left ExpiredTransaction
checkTransactionVerificationResult (TVer.NotOk TVer.InvalidPayloadSize) = Left InvalidPayloadSize
checkTransactionVerificationResult (TVer.NotOk TVer.ChainUpdateEffectiveTimeNonZeroForCreatePLT) = Left InvalidUpdateTime
checkTransactionVerificationResult (TVer.NotOk TVer.SponsoredTransactionMissingSponsor) = Left MissingSponsorAccount
checkTransactionVerificationResult (TVer.NotOk TVer.SponsoredTransactionMissingSponsorSignature) = Left MissingSponsorSignature

-- | Execute a transaction on the current block state, charging valid accounts
-- for the resulting energy cost.
--
-- First checks the meta data in the header of the transaction, then decodes the
-- payload and lets the respective handler execute the actual transaction.
--
-- The payload is accompanied by its `VerificationResult` from when the transaction was received.
-- As per above the transaction is verified prior to execution.
-- This verification process is leveraged by this accompanying `VerificationResult`.
-- Hence if the transaction has been successfully verified already then some verification steps
-- can be skipped.
--
-- Returns
--
-- * @Nothing@ if the transaction would exceed the remaining block energy.
-- * @Just result@ if the transaction failed ('TxInvalid') or was successfully committed
--  ('TxValid', with either 'TxSuccess' or 'TxReject').
dispatch ::
    forall msg m.
    (TransactionData msg, BlockStateOperations m) =>
    (msg, Maybe TVer.VerificationResult) -> SchedulerT m (Maybe (TxResult (TransactionOutcomesVersionFor (MPV m))))
dispatch (msg, mVerRes) = do
    validMeta <- runExceptT (checkHeader msg mVerRes)
    case validMeta of
        Left (Just fk) -> return $ Just (TxInvalid fk)
        Left Nothing -> return Nothing
        Right checkHeaderRes -> do
            res <- dispatchTransactionBody msg checkHeaderRes
            case res of
                -- The remaining block energy is not sufficient for the handler to execute the transaction.
                Nothing -> return Nothing
                Just summary -> return $ Just $ TxValid summary

-- | Execute a transaction on the current block state, charging the sender account for the
-- resulting energy cost. It is assumed that the transaction header has been checked for validity
-- and the provided 'IndexedAccount' is the sender account.
--
-- This is parametric in the type of the transaction result @res@. This is instantiated as
-- @ValidResult@ for block execution (in 'dispatch'), which ignores the return value of contract
-- calls. It is instantiated as @ValidResultWithReturn@ for transaction dry-run, where we want
-- the return value to be available.
--
-- Returns
--
-- * @Nothing@ if the transaction would exceed the remaining block energy.
-- * @Just result@ if the transaction failed ('TxInvalid') or was successfully committed
--  ('TxValid', with either 'TxSuccess' or 'TxReject').
dispatchTransactionBody ::
    forall msg m res.
    (TransactionData msg, BlockStateOperations m, TransactionResult res) =>
    -- | Transaction to execute.
    msg ->
    -- | Sender/sponsor account and header check energy cost.
    CheckHeaderResult m ->
    SchedulerT m (Maybe (TransactionSummary' (TransactionOutcomesVersionFor (MPV m)) res))
dispatchTransactionBody msg CheckHeaderResult{..} = do
    let meta = transactionHeader msg
    -- At this point the transaction is going to be committed to the block.
    -- It could be that the execution exceeds maximum block energy allowed, but in that case
    -- the whole block state will be removed, and thus this operation will have no effect anyhow.
    -- Hence we can increase the account nonce of the sender account.
    increaseAccountNonce chrSenderAccount

    tsIndex <- bumpTransactionIndex
    -- Payload is not parametrised by the protocol version, but decodePayload only returns
    -- payloads appropriate to the protocol version.
    case decodePayload (protocolVersion @(MPV m)) (transactionPayload msg) of
        Left _ -> do
            -- In case of serialization failure we charge the payer for checking
            -- the header and reject the transaction; we have checked that the amount
            -- exists on the account with 'checkHeader'.
            payment <- energyToGtu chrCheckHeaderCost
            chargeExecutionCost chrPayerAccount payment
            let (tsCost, sponsorDetails) = case transactionSponsor msg of
                    Just sponsorAddress ->
                        ( 0,
                          Just $
                            SponsorDetails
                                { sdSponsor = sponsorAddress,
                                  sdCost = payment
                                }
                        )
                    Nothing -> (payment, Nothing)
            return $
                Just $
                    TransactionSummary
                        { tsEnergyCost = chrCheckHeaderCost,
                          tsSender = Just (thSender meta), -- the sender of the transaction is as specified in the transaction.
                          tsSponsorDetails = conditionally cHasSponsorDetails sponsorDetails,
                          tsResult = transactionReject SerializationFailure,
                          tsHash = transactionHash msg,
                          tsType = TSTAccountTransaction Nothing,
                          ..
                        }
        Right payload -> do
            usedBlockEnergy <- getUsedEnergy
            let mkWTC _wtcTransactionType =
                    WithDepositContext
                        { _wtcSenderAccount = chrSenderAccount,
                          _wtcPayerAccount = chrPayerAccount,
                          _wtcTransactionHash = transactionHash msg,
                          _wtcSenderAddress = thSender meta,
                          _wtcSponsorAddress = transactionSponsor msg,
                          _wtcEnergyAmount = thEnergyAmount meta,
                          _wtcTransactionCheckHeaderCost = chrCheckHeaderCost,
                          -- NB: We already account for the cost we used here.
                          _wtcCurrentlyUsedBlockEnergy = usedBlockEnergy + chrCheckHeaderCost,
                          _wtcTransactionIndex = tsIndex,
                          _wtcTransactionSequenceNumber = thNonce meta,
                          ..
                        }
            -- Now pass the decoded payload to the respective transaction handler which contains
            -- the main transaction logic.
            -- During processing of transactions the amount on the sender account is decreased by the
            -- amount corresponding to the deposited energy, i.e., the maximum amount that can be charged
            -- for execution. The amount corresponding to the unused energy is refunded at the end of
            -- processing; see `withDeposit`.
            -- Note, for transactions that require specific constraints on the protocol version,
            -- those constraints are asserted.  'decodePayload' ensures that those assertions
            -- will not fail.
            case payload of
                -- Update and InitContract are the only operations that can produce a return value,
                -- so the handlers are polymorphic in the return type.
                Update{..} ->
                    handleUpdateContract (mkWTC TTUpdate) uAmount uAddress uReceiveName uMessage
                InitContract{..} ->
                    handleInitContract (mkWTC TTInitContract) icAmount icModRef icInitName icParam
                -- For the remaining operations, we map 'fromValidResult' on the result, to
                -- avoid the handlers being needlessly polymorphic.
                _ ->
                    fmap (summaryResult %~ fromValidResult) <$> case payload of
                        DeployModule mod ->
                            handleDeployModule (mkWTC TTDeployModule) mod
                        Transfer toaddr amount ->
                            handleSimpleTransfer (mkWTC TTTransfer) toaddr amount Nothing
                        AddBaker{..} ->
                            onlyWithoutDelegation $
                                handleAddBaker (mkWTC TTAddBaker) abElectionVerifyKey abSignatureVerifyKey abAggregationVerifyKey abProofSig abProofElection abProofAggregation abBakingStake abRestakeEarnings
                        RemoveBaker ->
                            onlyWithoutDelegation $
                                handleRemoveBaker (mkWTC TTRemoveBaker)
                        UpdateBakerStake{..} ->
                            onlyWithoutDelegation $
                                handleUpdateBakerStake (mkWTC TTUpdateBakerStake) ubsStake
                        UpdateBakerRestakeEarnings{..} ->
                            onlyWithoutDelegation $
                                handleUpdateBakerRestakeEarnings (mkWTC TTUpdateBakerRestakeEarnings) ubreRestakeEarnings
                        UpdateBakerKeys{..} ->
                            onlyWithoutDelegation $
                                handleUpdateBakerKeys (mkWTC TTUpdateBakerKeys) ubkElectionVerifyKey ubkSignatureVerifyKey ubkAggregationVerifyKey ubkProofSig ubkProofElection ubkProofAggregation
                        UpdateCredentialKeys{..} ->
                            handleUpdateCredentialKeys (mkWTC TTUpdateCredentialKeys) uckCredId uckKeys (transactionSignature msg)
                        EncryptedAmountTransfer{..} ->
                            handleEncryptedAmountTransfer (mkWTC TTEncryptedAmountTransfer) eatTo eatData Nothing
                        TransferToEncrypted{..} ->
                            handleTransferToEncrypted (mkWTC TTTransferToEncrypted) tteAmount
                        TransferToPublic{..} ->
                            handleTransferToPublic (mkWTC TTTransferToPublic) ttpData
                        TransferWithSchedule{..} ->
                            handleTransferWithSchedule (mkWTC TTTransferWithSchedule) twsTo twsSchedule Nothing
                        UpdateCredentials{..} ->
                            handleUpdateCredentials (mkWTC TTUpdateCredentials) ucNewCredInfos ucRemoveCredIds ucNewThreshold
                        RegisterData{..} ->
                            handleRegisterData (mkWTC TTRegisterData) rdData
                        TransferWithMemo toaddr memo amount ->
                            handleSimpleTransfer (mkWTC TTTransferWithMemo) toaddr amount $ Just memo
                        EncryptedAmountTransferWithMemo{..} ->
                            handleEncryptedAmountTransfer (mkWTC TTEncryptedAmountTransferWithMemo) eatwmTo eatwmData $ Just eatwmMemo
                        TransferWithScheduleAndMemo{..} ->
                            handleTransferWithSchedule (mkWTC TTTransferWithScheduleAndMemo) twswmTo twswmSchedule $ Just twswmMemo
                        ConfigureBaker{..} ->
                            onlyWithDelegation $
                                handleConfigureBaker
                                    (mkWTC TTConfigureBaker)
                                    cbCapital
                                    cbRestakeEarnings
                                    cbOpenForDelegation
                                    cbKeysWithProofs
                                    cbMetadataURL
                                    cbTransactionFeeCommission
                                    cbBakingRewardCommission
                                    cbFinalizationRewardCommission
                                    cbSuspend
                        ConfigureDelegation{..} ->
                            onlyWithDelegation $
                                handleConfigureDelegation (mkWTC TTConfigureDelegation) cdCapital cdRestakeEarnings cdDelegationTarget
                        TokenUpdate (ScopedTokenUpdate tokenId (EncodedTokenOperations tokenOperations)) ->
                            onlyWithPLT $
                                handleTokenUpdate (mkWTC TTTokenUpdate) tokenId tokenOperations
                        TokenUpdate (UnscopedTokenUpdate operations) ->
                            -- Unscoped Token Update is only supported from P11, where we have
                            -- PLTStateV1 and token-independent lock operations.
                            onlyWithPLTV1 $
                                RustScheduler.executeTransaction
                                    (mkWTC TTTokenUpdate)
                                    (TokenUpdate (UnscopedTokenUpdate operations))
  where
    -- Function @onlyWithoutDelegation k@ fails if the protocol version @MPV m@ supports
    -- delegation. Otherwise, it continues with @k@, which may assume the chain parameters version
    -- is 'ChainParametersV0' and the account version is 'AccountV0'.
    onlyWithoutDelegation ::
        ( ( ChainParametersVersionFor (MPV m) ~ 'ChainParametersV0,
            AccountVersionFor (MPV m) ~ 'AccountV0
          ) =>
          a
        ) ->
        a
    onlyWithoutDelegation c = case protocolVersion @(MPV m) of
        SP1 -> c
        SP2 -> c
        SP3 -> c
        _ -> error "Operation unsupported at this protocol version."
    -- Function @onlyWithDelegation k@ fails if the protocol version @MPV m@ does not support
    -- delegation. Otherwise, it continues with @k@, which may assume that delegation is supported.
    onlyWithDelegation :: ((PVSupportsDelegation (MPV m)) => a) -> a
    onlyWithDelegation c = case delegationSupport @(AccountVersionFor (MPV m)) of
        SAVDelegationNotSupported -> error "Operation unsupported at this protocol version."
        SAVDelegationSupported -> c
    onlyWithPLT :: ((PVSupportsPLT (MPV m)) => a) -> a
    onlyWithPLT c = case sSupportsPLT (accountVersion @(AccountVersionFor (MPV m))) of
        SFalse -> error "Operation unsupported at this protocol version."
        STrue -> c
    onlyWithPLTV1 :: ((PltStateVersionFor (MPV m) ~ PLTStateV1) => a) -> a
    onlyWithPLTV1 c = case sPltStateVersionFor (protocolVersion @(MPV m)) of
        SPLTStateV1 -> c
        _ -> error "Operation unsupported at this protocol version."
    cHasSponsorDetails = (sHasSponsorDetails (sTransactionOutcomesVersionFor (protocolVersion @(MPV m))))

handleTransferWithSchedule ::
    forall m.
    (BlockStateOperations m) =>
    WithDepositContext m ->
    AccountAddress ->
    [(Timestamp, Amount)] ->
    -- | Nothing in case of a TransferWithSchedule and Just in case of a TransferWithScheduleAndMemo
    Maybe Memo ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleTransferWithSchedule wtc twsTo twsSchedule maybeMemo = withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    txHash = wtc ^. wtcTransactionHash
    senderAddress = wtc ^. wtcSenderAddress
    c = do
        -- After we've checked all of that, we charge.
        tickEnergy (Cost.scheduledTransferCost $ length twsSchedule)

        -- we do not allow for self scheduled transfers
        -- (This is checked later for protocol P3 and up, to ensure that the
        -- addresses are not aliases for the same account.)
        when ((demoteProtocolVersion (protocolVersion @(MPV m)) <= P2) && twsTo == senderAddress) $
            rejectTransaction (ScheduledSelfTransfer twsTo)

        -- Get the amount available for the account
        senderAmount <- getCurrentAccountAvailableAmount senderAccount

        -- check that we are not going to send an empty schedule
        case twsSchedule of
            [] -> rejectTransaction ZeroScheduledAmount
            (firstRelease@(firstTimestamp, firstReleaseAmount) : restOfReleases) -> do
                when (firstReleaseAmount == 0) $ rejectTransaction ZeroScheduledAmount
                -- check that the first timestamp has not yet passed
                cm <- getChainMetadata
                when (firstTimestamp < slotTime cm) $! rejectTransaction FirstScheduledReleaseExpired

                -- Check that the release schedule is strictly increasing, and that all amounts are non-zero, while also computing the sum
                (_, transferAmount) <-
                    foldM
                        ( \(prev, acc) (i, v) ->
                            if
                                | prev >= i -> rejectTransaction NonIncreasingSchedule
                                | v == 0 -> rejectTransaction ZeroScheduledAmount
                                | acc > maxBound - v ->
                                    rejectTransaction (AmountTooLarge (AddressAccount senderAddress) v)
                                | otherwise -> return (i, acc + v)
                        )
                        firstRelease
                        restOfReleases

                -- check that this is not sending 0 tokens
                unless (transferAmount > 0) $! rejectTransaction ZeroScheduledAmount

                -- check if the available amount in the origin account is enough
                unless (senderAmount >= transferAmount) $! rejectTransaction (AmountTooLarge (AddressAccount senderAddress) transferAmount)

                -- check the target account
                targetAccount <- getStateAccount twsTo `rejectingWith` InvalidAccountReference twsTo
                -- In protocol version P3 account addresses are no longer in 1-1
                -- correspondence with accounts. Thus to check that a scheduled
                -- transfer is not a self transfer we need to check canonical
                -- account references. We use account indices for that here. The
                -- check above for scheduled self transfer using twsTo and
                -- senderAddress is thus redundant, however it must be kept there
                -- to keep protocol compatibility with P1 and P2 protocols.
                -- Rejected transactions's rejection reason is part of block
                -- hashes.
                when (demoteProtocolVersion (protocolVersion @(MPV m)) >= P3) $
                    when (fst targetAccount == fst senderAccount) $
                        rejectTransaction . ScheduledSelfTransfer $
                            senderAddress

                withScheduledAmount senderAccount targetAccount transferAmount twsSchedule txHash $ return ()

    k ls () = do
        commitChanges (ls ^. changeSet)
        let eventList =
                TransferredWithSchedule{etwsFrom = senderAddress, etwsTo = twsTo, etwsAmount = twsSchedule}
                    : (TransferMemo <$> maybeToList maybeMemo)
        return (TxSuccess eventList)

handleTransferToPublic ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    SecToPubAmountTransferData ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleTransferToPublic wtc transferData@SecToPubAmountTransferData{..} = do
    cryptoParams <- TVer.getCryptographicParameters
    withDeposit wtc (c cryptoParams) k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c cryptoParams = do
        -- the expensive operations start now, so we charge.
        tickEnergy Cost.transferToPublicCost

        senderAllowed <- checkAccountIsAllowed (snd senderAccount) AllowedEncryptedTransfers
        unless senderAllowed $ rejectTransaction NotAllowedToHandleEncrypted

        -- Get the encrypted amount at the index that the transfer claims to be using.
        senderAmount <- getAccountEncryptedAmountAtIndex (snd senderAccount) stpatdIndex `rejectingWith` InvalidIndexOnEncryptedTransfer

        -- and then we start validating the proof. This is the most expensive
        -- part of the validation by far, the rest only being lookups and a little bit of addition.
        senderPK <- getAccountEncryptionKey (snd senderAccount)
        let valid = verifySecretToPublicTransferProof cryptoParams senderPK senderAmount transferData

        unless valid $ rejectTransaction InvalidTransferToPublicProof

        -- if the proof is valid we need to
        -- - add the decrypted amount to the balance
        -- - replace some encrypted amounts on the sender's account
        addAmountFromEncrypted senderAccount stpatdTransferAmount stpatdIndex stpatdRemainingAmount

        return senderAmount

    k ls senderAmount = do
        notifyEncryptedBalanceChange $ amountDiff 0 stpatdTransferAmount
        commitChanges (ls ^. changeSet)
        return $
            TxSuccess
                [ EncryptedAmountsRemoved
                    { earAccount = senderAddress,
                      earUpToIndex = stpatdIndex,
                      earInputAmount = senderAmount,
                      earNewAmount = stpatdRemainingAmount
                    },
                  AmountAddedByDecryption
                    { aabdAccount = senderAddress,
                      aabdAmount = stpatdTransferAmount
                    }
                ]

handleTransferToEncrypted ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    Amount ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleTransferToEncrypted wtc toEncrypted = do
    cryptoParams <- TVer.getCryptographicParameters
    withDeposit wtc (c cryptoParams) k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress

    c cryptoParams = do
        tickEnergy Cost.transferToEncryptedCost

        senderAllowed <- checkAccountIsAllowed (snd senderAccount) AllowedEncryptedTransfers
        unless senderAllowed $ rejectTransaction NotAllowedToHandleEncrypted

        -- check that the sender actually owns the amount it claims to be transferred
        senderamount <- getCurrentAccountAvailableAmount senderAccount
        unless (senderamount >= toEncrypted) $! rejectTransaction (AmountTooLarge (AddressAccount senderAddress) toEncrypted)

        -- compute the encrypted amount
        let encryptedAmount = encryptAmountZeroRandomness cryptoParams toEncrypted

        -- We have to subtract the amount and update the self encrypted amount
        addSelfEncryptedAmount senderAccount toEncrypted encryptedAmount

        return encryptedAmount

    k ls encryptedAmount = do
        notifyEncryptedBalanceChange $ amountToDelta toEncrypted
        commitChanges (ls ^. changeSet)

        return $
            TxSuccess
                [ EncryptedSelfAmountAdded
                    { eaaAccount = senderAddress,
                      eaaNewAmount = encryptedAmount,
                      eaaAmount = toEncrypted
                    }
                ]

handleEncryptedAmountTransfer ::
    forall m.
    (BlockStateOperations m) =>
    WithDepositContext m ->
    -- | Receiver address.
    AccountAddress ->
    EncryptedAmountTransferData ->
    -- | Nothing in case of an EncryptedAmountTransfer and Just in case of an EncryptedAmountTransferWithMemo
    Maybe Memo ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleEncryptedAmountTransfer wtc toAddress transferData@EncryptedAmountTransferData{..} maybeMemo = do
    cryptoParams <- TVer.getCryptographicParameters
    withDeposit wtc (c cryptoParams) k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress

    c cryptoParams = do
        -- We charge as soon as we can even if we could in principle do some
        -- checks that are cheaper.
        tickEnergy Cost.encryptedTransferCost

        -- We do not allow sending encrypted transfers from an account to itself.
        -- There is no reason to do so in the current setup, and it causes some technical
        -- complications.
        -- (This is checked later for protocol P3 and up, to ensure that the
        -- addresses are not aliases for the same account.)
        when ((demoteProtocolVersion (protocolVersion @(MPV m)) <= P2) && toAddress == senderAddress) $
            rejectTransaction (EncryptedAmountSelfTransfer toAddress)

        senderAllowed <- checkAccountIsAllowed (snd senderAccount) AllowedEncryptedTransfers
        unless senderAllowed $ rejectTransaction NotAllowedToHandleEncrypted

        -- Look up the receiver account first, and don't charge if it does not exist
        -- and does not have a valid credential.
        targetAccount <- getStateAccount toAddress `rejectingWith` InvalidAccountReference toAddress
        -- Check that the account is not transferring to itself since that
        -- causes technical complications. In protocol versions 1 and 2
        -- account addresses and accounts were in 1-1 correspondence. In
        -- protocol version 3 an account may have multiple addresses and thus
        -- to check a self transfer we must check with canonical account
        -- identifiers. We use account indices for that.
        when ((demoteProtocolVersion (protocolVersion @(MPV m)) >= P3) && fst targetAccount == fst senderAccount) $
            rejectTransaction . EncryptedAmountSelfTransfer $
                senderAddress

        receiverAllowed <- checkAccountIsAllowed (snd targetAccount) AllowedEncryptedTransfers
        unless receiverAllowed $ rejectTransaction NotAllowedToReceiveEncrypted

        -- Get the encrypted amount at the index that the transfer claims to be using.
        senderAmount <- getAccountEncryptedAmountAtIndex (snd senderAccount) eatdIndex `rejectingWith` InvalidIndexOnEncryptedTransfer
        -- and then we start validating the proof. This is the most expensive
        -- part of the validation by far, the rest only being lookups.
        receiverPK <- getAccountEncryptionKey (snd targetAccount)
        senderPK <- getAccountEncryptionKey (snd senderAccount)
        let valid = verifyEncryptedTransferProof cryptoParams receiverPK senderPK senderAmount transferData

        unless valid $ rejectTransaction InvalidEncryptedAmountTransferProof

        -- if the proof is valid we need to
        -- - update the receiver account with an additional amount
        -- - replace some encrypted amounts on the sender's account
        -- We do this by first replacing on the sender's account, and then adding.
        -- The order does not matter since we disallow encrypted transfer from
        -- the account to itself.

        replaceEncryptedAmount senderAccount eatdIndex eatdRemainingAmount
        -- The index that the new amount on the receiver's account will get
        targetAccountEncryptedAmountIndex <- addEncryptedAmount targetAccount eatdTransferAmount

        return (targetAccountEncryptedAmountIndex, senderAmount)

    k ls (targetAccountEncryptedAmountIndex, senderAmount) = do
        commitChanges (ls ^. changeSet)
        let eventList =
                [ EncryptedAmountsRemoved
                    { earAccount = senderAddress,
                      earUpToIndex = eatdIndex,
                      earInputAmount = senderAmount,
                      earNewAmount = eatdRemainingAmount
                    },
                  NewEncryptedAmount
                    { neaAccount = toAddress,
                      neaNewIndex = targetAccountEncryptedAmountIndex,
                      neaEncryptedAmount = eatdTransferAmount
                    }
                ]
                    ++ (TransferMemo <$> maybeToList maybeMemo)
        return (TxSuccess eventList)

-- | Handle the deployment of a module.
handleDeployModule ::
    forall m.
    (BlockStateOperations m) =>
    WithDepositContext m ->
    -- | The module to deploy.
    Wasm.WasmModule ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleDeployModule wtc mod =
    withDeposit wtc c k
  where
    c = do
        case mod of
            Wasm.WasmModuleV0 moduleV0 | supportsV0ContractCreation (protocolVersion @(MPV m)) -> do
                tickEnergy (Cost.deployModuleCost (Wasm.moduleSourceLength (Wasm.wmvSource moduleV0)))
                case WasmV0.processModule (protocolVersion @(MPV m)) moduleV0 of
                    Nothing -> rejectTransaction ModuleNotWF
                    Just iface -> do
                        let mhash = GSWasm.moduleReference iface
                        exists <- isJust <$> getModuleInterfaces mhash
                        when exists $ rejectTransaction (ModuleHashAlreadyExists mhash)
                        return (Left (iface, moduleV0), mhash)
            Wasm.WasmModuleV1 moduleV1 | supportsV1Contracts (protocolVersion @(MPV m)) -> do
                tickEnergy (Cost.deployModuleCost (Wasm.moduleSourceLength (Wasm.wmvSource moduleV1)))
                case WasmV1.processModule (protocolVersion @(MPV m)) moduleV1 of
                    Nothing -> rejectTransaction ModuleNotWF
                    Just iface -> do
                        let mhash = GSWasm.moduleReference iface
                        exists <- isJust <$> getModuleInterfaces mhash
                        when exists $ rejectTransaction (ModuleHashAlreadyExists mhash)
                        return (Right (iface, moduleV1), mhash)
            _ -> rejectTransaction ModuleNotWF

    k _ls (toCommit, mhash) = do
        -- Add the module to the global state (module interface, value interface and module itself).
        -- We know the module does not exist at this point, so we can ignore the return value.
        case toCommit of
            Left v0 -> () <$ commitModule v0
            Right v1 -> () <$ commitModule v1
        return (TxSuccess [ModuleDeployed mhash])

-- | Tick energy for storing the given contract state for V0 contracts. V1
-- contract storage works differently, we charge based only on the part of the
-- state that was modified. See 'chargeV1Storage' for details on that.
tickEnergyStoreStateV0 ::
    (TransactionMonad m) =>
    Wasm.ContractState ->
    m ()
tickEnergyStoreStateV0 cs =
    -- Compute the size of the value and charge for storing based on this size.
    -- This uses the 'ResourceMeasure' instance for 'ByteSize' to determine the cost for storage.
    tickEnergy (Cost.toEnergy (Wasm.contractStateSize cs))

-- | Get the current contract state and charge for its lookup.
-- NB: In principle we should look up the state size, then charge, and only then lookup the full state
-- But since state size is limited to be small it is acceptable to look it up and then charge for it.
getCurrentContractInstanceTicking ::
    (TransactionMonad m) =>
    ContractAddress ->
    m (UInstanceInfo m)
getCurrentContractInstanceTicking cref = getCurrentContractInstanceTicking' cref `rejectingWith` InvalidContractAddress cref

-- | Get the current contract state and charge for its lookup.
-- NB: In principle we should look up the state size, then charge, and only then lookup the full state
-- But since state size is limited to be small it is acceptable to look it up and then charge for it.
-- TODO: This function will be replaced once the state changes for V1 are in. Then it will only handle V0 instances.
getCurrentContractInstanceTicking' ::
    (TransactionMonad m) =>
    ContractAddress ->
    m (Maybe (UInstanceInfo m))
getCurrentContractInstanceTicking' cref = do
    getCurrentContractInstance cref >>= \case
        Nothing -> return Nothing
        Just inst -> do
            -- Compute the size of the contract state value and charge for the lookup based on this size.
            -- This uses the 'ResourceMeasure' instance for 'Cost.LookupByteSize' to determine the cost for lookup.
            case inst of
                InstanceInfoV0 iv -> tickEnergy . Cost.lookupContractState =<< getStateSizeV0 (iiState iv)
                InstanceInfoV1 _ ->
                    -- We do not need to charge here since loading V1
                    -- state only loads the pointer to the root of the
                    -- tree.
                    return ()
            return (Just inst)

-- | Handle the initialization of a contract instance.
handleInitContract ::
    forall m res.
    (BlockStateOperations m, TransactionResult res) =>
    WithDepositContext m ->
    -- | The amount to initialize the contract instance with.
    Amount ->
    -- | The module to initialize a contract from.
    ModuleRef ->
    -- | Name of the init method to invoke.
    Wasm.InitName ->
    -- | Parameter expression to initialize with.
    Wasm.Parameter ->
    SchedulerT m (Maybe (TransactionSummary' (TransactionOutcomesVersionFor (MPV m)) res))
handleInitContract wtc initAmount modref initName param =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    -- The contract gets the address that was used when signing the
    -- transactions, as opposed to the canonical one.
    senderAddress = wtc ^. wtcSenderAddress
    c = do
        -- charge for base administrative cost
        tickEnergy Cost.initializeContractInstanceBaseCost

        -- Check whether the sender account's amount can cover the amount to initialize the contract
        -- with. Note that the deposit is already deducted at this point.
        senderAmount <- getCurrentAccountAvailableAmount senderAccount

        -- Check whether the number of logs and the size of return values are limited in the current protocol version.
        let limitLogsAndRvs = Wasm.limitLogsAndReturnValues $ protocolVersion @(MPV m)

        let enableCopyMetering = applyCopyMetering $ protocolVersion @(MPV m)

        unless (senderAmount >= initAmount) $! rejectTransaction (AmountTooLarge (AddressAccount (wtc ^. wtcSenderAddress)) initAmount)

        -- First try to get the module interface of the parent module of the contract.
        (viface :: (GSWasm.ModuleInterface (InstrumentedModuleRef m))) <- liftLocal (getModuleInterfaces modref) `rejectingWith` InvalidModuleReference modref
        case viface of
            GSWasm.ModuleInterfaceV0 iface -> do
                let iSize = GSWasm.miModuleSize iface
                tickEnergy $ Cost.lookupModule (protocolVersion @(MPV m)) iSize
                unless (supportsV0ContractCreation (protocolVersion @(MPV m))) $
                    rejectTransaction (InvalidInitMethod modref initName)

                -- Then get the particular contract interface (in particular the type of the init method).
                unless (Set.member initName (GSWasm.miExposedInit iface)) $ rejectTransaction $ InvalidInitMethod modref initName

                cm <- liftLocal getChainMetadata
                -- Finally run the initialization function of the contract, resulting in an initial state
                -- of the contract. This ticks energy during execution, failing when running out of energy.
                -- NB: At this point the amount to initialize with has not yet been deducted from the
                -- sender account. Thus if the initialization function were to observe the current balance it would
                -- be amount - deposit. Currently this is in any case not exposed in contracts, but in case it
                -- is in the future we should be mindful of which balance is exposed.
                senderCredentials <- getAccountCredentials (snd senderAccount)
                let initCtx =
                        Wasm.InitContext
                            { initOrigin = senderAddress,
                              icSenderPolicies = map (Wasm.mkSenderPolicy . snd) (OrdMap.toAscList senderCredentials)
                            }
                artifact <- liftLocal $ getModuleArtifact (GSWasm.miModule iface)
                result <-
                    runInterpreter (return . WasmV0.applyInitFun artifact cm initCtx initName param limitLogsAndRvs enableCopyMetering initAmount)
                        `rejectingWith'` wasmRejectToRejectReasonInit

                -- Charge for storing the contract state.
                tickEnergyStoreStateV0 (Wasm.newState result)
                -- And for storing the instance.
                tickEnergy Cost.initializeContractInstanceCreateCost

                return (Left (iface, result))
            GSWasm.ModuleInterfaceV1 iface -> do
                let iSize = GSWasm.miModuleSize iface
                tickEnergy $ Cost.lookupModule (protocolVersion @(MPV m)) iSize

                -- Then get the particular contract interface (in particular the type of the init method).
                unless (Set.member initName (GSWasm.miExposedInit iface)) $ rejectTransaction $ InvalidInitMethod modref initName

                cm <- liftLocal getChainMetadata
                -- Finally run the initialization function of the contract, resulting in an initial state
                -- of the contract. This ticks energy during execution, failing when running out of energy.
                -- NB: At this point the amount to initialize with has not yet been deducted from the
                -- sender account. Thus if the initialization function were to observe the current balance it would
                -- be amount - deposit. Currently this is in any case not exposed in contracts, but in case it
                -- is in the future we should be mindful of which balance is exposed.
                senderCredentials <- getAccountCredentials (snd senderAccount)
                let initCtx =
                        Wasm.InitContext
                            { initOrigin = senderAddress,
                              icSenderPolicies = map (Wasm.mkSenderPolicy . snd) (OrdMap.toAscList senderCredentials)
                            }
                stateContext <- getV1StateContext
                artifact <- liftLocal $ getModuleArtifact (GSWasm.miModule iface)
                interpreterResult <- runInterpreter (return . WasmV1.applyInitFun stateContext artifact cm initCtx initName param limitLogsAndRvs enableCopyMetering initAmount)
                -- If the result includes a return value, set it.
                case interpreterResult of
                    Left WasmV1.LogicReject{..} -> transactionReturnValue ?= cerReturnValue
                    Left WasmV1.Trap -> return ()
                    Right WasmV1.InitSuccess{..} -> transactionReturnValue ?= irdReturnValue
                result <-
                    return interpreterResult
                        `rejectingWith'` WasmV1.cerToRejectReasonInit

                -- Charge for storing the contract state.
                tickEnergy (Cost.toEnergy (Wasm.ByteSize (StateV1.getNewStateSize (WasmV1.irdNewState result))))
                -- And for storing the instance.
                tickEnergy Cost.initializeContractInstanceCreateCost

                return (Right (iface, result))

    k ls (Left (iface, result)) = do
        let model = Wasm.newState result

        -- Withdraw the amount the contract is initialized with from the sender account.
        cs' <- addAmountToCS senderAccount (amountDiff 0 initAmount) (ls ^. changeSet)

        let receiveMethods = OrdMap.findWithDefault Set.empty initName (GSWasm.miExposedReceive iface)
        let ins =
                NewInstanceData
                    { nidInitName = initName,
                      nidEntrypoints = receiveMethods,
                      nidInterface = iface,
                      nidInitialState = model,
                      nidInitialAmount = initAmount,
                      nidOwner = senderAddress
                    }
        newInstanceAddr <- putNewInstance ins

        -- add the contract initialization to the change set and commit the changes
        commitChanges $ addContractInitToCS (Proxy @m) newInstanceAddr cs'

        return $
            transactionSuccess
                [ ContractInitialized
                    { ecRef = modref,
                      ecAddress = newInstanceAddr,
                      ecAmount = initAmount,
                      ecInitName = initName,
                      ecContractVersion = Wasm.V0,
                      ecEvents = Wasm.logs result,
                      ecParameter = CFalse
                    }
                ]
    k ls (Right (iface, result)) = do
        let model = WasmV1.irdNewState result

        -- Withdraw the amount the contract is initialized with from the sender account.
        cs' <- addAmountToCS senderAccount (amountDiff 0 initAmount) (ls ^. changeSet)

        let receiveMethods = OrdMap.findWithDefault Set.empty initName (GSWasm.miExposedReceive iface)
        let ins =
                NewInstanceData
                    { nidInitName = initName,
                      nidEntrypoints = receiveMethods,
                      nidInterface = iface,
                      nidInitialState = model,
                      nidInitialAmount = initAmount,
                      nidOwner = senderAddress
                    }
        newInstanceAddr <- putNewInstance ins

        -- add the contract initialization to the change set and commit the changes
        commitChanges $ addContractInitToCS (Proxy @m) newInstanceAddr cs'

        return $
            transactionSuccess
                [ ContractInitialized
                    { ecRef = modref,
                      ecAddress = newInstanceAddr,
                      ecAmount = initAmount,
                      ecInitName = initName,
                      ecContractVersion = Wasm.V1,
                      ecEvents = WasmV1.irdLogs result,
                      ecParameter = CFalse
                    }
                ]

handleSimpleTransfer ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    -- | Address to send the amount to, either account or contract.
    AccountAddress ->
    -- | The amount to transfer.
    Amount ->
    -- | Nothing in case of a Transfer and Just in case of a TransferWithMemo
    Maybe Memo ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleSimpleTransfer wtc toAddr transferamount maybeMemo =
    withDeposit wtc c defaultSuccess
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = do
        -- charge at the beginning, successful and failed transfers will have the same cost.
        tickEnergy Cost.simpleTransferCost
        -- Check whether the sender has the amount to be transferred and reject the transaction if not.
        senderamount <- getCurrentAccountAvailableAmount senderAccount
        unless (senderamount >= transferamount) $! rejectTransaction (AmountTooLarge (AddressAccount senderAddress) transferamount)

        -- Check whether target account exists and get it.
        targetAccount <- getStateAccount toAddr `rejectingWith` InvalidAccountReference toAddr

        -- Add the transfer to the current changeset and return the corresponding event.
        withAccountToAccountAmount senderAccount targetAccount transferamount $
            return $
                Transferred (AddressAccount senderAddress) transferamount (AddressAccount toAddr) : (TransferMemo <$> maybeToList maybeMemo)

-- | Handle a top-level update transaction to a contract.
handleUpdateContract ::
    (BlockStateOperations m, TransactionResult res) =>
    WithDepositContext m ->
    -- | Amount to invoke the contract's receive method with.
    Amount ->
    -- | Address of the contract to invoke.
    ContractAddress ->
    -- | Name of the receive method to invoke.
    Wasm.ReceiveName ->
    -- | Message to send to the receive method.
    Wasm.Parameter ->
    SchedulerT m (Maybe (TransactionSummary' (TransactionOutcomesVersionFor (MPV m)) res))
handleUpdateContract wtc uAmount uAddress uReceiveName uMessage =
    withDeposit wtc computeAndCharge defaultSuccess
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    checkAndGetBalanceV1 = checkAndGetBalanceAccountV1 senderAddress senderAccount
    checkAndGetBalanceV0 = checkAndGetBalanceAccountV0 senderAddress senderAccount
    c = do
        getCurrentContractInstanceTicking uAddress >>= \case
            InstanceInfoV0 ins ->
                -- Now invoke the general handler for contract messages.
                handleContractUpdateV0
                    0
                    senderAddress
                    ins
                    checkAndGetBalanceV0
                    uAmount
                    uReceiveName
                    uMessage
            InstanceInfoV1 ins -> do
                handleContractUpdateV1 0 senderAddress ins checkAndGetBalanceV1 uAmount uReceiveName uMessage >>= \case
                    Left cer -> do
                        transactionReturnValue .= WasmV1.ccfToReturnValue cer
                        rejectTransaction (WasmV1.cerToRejectReasonReceive uAddress uReceiveName uMessage cer)
                    Right (ret, events) -> do
                        transactionReturnValue ?= ret
                        return $ reverse events
    computeAndCharge = do
        r <- c
        chargeV1Storage -- charge for storing the new state of all V1 contracts. V0 state is already charged.
        return r

-- | Check that the account has sufficient balance, and construct credentials of the account.
checkAndGetBalanceAccountV1 ::
    (TransactionMonad m, AccountOperations m) =>
    -- | Used address
    AccountAddress ->
    IndexedAccount m ->
    Amount ->
    m (Either WasmV1.ContractCallFailure (Address, [ID.RawAccountCredential], Either (Wasm.WasmVersion, ContractAddress) AccountIndex))
checkAndGetBalanceAccountV1 usedAddress senderAccount transferAmount = do
    (senderAddr, senderCredentials) <- mkSenderAddrCredentials (Right (usedAddress, senderAccount))
    senderamount <- getCurrentAccountAvailableAmount senderAccount
    if senderamount >= transferAmount
        then do
            return (Right (senderAddr, senderCredentials, Right (fst senderAccount)))
        else return (Left (WasmV1.EnvFailure (WasmV1.AmountTooLarge senderAddr transferAmount)))

-- | Check that the account has sufficient balance, and construct credentials of the account.
--  In contrast to the V1 version above this one uses the TransactionMonad's error handling
--  to raise an error, instead of returning it.
checkAndGetBalanceAccountV0 ::
    (TransactionMonad m, AccountOperations m) =>
    -- | Used address
    AccountAddress ->
    IndexedAccount m ->
    Amount ->
    m (Address, [ID.RawAccountCredential], (Either (Wasm.WasmVersion, ContractAddress) AccountIndex))
checkAndGetBalanceAccountV0 usedAddress senderAccount transferAmount = do
    (senderAddr, senderCredentials) <- mkSenderAddrCredentials (Right (usedAddress, senderAccount))
    senderamount <- getCurrentAccountAvailableAmount senderAccount
    if senderamount >= transferAmount
        then do
            return (senderAddr, senderCredentials, Right (fst senderAccount))
        else rejectTransaction (AmountTooLarge senderAddr transferAmount)

-- | Check that the instance has sufficient balance, and construct credentials of the owner account.
checkAndGetBalanceInstanceV1 ::
    forall m vOrigin.
    (TransactionMonad m, AccountOperations m, IsWasmVersion vOrigin) =>
    IndexedAccount m ->
    UInstanceInfoV m vOrigin ->
    Amount ->
    m (Either WasmV1.ContractCallFailure (Address, [ID.RawAccountCredential], (Either (Wasm.WasmVersion, ContractAddress) AccountIndex)))
checkAndGetBalanceInstanceV1 ownerAccount istance transferAmount = do
    (senderAddr, senderCredentials) <- mkSenderAddrCredentials (Left (ownerAccount, instanceAddress istance))
    senderamount <- getCurrentContractAmount (Wasm.getWasmVersion @vOrigin) istance
    if senderamount >= transferAmount
        then return (Right (senderAddr, senderCredentials, (Left (Wasm.demoteWasmVersion (Wasm.getWasmVersion @vOrigin), instanceAddress istance))))
        else return (Left (WasmV1.EnvFailure (WasmV1.AmountTooLarge senderAddr transferAmount)))

-- | Check that the instance has sufficient balance, and construct credentials of the owner account.
--  In contrast to the V1 version above this one uses the TransactionMonad's error handling
--  to raise an error, instead of returning it.
checkAndGetBalanceInstanceV0 ::
    forall m vOrigin.
    (TransactionMonad m, AccountOperations m, IsWasmVersion vOrigin) =>
    IndexedAccount m ->
    UInstanceInfoV m vOrigin ->
    Amount ->
    m (Address, [ID.RawAccountCredential], Either (Wasm.WasmVersion, ContractAddress) AccountIndex)
checkAndGetBalanceInstanceV0 ownerAccount istance transferAmount = do
    (senderAddr, senderCredentials) <- mkSenderAddrCredentials (Left (ownerAccount, instanceAddress istance))
    senderamount <- getCurrentContractAmount (Wasm.getWasmVersion @vOrigin) istance
    if senderamount >= transferAmount
        then return (senderAddr, senderCredentials, Left (Wasm.demoteWasmVersion (Wasm.getWasmVersion @vOrigin), instanceAddress istance))
        else rejectTransaction (AmountTooLarge senderAddr transferAmount)

-- | Handle updating a V1 contract.
--  In contrast to most other methods in this file this one does not use the
--  error handling facilities of the transaction monad. Instead it explicitly returns an Either type.
--  The reason for this is that the possible errors are exposed back to the smart
--  contract in case a contract A invokes contract B's entrypoint.
handleContractUpdateV1 ::
    forall r m supplemented.
    (StaticInformation m, AccountOperations m, ContractStateOperations m, ModuleQuery m, MonadProtocolVersion m) =>
    -- | Current call depth. This call is being made in the context of this many interrupted contracts.
    Word ->
    -- | The address that was used to send the top-level transaction.
    AccountAddress ->
    -- | The current state of the target contract of the transaction, which must exist.
    UInstanceInfoV m GSWasm.V1 ->
    -- | Check that the sender has sufficient amount to cover the given amount and return a triple of
    --  - used address
    --  - credentials of the address, either account or owner of the contract
    --  - resolved address. In case this is an account
    --  (i.e., this is called from a top-level transaction) the value is a pair of the address that was used
    --  as the sender address of the transaction, and the account to which it points.
    (Amount -> LocalT r m (Either WasmV1.ContractCallFailure (Address, [ID.RawAccountCredential], Either (Wasm.WasmVersion, ContractAddress) AccountIndex))) ->
    -- | The amount to be transferred from the sender of the message to the contract upon success.
    Amount ->
    -- | Name of the contract to invoke.
    Wasm.ReceiveName ->
    -- | Message to invoke the receive method with.
    Wasm.Parameter ->
    -- | The events resulting from processing the message and all recursively processed messages. For efficiency
    --  reasons the events are in **reverse order** of the actual effects.
    LocalT r m (Either WasmV1.ContractCallFailure (WasmV1.ReturnValue, [Event' supplemented]))
handleContractUpdateV1 depth originAddr istance checkAndGetSender transferAmount receiveName parameter = do
    unless (Cost.allowedContractCallDepth (protocolVersion @(MPV m)) depth) $
        rejectTransaction RuntimeFailure
    -- Cover administrative costs.
    tickEnergy Cost.updateContractInstanceBaseCost
    let model = iiState istance
    let iParams = iiParameters istance
    let cref = instanceAddress iParams
    let receiveFuns = instanceReceiveFuns iParams
    let (checkValidEntrypoint, useFallback)
            | Set.member receiveName receiveFuns = (True, False)
            | Set.member (Wasm.makeFallbackReceiveName receiveName) receiveFuns = (False, True)
            | otherwise = (False, False)
    let ownerAccountAddress = instanceOwner iParams
    let moduleInterface = instanceModuleInterface iParams
    let currentModRef = GSWasm.miModuleRef moduleInterface
    -- The invariants maintained by global state should ensure that an owner account always exists.
    -- However we are defensive here and reject the transaction instead of panicking in case it does not.
    ownerCheck <- getStateAccount ownerAccountAddress
    senderCheck <- checkAndGetSender transferAmount
    case (checkValidEntrypoint || useFallback, ownerCheck, senderCheck) of
        (False, _, _) -> return (Left (WasmV1.EnvFailure (WasmV1.InvalidEntrypoint currentModRef receiveName)))
        (_, Nothing, _) -> return (Left (WasmV1.EnvFailure (WasmV1.MissingAccount ownerAccountAddress)))
        (_, _, Left err) -> return (Left err)
        (True, Just ownerAccount, Right (senderAddr, senderCredentials, sender)) -> do
            cm <- getChainMetadata
            let receiveCtx =
                    Wasm.ReceiveContext
                        { invoker = originAddr,
                          selfAddress = cref,
                          -- NB: This means that the contract observes the balance **with** the incoming one
                          -- which is different from the V0 contracts. The reason for this choice is that
                          -- in V1 contracts, since they execute in one go, it is necessary for some uses to
                          -- make the incoming amount immediately available. Otherwise the contract cannot, for example,
                          -- forward the incoming amount. Since that is necessary, the updated semantics is the most natural one.
                          selfBalance = iiBalance istance + transferAmount,
                          sender = senderAddr,
                          owner = instanceOwner iParams,
                          rcSenderPolicies = map Wasm.mkSenderPolicy senderCredentials
                        }
            -- Now run the receive function on the message. This ticks energy during execution, failing when running out of energy.

            -- Charge for looking up the module.
            tickEnergy $ Cost.lookupModule (protocolVersion @(MPV m)) (GSWasm.miModuleSize moduleInterface)

            -- we've covered basic administrative costs now.
            -- The @go@ function iterates until the end of execution, handling any interrupts by dispatching
            -- to appropriate handlers.
            let go ::
                    [Event' supplemented] ->
                    Either WasmV1.ContractExecutionReject WasmV1.ReceiveResultData ->
                    -- \^Result of invoking an operation
                    LocalT r m (Either WasmV1.ContractCallFailure (WasmV1.ReturnValue, [Event' supplemented]))
                go _ (Left cer) = return (Left (WasmV1.ExecutionReject cer)) -- contract execution failed.
                go events (Right rrData) = do
                    -- balance at present before handling out calls or transfers.
                    entryBalance <- getCurrentContractAmount Wasm.SV1 istance
                    case rrData of
                        WasmV1.ReceiveSuccess{..} -> do
                            let result =
                                    let event =
                                            Updated
                                                { euAddress = instanceAddress istance,
                                                  euInstigator = senderAddr,
                                                  euAmount = transferAmount,
                                                  euMessage = parameter,
                                                  euReceiveName = receiveName,
                                                  euContractVersion = Wasm.V1,
                                                  euEvents = rrdLogs
                                                }
                                    in  Right (rrdReturnValue, event : events)
                            -- execution terminated, now add the state to the changeset.
                            -- In contrast to maybeCommitState below, we don't have to (but could)
                            -- add the state also when it is not modified. However this is not needed
                            -- since if the state has not been modified it will not be looked up from the
                            -- changeset on resume. It might be looked up on another call later, but that
                            -- will start a fresh instance of the state, without the need for rollback
                            -- past this point.
                            if rrdStateChanged
                                then withInstanceStateV1 istance rrdNewState rrdStateChanged $ \_modifiedIndex -> return result
                                else return result
                        WasmV1.ReceiveInterrupt{..} -> do
                            -- execution invoked an operation. Dispatch and continue.
                            let interruptEvent =
                                    Interrupted
                                        { iAddress = instanceAddress istance,
                                          iEvents = rrdLogs
                                        }
                                resumeEvent rSuccess =
                                    Resumed
                                        { rAddress = instanceAddress istance,
                                          ..
                                        }
                            -- Helper for commiting the state of the contract if necessary.
                            let maybeCommitState :: (ModificationIndex -> LocalT r m a) -> LocalT r m a
                                maybeCommitState f =
                                    -- execution terminated, now add the state to the changeset.
                                    -- In protocols 4 and 5 we did not add the updated state to the changeset
                                    -- This was incorrect since some administrative state changes might still be there,
                                    -- such as adding a new generation. In P6 we fix this hence the odd-looking conditional.
                                    if WasmV1.rcFixRollbacks rcConfig || rrdStateChanged
                                        then withInstanceStateV1 istance rrdCurrentState rrdStateChanged f
                                        else do
                                            mi <- getCurrentModificationIndex istance
                                            f mi
                            maybeCommitState $ \modificationIndex -> do
                                case rrdMethod of
                                    -- the operation is an account transfer, so we handle it.
                                    WasmV1.Transfer{..} ->
                                        runExceptT (transferAccountSync imtTo istance imtAmount) >>= \case
                                            Left errCode -> do
                                                go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.Error (WasmV1.EnvFailure errCode)) Nothing)
                                            Right transferEvents -> do
                                                newBalance <- getCurrentContractAmount Wasm.SV1 istance
                                                go (resumeEvent True : transferEvents ++ interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False newBalance WasmV1.Success Nothing)
                                    WasmV1.Call{..} -> do
                                        -- the operation is a call to another contract. There is a bit of complication because the contract could be a V0
                                        -- or V1 one, and the behaviour is different depending on which one it is.
                                        -- lookup the instance to invoke
                                        getCurrentContractInstanceTicking' imcTo >>= \case
                                            -- we could not find the instance, return this to the caller and continue
                                            Nothing -> do
                                                -- In protocol version 4 we did not emit the interrupt event in this failing case.
                                                -- That was a mistake which is fixed in P5.
                                                let newEvents
                                                        | demoteProtocolVersion (protocolVersion @(MPV m)) < P5 =
                                                            events
                                                        | otherwise =
                                                            resumeEvent False : interruptEvent : events
                                                go newEvents =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.Error (WasmV1.EnvFailure (WasmV1.MissingContract imcTo))) Nothing)
                                            Just (InstanceInfoV0 targetInstance) -> do
                                                -- we are invoking a V0 instance.
                                                -- in this case we essentially treat this as a top-level transaction invoking that contract.
                                                -- That is, we execute the entire tree that is potentially generated.
                                                let rName = Wasm.uncheckedMakeReceiveName (instanceInitName (iiParameters targetInstance)) imcName
                                                    runSuccess = handleContractUpdateV0 (depth + 1) originAddr targetInstance (checkAndGetBalanceInstanceV0 ownerAccount istance) imcAmount rName imcParam
                                                -- If execution of the contract succeeds resume.
                                                -- Otherwise rollback the state and report that to the caller.
                                                runInnerTransaction runSuccess >>= \case
                                                    Left _ ->
                                                        -- execution failed, ignore the reject reason since V0 contract cannot return useful information
                                                        go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance WasmV1.MessageSendFailed Nothing)
                                                    Right evs -> do
                                                        -- Execution of the contract might have changed our own state. If so, we need to resume in the new state, otherwise
                                                        -- we can keep the old one.
                                                        (lastModifiedIndex, newState) <- getCurrentContractInstanceState istance
                                                        let stateChanged = lastModifiedIndex /= modificationIndex
                                                        -- In protocol versions 5 and lower the handling of resume here was incorrect and we always looked up the state.
                                                        -- This is not correct since then the calling contract continues in an incorrect state generation, meaning
                                                        -- that all the iterators are invalidated.
                                                        -- So if the state has not changed we just resume in the state that we stopped in.
                                                        resumeState <- if not (WasmV1.rcFixRollbacks rcConfig) || stateChanged then getRuntimeReprV1 newState else return rrdCurrentState
                                                        newBalance <- getCurrentContractAmount Wasm.SV1 istance
                                                        go (resumeEvent True : evs ++ interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig resumeState stateChanged newBalance WasmV1.Success Nothing)
                                            Just (InstanceInfoV1 targetInstance) -> do
                                                -- If this returns Right _ it is successful, and we pass this, and the returned return value
                                                -- to the caller.
                                                -- Otherwise we roll back all the changes and return the return value, and the error code to the caller.
                                                let rName = Wasm.uncheckedMakeReceiveName (instanceInitName (iiParameters targetInstance)) imcName
                                                withRollback (handleContractUpdateV1 (depth + 1) originAddr targetInstance (checkAndGetBalanceInstanceV1 ownerAccount istance) imcAmount rName imcParam) >>= \case
                                                    Left cer ->
                                                        go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.Error cer) (WasmV1.ccfToReturnValue cer))
                                                    Right (rVal, callEvents) -> do
                                                        (lastModifiedIndex, newState) <- getCurrentContractInstanceState istance
                                                        let stateChanged = lastModifiedIndex /= modificationIndex
                                                        -- In protocol versions 5 and lower the handling of resume here was incorrect and we always looked up the state.
                                                        -- This is not correct since then the calling contract continues in an incorrect state generation, meaning
                                                        -- that all the iterators are invalidated.
                                                        -- So if the state has not changed we just resume in the state that we stopped in.
                                                        resumeState <- if not (WasmV1.rcFixRollbacks rcConfig) || stateChanged then getRuntimeReprV1 newState else return rrdCurrentState
                                                        newBalance <- getCurrentContractAmount Wasm.SV1 istance
                                                        go (resumeEvent True : callEvents ++ interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig resumeState stateChanged newBalance WasmV1.Success (Just rVal))
                                    WasmV1.Upgrade{..} -> do
                                        -- charge for base administrative cost.
                                        tickEnergy Cost.initializeContractInstanceBaseCost
                                        newModule <- getModuleInterfaces imuModRef
                                        case newModule of
                                            -- The module could not be found.
                                            Nothing -> go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.UpgradeInvalidModuleRef imuModRef) Nothing)
                                            Just newModuleInterface -> case newModuleInterface of
                                                -- We do not support upgrades to V0 contracts.
                                                GSWasm.ModuleInterfaceV0 _ -> go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.UpgradeInvalidVersion imuModRef GSWasm.V0) Nothing)
                                                GSWasm.ModuleInterfaceV1 newModuleInterfaceAV1 -> do
                                                    -- Charge for the lookup of the new module.
                                                    tickEnergy $ Cost.lookupModule (protocolVersion @(MPV m)) $ GSWasm.miModuleSize newModuleInterfaceAV1
                                                    -- The contract must exist in the new module.
                                                    -- I.e. It must be the case that there exists an init function for the new module that matches the caller.
                                                    if Set.notMember (instanceInitName iParams) (GSWasm.miExposedInit newModuleInterfaceAV1)
                                                        then go (resumeEvent False : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance (WasmV1.UpgradeInvalidContractName imuModRef (instanceInitName iParams)) Nothing)
                                                        else do
                                                            let newReceiveNames = OrdMap.findWithDefault Set.empty (instanceInitName iParams) (GSWasm.miExposedReceive newModuleInterfaceAV1)
                                                            -- Now we carry out the upgrade.
                                                            -- The upgrade must preserve the following properties:
                                                            -- 1. Subsequent operations in the receive function must be executed via the 'old' artifact.
                                                            -- I.e. If some code is followed by the upgrade function this must be run on the existing artifact code.
                                                            -- 2. Reentrant contract calls must be executed on the new artifact.
                                                            -- In order to fulfill the two above properties we add the actual state change to the 'ChangeSet' so that
                                                            -- the 'resume' will execute on the 'old' version of the artifact. This solves (1).
                                                            -- In order to fulfill (2) we will need to lookup the 'ChangeSet' whenever we get interrupted (with a call) to see
                                                            -- if the code should be run on the old or the new artifact i.e., if a pending upgrade exists
                                                            -- in the 'ChangeSet' we will need to use the new module artifact. See 'getCurrentContractInstance'.
                                                            -- If the upgrade or subsequent actions fails then the transaction must be rolled back.
                                                            -- Finally 'commitChanges' will commit the changeset upon a succesfull transaction.
                                                            addContractUpgrade cref newModuleInterfaceAV1 newReceiveNames
                                                            let upgradeEvent = Upgraded cref currentModRef (GSWasm.miModuleRef newModuleInterfaceAV1)
                                                            -- Charge for updating the pointer in the instance to the new module.
                                                            tickEnergy Cost.initializeContractInstanceCreateCost
                                                            go (resumeEvent True : upgradeEvent : interruptEvent : events) =<< runInterpreter (return . WasmV1.resumeReceiveFun rrdInterruptedConfig rrdCurrentState False entryBalance WasmV1.Success Nothing)
                                    WasmV1.QueryAccountBalance{..} -> do
                                        -- Charge for querying balances of an account.
                                        tickEnergy Cost.contractInstanceQueryAccountBalanceCost
                                        -- Lookup account.
                                        maybeAccount <- getStateAccount imqabAddress
                                        case maybeAccount of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingAccount imqabAddress)
                                                                Nothing
                                                        )
                                            Just indexedAccount@(_accountIndex, account) -> do
                                                -- Lookup account balances.
                                                balance <- getCurrentAccountTotalAmount indexedAccount
                                                -- During this transaction the staked and locked amount could not have been affected.
                                                -- Hence we can simply take the relevant balance from the "state account".
                                                stake <- getAccountTotalStakedAmount account
                                                lockedAmount <- getAccountLockedAmount account
                                                -- Construct the return value.
                                                let returnValue = WasmV1.byteStringToReturnValue $ S.runPut $ do
                                                        Wasm.putAmountLE balance
                                                        Wasm.putAmountLE stake
                                                        Wasm.putAmountLE lockedAmount
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                WasmV1.Success
                                                                (Just returnValue)
                                                        )
                                    WasmV1.QueryContractBalance{..} -> do
                                        -- Charge for querying the balance of a contract.
                                        tickEnergy Cost.contractInstanceQueryContractBalanceCost
                                        -- Lookup contract balances.
                                        maybeInstanceInfo <- getCurrentContractInstance imqcbAddress
                                        case maybeInstanceInfo of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingContract imqcbAddress)
                                                                Nothing
                                                        )
                                            Just instanceInfo -> do
                                                -- Lookup contract balance.
                                                balance <- case instanceInfo of
                                                    InstanceInfoV0 ii -> getCurrentContractAmount Wasm.SV0 ii
                                                    InstanceInfoV1 ii -> getCurrentContractAmount Wasm.SV1 ii
                                                -- Construct the return value.
                                                let returnValue = WasmV1.byteStringToReturnValue $ S.runPut $ do
                                                        Wasm.putAmountLE balance
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                WasmV1.Success
                                                                (Just returnValue)
                                                        )
                                    WasmV1.QueryExchangeRates -> do
                                        -- Charge for querying the exchange rate.
                                        tickEnergy Cost.contractInstanceQueryExchangeRatesCost
                                        -- Lookup exchange rates.
                                        currentExchangeRates <- getExchangeRates
                                        -- Construct the return value.
                                        let returnValue = WasmV1.byteStringToReturnValue $ S.runPut $ do
                                                Wasm.putExchangeRateLE $ currentExchangeRates ^. euroPerEnergy
                                                Wasm.putExchangeRateLE $ currentExchangeRates ^. microGTUPerEuro
                                        -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                        -- add them here via an interrupt. They will be retained until the next interrupt.
                                        go events
                                            =<< runInterpreter
                                                ( return
                                                    . WasmV1.resumeReceiveFun
                                                        rrdInterruptedConfig
                                                        rrdCurrentState
                                                        False
                                                        entryBalance
                                                        WasmV1.Success
                                                        (Just returnValue)
                                                )
                                    WasmV1.QueryAccountKeys{..} -> do
                                        -- Charge base cost for attempting to look up an account.
                                        tickEnergy Cost.contractInstanceQueryAccountKeysBaseCost
                                        -- Lookup account.
                                        maybeAccount <- getStateAccount imqakAddress
                                        case maybeAccount of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingAccount imqakAddress)
                                                                Nothing
                                                        )
                                            Just (_accountIndex, account) -> do
                                                -- Lookup account keys
                                                keys <- getAccountVerificationKeys account
                                                -- Charge for the amount of data produced in the return value.
                                                tickEnergy (Cost.contractInstanceQueryAccountKeysReturnCost (ID.getAccountInformationNumKeys keys))
                                                -- Construct the return value.
                                                let returnValue = WasmV1.byteStringToReturnValue $ S.encode keys
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                WasmV1.Success
                                                                (Just returnValue)
                                                        )
                                    WasmV1.CheckAccountSignature{..} -> do
                                        let getSignatures = do
                                                outerLen <- S.getWord8
                                                S.getSafeSizedMapOf outerLen S.get $ do
                                                    innerLen <- S.getWord8
                                                    S.getSafeSizedMapOf innerLen S.get $ do
                                                        schemeId <- S.get
                                                        case schemeId of
                                                            SigScheme.Ed25519 -> SigScheme.Signature <$> S.getShortByteString Ed25519.signatureSize
                                            getData = do
                                                dataLen <- S.getWord32le
                                                dataPayload <- S.getByteString (fromIntegral dataLen)
                                                sigs <- getSignatures
                                                return (dataPayload, sigs)
                                            r = S.runGet getData imcasPayload
                                        tickEnergy Cost.contractInstanceQueryAccountKeysBaseCost
                                        -- Lookup account.
                                        maybeAccount <- getStateAccount imcasAddress
                                        -- TODO: Maybe we need to charge more in failed cases as well.
                                        case maybeAccount of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingAccount imcasAddress)
                                                                Nothing
                                                        )
                                            Just (_accountIndex, account) -> do
                                                case r of
                                                    Left _ ->
                                                        -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                        -- add them here via an interrupt. They will be retained until the next interrupt.
                                                        go events
                                                            =<< runInterpreter
                                                                ( return
                                                                    . WasmV1.resumeReceiveFun
                                                                        rrdInterruptedConfig
                                                                        rrdCurrentState
                                                                        False
                                                                        entryBalance
                                                                        WasmV1.SignatureDataMalformed
                                                                        Nothing
                                                                )
                                                    Right (dataPayload, sigs) -> do
                                                        -- Number of signatures to check.
                                                        let numSigs = foldl' (\l m -> l + length m) 0 sigs
                                                        -- Lookup account keys
                                                        keys <- getAccountVerificationKeys account
                                                        tickEnergy (Cost.contractInstanceCheckAccountSignatureCost (fromIntegral (BS.length dataPayload)) numSigs)
                                                        if verifyAccountSignature dataPayload sigs keys
                                                            then -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                            -- add them here via an interrupt. They will be retained until the next interrupt.
                                                                go events
                                                                    =<< runInterpreter
                                                                        ( return
                                                                            . WasmV1.resumeReceiveFun
                                                                                rrdInterruptedConfig
                                                                                rrdCurrentState
                                                                                False
                                                                                entryBalance
                                                                                WasmV1.Success
                                                                                Nothing
                                                                        )
                                                            else
                                                                go events
                                                                    =<< runInterpreter
                                                                        ( return
                                                                            . WasmV1.resumeReceiveFun
                                                                                rrdInterruptedConfig
                                                                                rrdCurrentState
                                                                                False
                                                                                entryBalance
                                                                                WasmV1.SignatureCheckFailed
                                                                                Nothing
                                                                        )
                                    WasmV1.QueryContractModuleReference{..} -> do
                                        -- Charge for querying the balance of a contract.
                                        tickEnergy Cost.contractInstanceQueryContractModuleReferenceCost
                                        -- Lookup contract balances.
                                        maybeInstanceInfo <- getCurrentContractInstance imqcmrAddress
                                        case maybeInstanceInfo of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingContract imqcmrAddress)
                                                                Nothing
                                                        )
                                            Just instanceInfo -> do
                                                let modRef = case instanceInfo of
                                                        InstanceInfoV0 ii -> GSWasm.miModuleRef $ instanceModuleInterface $ iiParameters ii
                                                        InstanceInfoV1 ii -> GSWasm.miModuleRef $ instanceModuleInterface $ iiParameters ii
                                                -- Construct the return value.
                                                let returnValue = WasmV1.byteStringToReturnValue $ S.encode modRef
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                WasmV1.Success
                                                                (Just returnValue)
                                                        )
                                    WasmV1.QueryContractName{..} -> do
                                        -- Charge for querying the balance of a contract.
                                        tickEnergy Cost.contractInstanceQueryContractNameCost
                                        -- Lookup contract balances.
                                        maybeInstanceInfo <- getCurrentContractInstance imqcnAddress
                                        case maybeInstanceInfo of
                                            Nothing ->
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                (WasmV1.Error $ WasmV1.EnvFailure $ WasmV1.MissingContract imqcnAddress)
                                                                Nothing
                                                        )
                                            Just instanceInfo -> do
                                                let name = case instanceInfo of
                                                        InstanceInfoV0 ii -> instanceInitName $ iiParameters ii
                                                        InstanceInfoV1 ii -> instanceInitName $ iiParameters ii
                                                -- Construct the return value.
                                                let returnValue =
                                                        WasmV1.byteStringToReturnValue $
                                                            GSWasm.initNameBytes name
                                                -- The Wasm execution does not reset contract events for queries, hence we do not have to
                                                -- add them here via an interrupt. They will be retained until the next interrupt.
                                                go events
                                                    =<< runInterpreter
                                                        ( return
                                                            . WasmV1.resumeReceiveFun
                                                                rrdInterruptedConfig
                                                                rrdCurrentState
                                                                False
                                                                entryBalance
                                                                WasmV1.Success
                                                                (Just returnValue)
                                                        )

            -- start contract execution.
            -- transfer the amount from the sender to the contract at the start. This is so that the contract may immediately use it
            -- for, e.g., forwarding.
            withToContractAmountV1 sender istance transferAmount $ do
                foreignModel <- getRuntimeReprV1 model
                artifact <- liftLocal $ getModuleArtifact (GSWasm.miModule moduleInterface)
                go [] =<< runInterpreter (return . WasmV1.applyReceiveFun artifact cm receiveCtx receiveName useFallback parameter transferAmount foreignModel rcConfig enableCopyMetering)
  where
    rcConfig =
        WasmV1.RuntimeConfig
            { rcSupportChainQueries = supportsChainQueryContracts $ protocolVersion @(MPV m),
              rcMaxParameterLen = Wasm.maxParameterLen $ protocolVersion @(MPV m),
              -- Check whether the number of logs and the size of return values are limited in the current protocol version.
              rcLimitLogsAndRvs = Wasm.limitLogsAndReturnValues $ protocolVersion @(MPV m),
              rcFixRollbacks = demoteProtocolVersion (protocolVersion @(MPV m)) >= P6,
              rcSupportAccountSignatureChecks = supportsAccountSignatureChecks $ protocolVersion @(MPV m),
              rcSupportContractInspectionQueries = supportsContractInspectionQueries $ protocolVersion @(MPV m)
            }
    enableCopyMetering = applyCopyMetering $ protocolVersion @(MPV m)
    transferAccountSync ::
        AccountAddress -> -- The target account address.
        UInstanceInfoV m GSWasm.V1 -> -- The sender of this transfer.
        Amount -> -- The amount to transfer.
        ExceptT WasmV1.EnvFailure (LocalT r m) [Event' supplemented]
    -- The events resulting from the transfer.
    transferAccountSync accAddr senderInstance tAmount = do
        -- charge at the beginning, successful and failed transfers will have the same cost.
        -- Check whether the sender has the amount to be transferred and reject the transaction if not.
        senderamount <- lift $ do
            tickEnergy Cost.simpleTransferCost
            getCurrentContractAmount Wasm.SV1 senderInstance
        let addr = AddressContract (instanceAddress senderInstance)
        unless (senderamount >= tAmount) $! throwError (WasmV1.AmountTooLarge addr tAmount)
        -- Check whether target account exists and get it.
        lift (getStateAccount accAddr) >>= \case
            Nothing -> throwError (WasmV1.MissingAccount accAddr)
            Just targetAccount ->
                -- Add the transfer to the current changeset and return the corresponding event.
                lift
                    ( withContractToAccountAmountV1 (instanceAddress senderInstance) targetAccount tAmount $
                        return [Transferred addr tAmount (AddressAccount accAddr)]
                    )

-- | Invoke a V0 contract and process any generated messages.
-- This includes the transfer of an amount from the sending account or instance.
-- Recursively do the same for new messages created by contracts (from left to right, depth first).
-- The target contract must exist, so that its state can be looked up.
handleContractUpdateV0 ::
    forall r m supplemented.
    (StaticInformation m, AccountOperations m, ContractStateOperations m, ModuleQuery m, MonadProtocolVersion m) =>
    -- | Current call depth.
    Word ->
    -- | The address that was used to send the top-level transaction.
    AccountAddress ->
    -- | The current state of the target contract of the transaction, which must exist.
    UInstanceInfoV m GSWasm.V0 ->
    -- | The sender of the message (contract instance or account). In case this is
    --  a contract the first parameter is the owner account of the instance. In case this is an account
    --  (i.e., this is called from a top-level transaction) the value is a pair of the address that was used
    --  as the sender address of the transaction, and the account to which it points.
    (Amount -> LocalT r m (Address, [ID.RawAccountCredential], (Either (Wasm.WasmVersion, ContractAddress) AccountIndex))) ->
    -- | The amount to be transferred from the sender of the message to the receiver.
    Amount ->
    -- | Name of the contract to invoke.
    Wasm.ReceiveName ->
    -- | Message to invoke the receive method with.
    Wasm.Parameter ->
    -- | The events resulting from processing the message and all recursively processed messages.
    LocalT r m [Event' supplemented]
handleContractUpdateV0 depth originAddr istance checkAndGetSender transferAmount receiveName parameter = do
    unless (Cost.allowedContractCallDepth (protocolVersion @(MPV m)) depth) $
        rejectTransaction RuntimeFailure
    -- Cover administrative costs.
    tickEnergy Cost.updateContractInstanceBaseCost

    -- Check whether the sender of the message has enough on its account/instance for the transfer.
    -- If the amount is not sufficient, the top-level transaction is rejected.
    -- Note that this returns the address that was used in the top-level transaction, or the contract address.
    -- In the former case the credentials are credentials of the account, in the
    -- latter they are credentials of the owner account.
    (senderAddr, senderCredentials, sender) <- checkAndGetSender transferAmount

    let iParams = iiParameters istance
    let cref = instanceAddress iParams
    let receivefuns = instanceReceiveFuns iParams
    unless (Set.member receiveName receivefuns) $
        rejectTransaction $
            InvalidReceiveMethod (GSWasm.miModuleRef . instanceModuleInterface $ iParams) receiveName
    -- Now we also check that the owner account of the receiver instance has at least one valid credential
    -- and reject the transaction if not.
    let ownerAccountAddress = instanceOwner iParams
    -- The invariants maintained by global state should ensure that an owner account always exists.
    -- However we are defensive here and reject the transaction instead of panicking in case it does not.
    ownerAccount <- getStateAccount ownerAccountAddress `rejectingWith` InvalidAccountReference ownerAccountAddress
    cm <- getChainMetadata

    -- We have established that the owner account of the receiver instance has at least one valid credential.
    let receiveCtx =
            Wasm.ReceiveContext
                { invoker = originAddr,
                  selfAddress = cref,
                  selfBalance = iiBalance istance,
                  sender = senderAddr,
                  owner = instanceOwner iParams,
                  rcSenderPolicies = map Wasm.mkSenderPolicy senderCredentials
                }
    -- Now run the receive function on the message. This ticks energy during execution, failing when running out of energy.
    -- FIXME: Once errors can be caught in smart contracts update this to not terminate the transaction.
    let iface = instanceModuleInterface iParams
    -- charge for looking up the module
    tickEnergy $ Cost.lookupModule (protocolVersion @(MPV m)) (GSWasm.miModuleSize iface)

    model <- getRuntimeReprV0 (iiState istance)
    artifact <- liftLocal $ getModuleArtifact (GSWasm.miModule iface)
    let maxParameterLen = Wasm.maxParameterLen $ protocolVersion @(MPV m)
    -- Check whether the number of logs and the size of return values are limited in the current protocol version.
    let limitLogsAndRvs = Wasm.limitLogsAndReturnValues $ protocolVersion @(MPV m)
    let enableCopyMetering = applyCopyMetering $ protocolVersion @(MPV m)
    result <-
        runInterpreter (return . WasmV0.applyReceiveFun artifact cm receiveCtx receiveName parameter maxParameterLen limitLogsAndRvs enableCopyMetering transferAmount model)
            `rejectingWith'` wasmRejectToRejectReasonReceive cref receiveName parameter

    -- If we reach here the contract accepted the message and returned a new state as well as outgoing messages.
    let newModel = Wasm.newState result
        txOut = Wasm.messages result
    -- If we reached here we will charge for attempting to store this state. If
    -- this message is part of a larger `and` composition then it is possible that
    -- the contract will not actually be stored. We are not doing that because it
    -- increases complexity and makes tracking of energy even less local than it
    -- is now.
    -- TODO We might want to change this behaviour to prevent charging for storage that is not done.
    tickEnergyStoreStateV0 newModel
    -- Process the generated messages in the new context (transferred amount, updated state) in
    -- sequence from left to right, depth first.
    withToContractAmountV0 sender istance transferAmount $
        withInstanceStateV0 istance newModel $ do
            let initEvent =
                    Updated
                        { euAddress = cref,
                          euInstigator = senderAddr,
                          euAmount = transferAmount,
                          euMessage = parameter,
                          euReceiveName = receiveName,
                          euContractVersion = Wasm.V0,
                          euEvents = Wasm.logs result
                        }
            foldEvents depth originAddr (ownerAccount, istance) initEvent txOut

-- Cost of a step in the traversal of the actions tree. We need to charge for
-- this separately to prevent problems with exponentially sized trees
-- (exponential in the size of their representation). Based on benchmarks we can
-- handle the worst case, which is a tree consisting solely of Accept and And
-- nodes, of 300000 accepts well in about half the time we have for making a
-- block. Thus we set the cost to 10 so that it both prevents abuse, but also
-- so that it is cheap enough not be negligible compared to transfer costs
-- for trees that have genuine utility.
traversalStepCost :: Energy
traversalStepCost = 10

foldEvents ::
    (StaticInformation m, AccountOperations m, ContractStateOperations m, ModuleQuery m, MonadProtocolVersion m) =>
    -- | Current call depth.
    Word ->
    -- | Address that was used in the top-level transaction.
    AccountAddress ->
    -- | Instance that generated the events.
    (IndexedAccount m, UInstanceInfoV m GSWasm.V0) ->
    -- | Event generated by the invocation of the instance.
    Event' supplemented ->
    -- | Actions to perform
    Wasm.ActionsTree ->
    -- | List of events in order that transactions were traversed.
    LocalT r m [Event' supplemented]
foldEvents depth originAddr istance initEvent = fmap (initEvent :) . go
  where
    go Wasm.TSend{..} = do
        getCurrentContractInstanceTicking erAddr >>= \case
            InstanceInfoV0 cinstance ->
                handleContractUpdateV0
                    depth
                    originAddr
                    cinstance
                    (uncurry checkAndGetBalanceInstanceV0 istance)
                    erAmount
                    erName
                    erParameter
            InstanceInfoV1 cinstance ->
                let c =
                        handleContractUpdateV1
                            depth
                            originAddr
                            cinstance
                            (uncurry checkAndGetBalanceInstanceV1 istance)
                            erAmount
                            erName
                            erParameter
                in  snd <$> (c `rejectingWith'` WasmV1.cerToRejectReasonReceive erAddr erName erParameter)
    go Wasm.TSimpleTransfer{..} = do
        handleTransferAccount erTo (snd istance) erAmount
    go (Wasm.And l r) = do
        tickEnergy traversalStepCost
        resL <- go l
        resR <- go r
        return (resL ++ resR)
    -- FIXME: This will not retain logs from the left run if it fails.
    -- We might want to include the information on why the right-side
    -- was run in the output event list.
    go (Wasm.Or l r) = do
        tickEnergy traversalStepCost
        go l `orElse` go r
    go Wasm.Accept = return []

-- | Construct the address and a list of credentials of the sender. If the sender
--  is an account, this is the address of the account that was used in the
--  transaction, together with the list of credentials of that account, ordered
--  by credential index. If the sender is a smart contract the returned address
--  will be a contract address, and the credentials will be of the owner account.
mkSenderAddrCredentials ::
    (AccountOperations m) =>
    Either (IndexedAccount m, ContractAddress) (AccountAddress, IndexedAccount m) ->
    m (Address, [ID.RawAccountCredential])
mkSenderAddrCredentials sender =
    case sender of
        Left (ownerAccount, iaddr) -> do
            credentials <- getAccountCredentials (snd ownerAccount)
            return (AddressContract iaddr, map snd (OrdMap.toAscList credentials))
        Right (usedAddress, (_, acc)) -> do
            let addr = AddressAccount usedAddress
            credentials <- getAccountCredentials acc
            return (addr, map snd (OrdMap.toAscList credentials))

-- | Handle the transfer of an amount from a **V0 contract instance** to an account.
handleTransferAccount ::
    forall m supplemented.
    (TransactionMonad m) =>
    -- | The target account address.
    AccountAddress ->
    -- | The sender of this transfer.
    UInstanceInfoV m GSWasm.V0 ->
    -- | The amount to transfer.
    Amount ->
    -- | The events resulting from the transfer.
    m [Event' supplemented]
handleTransferAccount accAddr senderInstance transferamount = do
    -- charge at the beginning, successful and failed transfers will have the same cost.
    tickEnergy Cost.simpleTransferCost
    -- Check whether the sender has the amount to be transferred and reject the transaction if not.
    senderamount <- getCurrentContractAmount Wasm.SV0 senderInstance
    let addr = AddressContract (instanceAddress senderInstance)
    unless (senderamount >= transferamount) $! rejectTransaction (AmountTooLarge addr transferamount)

    -- Check whether target account exists and get it.
    targetAccount <- getStateAccount accAddr `rejectingWith` InvalidAccountReference accAddr

    -- Add the transfer to the current changeset and return the corresponding event.
    withContractToAccountAmountV0 (instanceAddress senderInstance) targetAccount transferamount $
        return [Transferred addr transferamount (AddressAccount accAddr)]

-- | Run the interpreter with the remaining amount of energy. If the interpreter
--  runs out of energy set the remaining gas to 0 and reject the transaction,
--  otherwise decrease the consumed amount of energy and return the result.
{-# INLINE runInterpreter #-}
runInterpreter :: (TransactionMonad m) => (Wasm.InterpreterEnergy -> m (Maybe (a, Wasm.InterpreterEnergy))) -> m a
runInterpreter f = withExternal $ \availableEnergy -> do
    f availableEnergy >>= \case
        Nothing -> return Nothing
        Just (result, remainingEnergy) -> do
            -- the following relies on the interpreter ensuring
            -- remainingEnergy <= availableEnergy. Since both of these
            -- values are unsigned the computation will otherwise overflow.
            -- Even if this happens it is likely to simply cause an 'OutOfEnergy'
            -- or outOfBlockEnergy termination.
            let usedEnergy = availableEnergy - remainingEnergy
            return (Just (result, usedEnergy))

-- | A simple sigma protocol to check knowledge of secret key.
checkElectionKeyProof :: BS.ByteString -> BakerElectionVerifyKey -> Proofs.Dlog25519Proof -> Bool
checkElectionKeyProof = Proofs.checkDlog25519ProofVRF

-- | A simple sigma protocol to check knowledge of secret key.
checkSignatureVerifyKeyProof :: BS.ByteString -> BakerSignVerifyKey -> Proofs.Dlog25519Proof -> Bool
checkSignatureVerifyKeyProof = Proofs.checkDlog25519ProofBlock

-- | Add a baker for the sender account. The logic is as follows:
--
--   * The transaction fails ('InsufficientBalanceForBakerStake') if the balance on the account
--     (less the energy deposit) is below the amount to stake.
--   * The transaction fails ('InvalidProof') if any of the key ownership proofs is invalid.
--   * The transaction fails ('AlreadyBaker') if the account is already a baker.
--   * The transaction fails ('DuplicateAggregationKey') if the aggregation key is used by another baker.
--   * The transaction succeeds ('BASuccess') if it passes all the above checks; the baker is
--     then recorded on the account, its stake becoming locked, and registered as a baker.
--     It will be able to start in the epoch after next.
--
--  It is assumed that the sender account has been verified to exist and
--  have sufficient balance to cover the deposit. If it does not exist, then
--  the transaction could fail (after checking the proofs) with 'InvalidAccountReference'.
--  If the balance check has not been made, the behaviour is undefined. (Most likely,
--  this will lead to an underflow and an invariant violation.)
handleAddBaker ::
    (AccountVersionFor (MPV m) ~ 'AccountV0, ChainParametersVersionFor (MPV m) ~ 'ChainParametersV0, BlockStateOperations m) =>
    WithDepositContext m ->
    BakerElectionVerifyKey ->
    BakerSignVerifyKey ->
    BakerAggregationVerifyKey ->
    Proofs.Dlog25519Proof ->
    Proofs.Dlog25519Proof ->
    BakerAggregationProof ->
    -- | Initial stake amount
    Amount ->
    -- | Whether to restake the baker's earnings
    Bool ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleAddBaker wtc abElectionVerifyKey abSignatureVerifyKey abAggregationVerifyKey abProofSig abProofElection abProofAggregation abBakingStake abRestakeEarnings =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = do
        tickEnergy Cost.addBakerCost
        -- Get the total amount on the account, including locked amounts,
        -- less the deposit.
        getCurrentAccountTotalAmount senderAccount
    k _ls accountBalance = do
        let challenge = addBakerChallenge senderAddress abElectionVerifyKey abSignatureVerifyKey abAggregationVerifyKey
            electionP = checkElectionKeyProof challenge abElectionVerifyKey abProofElection
            signP = checkSignatureVerifyKeyProof challenge abSignatureVerifyKey abProofSig
            aggregationP = Bls.checkProofOfKnowledgeSK challenge abProofAggregation abAggregationVerifyKey

        if accountBalance < abBakingStake
            then -- The balance is insufficient.
                return (TxReject InsufficientBalanceForBakerStake)
            else
                if electionP && signP && aggregationP
                    then do
                        -- The proof validates that the baker owns all the private keys,
                        -- thus we can try to create the baker.
                        res <-
                            addBaker
                                (fst senderAccount)
                                BI.BakerAdd
                                    { baKeys =
                                        BI.BakerKeyUpdate
                                            { bkuSignKey = abSignatureVerifyKey,
                                              bkuAggregationKey = abAggregationVerifyKey,
                                              bkuElectionKey = abElectionVerifyKey
                                            },
                                      baStake = abBakingStake,
                                      baStakeEarnings = abRestakeEarnings
                                    }
                        case res of
                            BI.BASuccess bid -> do
                                let baddEvt =
                                        BakerAdded
                                            { ebaBakerId = bid,
                                              ebaAccount = senderAddress,
                                              ebaSignKey = abSignatureVerifyKey,
                                              ebaElectionKey = abElectionVerifyKey,
                                              ebaAggregationKey = abAggregationVerifyKey,
                                              ebaStake = abBakingStake,
                                              ebaRestakeEarnings = abRestakeEarnings
                                            }
                                return (TxSuccess [baddEvt])
                            BI.BAInvalidAccount ->
                                -- This case should not be possible because the account was already resolved
                                return (TxReject (InvalidAccountReference senderAddress))
                            BI.BAAlreadyBaker bid -> return (TxReject (AlreadyABaker bid))
                            BI.BADuplicateAggregationKey -> return (TxReject (DuplicateAggregationKey abAggregationVerifyKey))
                            BI.BAStakeUnderThreshold -> return (TxReject StakeUnderMinimumThresholdForBaking)
                    else return (TxReject InvalidProof)

-- | Argument to configure baker 'withDeposit' continuation.
data ConfigureBakerCont (av :: AccountVersion)
    = CBCAdd
        { -- | When flexible cooldown is supported, we can add a baker when there already is a
          --  delegator on the account, but we have to remove the delegator first. This flag indicates
          --  if there is a delegator to remove.
          cbcRemoveDelegator :: !(Conditionally (SupportsFlexibleCooldown av) Bool),
          -- | The parameters defining the baker to add.
          cbcValidatorAdd :: !BI.ValidatorAdd
        }
    | CBCUpdate
        { -- | The parameters defining the update to the baker.
          cbcValidatorUpdate :: !BI.ValidatorUpdate
        }

-- | Check that the ownership proofs for keys used for a configure baker transaction are valid.
checkConfigureBakerKeys :: AccountAddress -> BakerKeysWithProofs -> Bool
checkConfigureBakerKeys senderAddress BakerKeysWithProofs{..} =
    electionP && signP && aggregationP
  where
    challenge = configureBakerKeyChallenge senderAddress bkwpElectionVerifyKey bkwpSignatureVerifyKey bkwpAggregationVerifyKey
    electionP = checkElectionKeyProof challenge bkwpElectionVerifyKey bkwpProofElection
    signP = checkSignatureVerifyKeyProof challenge bkwpSignatureVerifyKey bkwpProofSig
    aggregationP = Bls.checkProofOfKnowledgeSK challenge bkwpProofAggregation bkwpAggregationVerifyKey

-- | Handler for a configure baker transaction.
handleConfigureBaker ::
    forall m.
    ( PVSupportsDelegation (MPV m),
      BlockStateOperations m
    ) =>
    WithDepositContext m ->
    -- | The equity capital of the baker
    Maybe Amount ->
    -- | Whether the baker's earnings are restaked
    Maybe Bool ->
    -- | Whether the pool is open for delegators
    Maybe OpenStatus ->
    -- | The key/proof pairs to verify baker.
    Maybe BakerKeysWithProofs ->
    -- | The URL referencing the baker's metadata.
    Maybe UrlText ->
    -- | The commission the pool owner takes on transaction fees.
    Maybe AmountFraction ->
    -- | The commission the pool owner takes on baking rewards.
    Maybe AmountFraction ->
    -- | The commission the pool owner takes on finalization rewards.
    Maybe AmountFraction ->
    -- | Whether to suspend/resume the baker.
    Maybe Bool ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleConfigureBaker
    wtc
    cbCapital
    cbRestakeEarnings
    cbOpenForDelegation
    cbKeysWithProofs
    cbMetadataURL
    cbTransactionFeeCommission
    cbBakingRewardCommission
    cbFinalizationRewardCommission
    cbSuspend =
        withDeposit wtc tickGetArgAndBalance (const executeConfigure)
      where
        senderAccount = wtc ^. wtcSenderAccount
        senderAccountIndex = fst senderAccount
        bid = BakerId senderAccountIndex
        senderAddress = wtc ^. wtcSenderAddress
        flexibleCooldown = sSupportsFlexibleCooldown (accountVersion @(AccountVersionFor (MPV m)))
        mCBCAdd ::
            Conditionally (SupportsFlexibleCooldown (AccountVersionFor (MPV m))) Bool ->
            Amount ->
            Bool ->
            Maybe (ConfigureBakerCont (AccountVersionFor (MPV m)))
        mCBCAdd removeDelegator vaCapital vaRestakeEarnings = do
            vaKeys <- BI.bakerKeysWithoutProofs <$> cbKeysWithProofs
            _transactionCommission <- cbTransactionFeeCommission
            _bakingCommission <- cbBakingRewardCommission
            _finalizationCommission <- cbFinalizationRewardCommission
            let vaCommissionRates = CommissionRates{..}
            vaOpenForDelegation <- cbOpenForDelegation
            vaMetadataURL <- cbMetadataURL
            let vaSuspended = fromMaybe False cbSuspend
            return
                CBCAdd
                    { cbcRemoveDelegator = removeDelegator,
                      cbcValidatorAdd = BI.ValidatorAdd{..}
                    }
        makeArg = do
            accountStake <- getAccountStake (snd senderAccount)
            case accountStake of
                AccountStakeNone -> do
                    let removeDelegator = conditionally flexibleCooldown False
                    case join $ mCBCAdd removeDelegator <$> cbCapital <*> cbRestakeEarnings of
                        Just va -> return va
                        Nothing -> rejectTransaction MissingBakerAddParameters
                AccountStakeDelegate del -> case flexibleCooldown of
                    SFalse -> rejectTransaction AlreadyADelegator
                    STrue -> do
                        -- Where flexible cooldown is supported, we can transition from a
                        -- delegator to a validator. If the stake amount or restake earnings
                        -- flags are not specified, we inherit them from the delegator.
                        let capital = fromMaybe (_delegationStakedAmount del) cbCapital
                        let restake = fromMaybe (_delegationStakeEarnings del) cbRestakeEarnings
                        case mCBCAdd (CTrue True) capital restake of
                            Just va -> return va
                            Nothing -> rejectTransaction MissingBakerAddParameters
                AccountStakeBaker _ -> do
                    return
                        CBCUpdate
                            { cbcValidatorUpdate =
                                BI.ValidatorUpdate
                                    { vuKeys = BI.bakerKeysWithoutProofs <$> cbKeysWithProofs,
                                      vuCapital = cbCapital,
                                      vuRestakeEarnings = cbRestakeEarnings,
                                      vuMetadataURL = cbMetadataURL,
                                      vuTransactionFeeCommission = cbTransactionFeeCommission,
                                      vuBakingRewardCommission = cbBakingRewardCommission,
                                      vuFinalizationRewardCommission = cbFinalizationRewardCommission,
                                      vuOpenForDelegation = cbOpenForDelegation,
                                      vuSuspend = cbSuspend
                                    }
                            }
        tickGetArgAndBalance = do
            -- Charge the energy cost before checking the validity of the parameters.
            if isJust cbKeysWithProofs
                then tickEnergy Cost.configureBakerCostWithKeys
                else tickEnergy Cost.configureBakerCostWithoutKeys
            arg <- makeArg
            (arg,) <$> getCurrentAccountTotalAmount senderAccount
        -- Check the proofs are valid, if we are updating the keys.
        -- (If there is no key update, then this is trivially 'True'.)
        proofsValid = maybe True (checkConfigureBakerKeys senderAddress) cbKeysWithProofs
        executeConfigure (CBCAdd{..}, accountBalance)
            | accountBalance < BI.vaCapital cbcValidatorAdd =
                return (TxReject InsufficientBalanceForBakerStake)
            | not proofsValid =
                return (TxReject InvalidProof)
            | otherwise = do
                (removedDelegator, removeStake) <- case cbcRemoveDelegator of
                    CTrue True -> do
                        cm <- getChainMetadata
                        return (True, RemoveExistingStake (slotTime cm))
                    _ -> return (False, NoExistingStake)
                addValidator senderAccountIndex removeStake cbcValidatorAdd <&> \case
                    Left failure -> rejectResult failure
                    Right () -> addResult removedDelegator cbcValidatorAdd
        executeConfigure (CBCUpdate{..}, accountBalance)
            | Just newCapital <- cbCapital,
              accountBalance < newCapital =
                return (TxReject InsufficientBalanceForBakerStake)
            | not proofsValid =
                return (TxReject InvalidProof)
            | otherwise = do
                cm <- getChainMetadata
                updateValidator (slotTime cm) senderAccountIndex cbcValidatorUpdate <&> \case
                    Left failure -> rejectResult failure
                    Right changes -> updateResult changes
        addResult removedDelegator BI.ValidatorAdd{vaCommissionRates = CommissionRates{..}, ..} =
            TxSuccess $
                [DelegationRemoved (DelegatorId senderAccountIndex) senderAddress | removedDelegator]
                    ++ [ BakerAdded
                            { ebaBakerId = bid,
                              ebaAccount = senderAddress,
                              ebaSignKey = BI.bkuSignKey vaKeys,
                              ebaElectionKey = BI.bkuElectionKey vaKeys,
                              ebaAggregationKey = BI.bkuAggregationKey vaKeys,
                              ebaStake = vaCapital,
                              ebaRestakeEarnings = vaRestakeEarnings
                            },
                         BakerSetRestakeEarnings bid senderAddress vaRestakeEarnings,
                         BakerSetOpenStatus bid senderAddress vaOpenForDelegation,
                         BakerSetMetadataURL bid senderAddress vaMetadataURL,
                         BakerSetTransactionFeeCommission bid senderAddress _transactionCommission,
                         BakerSetBakingRewardCommission bid senderAddress _bakingCommission,
                         BakerSetFinalizationRewardCommission bid senderAddress _finalizationCommission
                       ]
        updateResult changes =
            TxSuccess $
                changes <&> \case
                    BI.BakerConfigureStakeIncreased newStake ->
                        BakerStakeIncreased bid senderAddress newStake
                    BI.BakerConfigureStakeReduced newStake
                        | newStake == 0 -> BakerRemoved bid senderAddress
                        | otherwise -> BakerStakeDecreased bid senderAddress newStake
                    BI.BakerConfigureRestakeEarnings newRestakeEarnings ->
                        BakerSetRestakeEarnings bid senderAddress newRestakeEarnings
                    BI.BakerConfigureOpenForDelegation newOpenStatus ->
                        BakerSetOpenStatus bid senderAddress newOpenStatus
                    BI.BakerConfigureUpdateKeys BI.BakerKeyUpdate{..} ->
                        BakerKeysUpdated
                            { ebkuBakerId = bid,
                              ebkuAccount = senderAddress,
                              ebkuSignKey = bkuSignKey,
                              ebkuElectionKey = bkuElectionKey,
                              ebkuAggregationKey = bkuAggregationKey
                            }
                    BI.BakerConfigureMetadataURL newMetadataURL ->
                        BakerSetMetadataURL bid senderAddress newMetadataURL
                    BI.BakerConfigureTransactionFeeCommission transactionFeeCommission ->
                        BakerSetTransactionFeeCommission bid senderAddress transactionFeeCommission
                    BI.BakerConfigureBakingRewardCommission bakingRewardCommission ->
                        BakerSetBakingRewardCommission bid senderAddress bakingRewardCommission
                    BI.BakerConfigureFinalizationRewardCommission finalizationRewardCommission ->
                        BakerSetFinalizationRewardCommission bid senderAddress finalizationRewardCommission
                    BI.BakerConfigureSuspended -> BakerSuspended bid senderAddress
                    BI.BakerConfigureResumed -> BakerResumed bid senderAddress
        rejectResult failure =
            TxReject $! case failure of
                BI.VCFStakeUnderThreshold -> StakeUnderMinimumThresholdForBaking
                BI.VCFTransactionFeeCommissionNotInRange -> TransactionFeeCommissionNotInRange
                BI.VCFBakingRewardCommissionNotInRange -> BakingRewardCommissionNotInRange
                BI.VCFFinalizationRewardCommissionNotInRange -> FinalizationRewardCommissionNotInRange
                BI.VCFDuplicateAggregationKey key -> DuplicateAggregationKey key
                BI.VCFChangePending -> BakerInCooldown

-- | Argument to the 'withDeposit' continuation for 'handleConfigureDelegation'.
data ConfigureDelegationCont (av :: AccountVersion)
    = CDCAdd
        { -- | When flexible cooldown is supported, we can add a delegator when there already is
          -- a validator on the account, but we have to remove the validator first. This flag
          -- indicates if there is a validator to remove.
          cdcRemoveValidator :: !(Conditionally (SupportsFlexibleCooldown av) Bool),
          -- | The parameters defining the delegator to add.
          cdcDelegatorAdd :: !BI.DelegatorAdd
        }
    | CDCUpdate
        { -- | The parameters defining the update to the delegator.
          cdcDelegatorUpdate :: !BI.DelegatorUpdate
        }

-- | Handler for a configure delegation transaction.
handleConfigureDelegation ::
    forall m.
    (PVSupportsDelegation (MPV m), BlockStateOperations m) =>
    WithDepositContext m ->
    Maybe Amount ->
    Maybe Bool ->
    Maybe DelegationTarget ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleConfigureDelegation wtc cdCapital cdRestakeEarnings cdDelegationTarget =
    withDeposit wtc tickAndGetAccountBalance (const executeConfigure)
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAccountIndex = fst senderAccount
    did = DelegatorId senderAccountIndex
    senderAddress = wtc ^. wtcSenderAddress

    flexibleCooldown = sSupportsFlexibleCooldown (accountVersion @(AccountVersionFor (MPV m)))
    tickAndGetAccountBalance = do
        -- Charge the energy cost and then check the validity of the parameters.
        tickEnergy Cost.configureDelegationCost
        accountStake <- getAccountStake (snd senderAccount)
        arg :: (ConfigureDelegationCont (AccountVersionFor (MPV m))) <- case accountStake of
            AccountStakeNone -> case mDelegatorAdd of
                Just da | BI.daCapital da == 0 -> rejectTransaction InsufficientDelegationStake
                Just da -> return (CDCAdd (conditionally flexibleCooldown False) da)
                Nothing -> rejectTransaction MissingDelegationAddParameters
              where
                mDelegatorAdd = do
                    daCapital <- cdCapital
                    daRestakeEarnings <- cdRestakeEarnings
                    daDelegationTarget <- cdDelegationTarget
                    return BI.DelegatorAdd{..}
            AccountStakeBaker ab -> case flexibleCooldown of
                SFalse ->
                    rejectTransaction . AlreadyABaker $
                        ab ^. accountBakerInfo . bieBakerInfo . bakerIdentity
                STrue -> case mDelegatorAdd of
                    Just da | BI.daCapital da == 0 -> rejectTransaction InsufficientDelegationStake
                    Just da -> return (CDCAdd (CTrue True) da)
                    Nothing -> rejectTransaction MissingDelegationAddParameters
                  where
                    mDelegatorAdd = do
                        let daCapital = fromMaybe (ab ^. stakedAmount) cdCapital
                        let daRestakeEarnings = fromMaybe (ab ^. stakeEarnings) cdRestakeEarnings
                        daDelegationTarget <- cdDelegationTarget
                        return BI.DelegatorAdd{..}
            AccountStakeDelegate _ ->
                return $
                    CDCUpdate
                        BI.DelegatorUpdate
                            { duCapital = cdCapital,
                              duRestakeEarnings = cdRestakeEarnings,
                              duDelegationTarget = cdDelegationTarget
                            }
        (arg,) <$> getCurrentAccountTotalAmount senderAccount
    executeConfigure (CDCAdd{..}, accountBalance)
        | accountBalance < BI.daCapital cdcDelegatorAdd =
            return (TxReject InsufficientBalanceForDelegationStake)
        | otherwise = do
            (removedValidator, removeStake) <- case cdcRemoveValidator of
                CTrue True -> do
                    cm <- getChainMetadata
                    return (True, RemoveExistingStake (slotTime cm))
                _ -> return (False, NoExistingStake)
            addDelegator senderAccountIndex removeStake cdcDelegatorAdd <&> \case
                Left failure -> rejectResult failure
                Right () -> addResult removedValidator cdcDelegatorAdd
    executeConfigure (CDCUpdate{..}, accountBalance)
        | Just newCapital <- cdCapital,
          accountBalance < newCapital =
            return (TxReject InsufficientBalanceForDelegationStake)
        | otherwise = do
            cm <- getChainMetadata
            updateDelegator (slotTime cm) senderAccountIndex cdcDelegatorUpdate <&> \case
                Left failure -> rejectResult failure
                Right changes -> updateResult changes

    addResult removedValidator BI.DelegatorAdd{..} =
        TxSuccess $
            [BakerRemoved (BakerId senderAccountIndex) senderAddress | removedValidator]
                ++ [ DelegationAdded
                        { edaDelegatorId = did,
                          edaAccount = senderAddress
                        },
                     DelegationSetDelegationTarget did senderAddress daDelegationTarget,
                     DelegationSetRestakeEarnings did senderAddress daRestakeEarnings,
                     DelegationStakeIncreased did senderAddress daCapital
                   ]
    updateResult changes =
        TxSuccess $
            changes <&> \case
                BI.DelegationConfigureStakeIncreased newStake ->
                    DelegationStakeIncreased did senderAddress newStake
                BI.DelegationConfigureStakeReduced newStake
                    | newStake == 0 -> DelegationRemoved did senderAddress
                    | otherwise -> DelegationStakeDecreased did senderAddress newStake
                BI.DelegationConfigureRestakeEarnings newRestakeEarnings ->
                    DelegationSetRestakeEarnings did senderAddress newRestakeEarnings
                BI.DelegationConfigureDelegationTarget newDelegationTarget ->
                    DelegationSetDelegationTarget did senderAddress newDelegationTarget
    rejectResult = \case
        BI.DCFChangePending -> TxReject DelegatorInCooldown
        BI.DCFInvalidDelegationTarget bid -> TxReject (DelegationTargetNotABaker bid)
        BI.DCFPoolStakeOverThreshold -> TxReject StakeOverMaximumThresholdForPool
        BI.DCFPoolOverDelegated -> TxReject PoolWouldBecomeOverDelegated
        BI.DCFPoolClosed -> TxReject PoolClosed

-- | Remove the baker for an account. The logic is as follows:
--
--   * If the account is not a baker, the transaction fails ('NotABaker').
--   * If the account is the cool-down period for another baker change, the transaction fails ('BakerInCooldown').
--   * Otherwise, the baker is removed, which takes effect after the cool-down period.
handleRemoveBaker ::
    (AccountVersionFor (MPV m) ~ 'AccountV0, ChainParametersVersionFor (MPV m) ~ 'ChainParametersV0, BlockStateOperations m) =>
    WithDepositContext m ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleRemoveBaker wtc =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = tickEnergy Cost.removeBakerCost
    k _ls () = do
        res <- removeBaker (fst senderAccount)
        case res of
            BI.BRRemoved bid _ -> do
                let brEvt =
                        BakerRemoved
                            { ebrBakerId = bid,
                              ebrAccount = senderAddress
                            }
                return (TxSuccess [brEvt])
            BI.BRInvalidBaker -> return (TxReject (NotABaker senderAddress))
            BI.BRChangePending _ -> return (TxReject BakerInCooldown)

handleUpdateBakerStake ::
    (AccountVersionFor (MPV m) ~ 'AccountV0, ChainParametersVersionFor (MPV m) ~ 'ChainParametersV0, BlockStateOperations m) =>
    WithDepositContext m ->
    -- | new stake
    Amount ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleUpdateBakerStake wtc newStake =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = do
        tickEnergy Cost.updateBakerStakeCost
        -- Get the total amount on the account, including locked amounts,
        -- less the deposit.
        getCurrentAccountTotalAmount senderAccount
    k _ls accountBalance = do
        if accountBalance < newStake
            then -- The balance is insufficient.
                return (TxReject InsufficientBalanceForBakerStake)
            else do
                res <- updateBakerStake (fst senderAccount) newStake
                case res of
                    BI.BSUChangePending _ -> return (TxReject BakerInCooldown)
                    BI.BSUStakeIncreased bid ->
                        return (TxSuccess [BakerStakeIncreased bid senderAddress newStake])
                    BI.BSUStakeReduced bid _ ->
                        return (TxSuccess [BakerStakeDecreased bid senderAddress newStake])
                    BI.BSUStakeUnchanged _ ->
                        return (TxSuccess [])
                    BI.BSUInvalidBaker ->
                        -- Since we resolved the account already, this happens only if the account is not a baker.
                        return (TxReject (NotABaker senderAddress))
                    BI.BSUStakeUnderThreshold ->
                        return (TxReject StakeUnderMinimumThresholdForBaking)

handleUpdateBakerRestakeEarnings ::
    (AccountVersionFor (MPV m) ~ 'AccountV0, BlockStateOperations m) =>
    WithDepositContext m ->
    -- | Whether to restake earnings
    Bool ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleUpdateBakerRestakeEarnings wtc newRestakeEarnings = withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = tickEnergy Cost.updateBakerRestakeCost
    k _ls () = do
        res <- updateBakerRestakeEarnings (fst senderAccount) newRestakeEarnings
        case res of
            BI.BREUUpdated bid ->
                return (TxSuccess [BakerSetRestakeEarnings bid senderAddress newRestakeEarnings])
            BI.BREUInvalidBaker ->
                -- Since we resolved the account already, this happens only if the account is not a baker.
                return (TxReject (NotABaker senderAddress))

-- | Update a baker's keys. The logic is as follows:
--
--   * The transaction fails ('InvalidProof') if any of the key ownership proofs is invalid.
--   * The transaction fails ('DuplicateAggregationKey') if the aggregation key is used by another baker.
--   * The transaction succeeds ('BASuccess') if it passes all the above checks; the baker is
--     then recorded on the account, its stake becoming locked, and registered as a baker.
--     It will be able to start in the epoch after next.
--
--  It is assumed that the sender account has been verified to exist and
--  have sufficient balance to cover the deposit. If it does not exist, then
--  the transaction could fail (after checking the proofs) with 'InvalidAccountReference'.
--  If the balance check has not been made, the behaviour is undefined. (Most likely,
--  this will lead to an underflow and an invariant violation.)
handleUpdateBakerKeys ::
    (AccountVersionFor (MPV m) ~ 'AccountV0, ChainParametersVersionFor (MPV m) ~ 'ChainParametersV0, BlockStateOperations m) =>
    WithDepositContext m ->
    BakerElectionVerifyKey ->
    BakerSignVerifyKey ->
    BakerAggregationVerifyKey ->
    Proofs.Dlog25519Proof ->
    Proofs.Dlog25519Proof ->
    BakerAggregationProof ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleUpdateBakerKeys wtc bkuElectionKey bkuSignKey bkuAggregationKey bkuProofSig bkuProofElection bkuProofAggregation =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress
    c = tickEnergy Cost.updateBakerKeysCost
    k _ls _ = do
        let challenge = updateBakerKeyChallenge senderAddress bkuElectionKey bkuSignKey bkuAggregationKey
            electionP = checkElectionKeyProof challenge bkuElectionKey bkuProofElection
            signP = checkSignatureVerifyKeyProof challenge bkuSignKey bkuProofSig
            aggregationP = Bls.checkProofOfKnowledgeSK challenge bkuProofAggregation bkuAggregationKey

        if electionP && signP && aggregationP
            then do
                -- The proof validates that the baker owns all the private keys,
                -- thus we can try to create the baker.
                res <- updateBakerKeys (fst senderAccount) BI.BakerKeyUpdate{..}
                case res of
                    BI.BKUSuccess bid -> do
                        let bupdEvt =
                                BakerKeysUpdated
                                    { ebkuBakerId = bid,
                                      ebkuAccount = senderAddress,
                                      ebkuSignKey = bkuSignKey,
                                      ebkuElectionKey = bkuElectionKey,
                                      ebkuAggregationKey = bkuAggregationKey
                                    }
                        return (TxSuccess [bupdEvt])
                    BI.BKUInvalidBaker ->
                        -- Since we resolved the account already, this happens only if the account is not a baker.
                        return (TxReject (NotABaker senderAddress))
                    BI.BKUDuplicateAggregationKey -> return (TxReject (DuplicateAggregationKey bkuAggregationKey))
            else return (TxReject InvalidProof)

-- | Credential deployments (transactions without a sender)
--  The logic is as follows:
--  * The transaction fails ('ExpiredTransaction') if the transaction was expired.
--  * The transaction fails ('Nothing') if the block ran out of energy.
--    Note this function returns `Nothing` iff. the block ran out of energy.
--  * The transaction fails ('DuplicateAccountRegistrationID') if the regid already exists on chain.
--  * The transaction fails ('AccountCredentialInvalid') if the credential deployment was expired.
--  * The transaction fails ('AccountCredentialInvalid') if the account already exists on chain.
--  * The transaction fails ('AccountCredentialInvalid') if the credential deployment was malformed (the commitments could not be extracted).
--    Note this can only happen for 'normal' account creations.
--  * The transactions fails ('NonExistentIdentityProvider') if an invalid identity provider id was contained in the credential deployment.
--  * The transaction fails ('UnsupportedAnonymityRevokers') if invalid anonymity revokers were contained in the credential deployment.
--  * The transaction fails ('AccountCredentialInvalid') if the signatures could not be verified.
--
--  If the `CredentialDeployment` was valid then return `Just TxSuccess`
--
--  Note that the function only fails with `TxInvalid` and thus failed transactions are not committed to chain.
handleDeployCredential ::
    forall m.
    (BlockStateOperations m) =>
    -- | Credentials to deploy with the current verification status.
    TVer.CredentialDeploymentWithStatus ->
    TransactionHash ->
    SchedulerT m (Maybe (TxResult (TransactionOutcomesVersionFor (MPV m))))
handleDeployCredential (WithMetadata{wmdData = cred@AccountCreation{messageExpiry = messageExpiry, credential = cdi}}, mVerRes) cdiHash = do
    res <- runExceptT $ do
        cm <- lift getChainMetadata
        let ts = slotTime cm
        -- check that the transaction is not expired
        when (transactionExpired messageExpiry ts) $ throwError (Just ExpiredTransaction)
        remainingEnergy <- lift getRemainingEnergy
        when (remainingEnergy < theCost) $ throwError Nothing
        case mVerRes of
            Just (TVer.Ok TVer.CredentialDeploymentSuccess) -> do
                -- check that the credential deployment has not expired since we last verified it.
                unless (isTimestampBefore ts (ID.validTo cdi)) $ throwError (Just AccountCredentialInvalid)
                -- We always need to make sure that the account was not created in between
                -- the transaction was received and the actual execution.
                -- Check that the registration id does not exist
                regIdEx <- lift (TVer.registrationIdExists regId)
                when regIdEx $ throwError $ Just (DuplicateAccountRegistrationID regId)
                -- Create the account
                newAccount
            -- An invalid verification result or `Nothing` was supplied to this function.
            -- In either case we verify the transaction now.
            -- Note: we do not have special handling for 'TVer.TrustedSuccess'.
            -- Since the case is uncommon, it is reasonable to redo the verification.
            _ -> do
                newVerRes <- lift (TVer.verifyCredentialDeployment ts cred)
                case checkTransactionVerificationResult newVerRes of
                    Left failure -> throwError . Just $ failure
                    Right _ -> newAccount
    case res of
        Left err -> return (TxInvalid <$> err)
        Right ts -> return (Just ts)
  where
    regId = ID.credId cdi
    aaddr = ID.addressFromRegId regId
    newAccount = do
        -- Check that the address would not clash with an existing one.
        accExistsAlready <- lift (addressWouldClash aaddr)
        when accExistsAlready $ throwError $ Just AccountCredentialInvalid
        cryptoParams <- lift TVer.getCryptographicParameters
        cdv <- case cdi of
            ID.InitialACWP icdi -> return (ID.InitialAC (ID.icdiValues icdi))
            ID.NormalACWP _ -> case ID.values cdi of
                Just cdv -> return cdv
                Nothing -> throwError $ Just AccountCredentialInvalid
        _ <- lift (createAccount cryptoParams aaddr cdv)
        tsIndex <- lift bumpTransactionIndex
        let tsResult = TxSuccess [AccountCreated aaddr, CredentialDeployed{ecdRegId = regId, ecdAccount = aaddr}]
        return $
            TxValid $
                TransactionSummary
                    { tsSender = Nothing,
                      tsSponsorDetails = conditionally cHasSponsorDetails Nothing,
                      tsHash = cdiHash,
                      tsCost = 0,
                      tsEnergyCost = theCost,
                      tsType = TSTCredentialDeploymentTransaction (ID.credentialType cdi),
                      ..
                    }
    theCost = Cost.deployCredential (ID.credentialType cdi) (ID.credNumKeys . ID.credPubKeys $ cdi)
    cHasSponsorDetails = (sHasSponsorDetails (sTransactionOutcomesVersionFor (protocolVersion @(MPV m))))

-- | Updates the credential keys in the credential with the given Credential ID.
--  It rejects if there is no credential with the given Credential ID.
handleUpdateCredentialKeys ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    -- | Registration ID of the credential we are updating.
    ID.CredentialRegistrationID ->
    -- | New public keys of the credential..
    ID.CredentialPublicKeys ->
    -- | Signatures on the transaction. This is needed to check that a specific credential signed.
    TransactionSignature ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleUpdateCredentialKeys wtc cid keys sigs =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount

    c = do
        existingCredentials <- getAccountCredentials (snd senderAccount)
        tickEnergy $ Cost.updateCredentialKeysCost (OrdMap.size existingCredentials) $ length $ ID.credKeys keys
        let rcid = ID.toRawCredRegId cid
        let credIndex = fst <$> find (\(_, v) -> ID.credId v == rcid) (OrdMap.toList existingCredentials)
        -- check that the new threshold is no more than the number of credentials
        let thresholdCheck = toInteger (OrdMap.size (ID.credKeys keys)) >= toInteger (ID.credThreshold keys)

        unless thresholdCheck $ rejectTransaction InvalidCredentialKeySignThreshold

        case credIndex of
            Nothing -> rejectTransaction NonExistentCredentialID
            Just index -> do
                -- We check that the credential whose keys we are updating has indeed signed this transaction.
                let ownerCheck = OrdMap.member index $ tsSignatures sigs
                unless ownerCheck $ rejectTransaction CredentialHolderDidNotSign
                return index
    k _ls index = do
        updateCredentialKeys (fst senderAccount) index keys
        return (TxSuccess [CredentialKeysUpdated cid])

-- | Handler for a token update transaction.
handleTokenUpdate ::
    forall m.
    ( PVSupportsPLT (MPV m),
      BlockStateOperations m
    ) =>
    WithDepositContext m ->
    -- | Token symbol identifying the token to receive the operations.
    TokenId ->
    -- | Operations for the token.
    RawCbor ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleTokenUpdate depositContext tokenId tokenOperations = case sPltStateVersionFor (protocolVersion @(MPV m)) of
    SPLTStateV0 -> handleTokenUpdateHaskellManaged depositContext tokenId tokenOperations
    SPLTStateV1 ->
        RustScheduler.executeTransaction depositContext (TokenUpdate (ScopedTokenUpdate tokenId (EncodedTokenOperations tokenOperations)))

-- | Handler for a token update transaction, for protocol version where PLT state is managed in Haskell.
handleTokenUpdateHaskellManaged ::
    forall m.
    ( PVSupportsHaskellManagedPLT (MPV m),
      BlockStateOperations m
    ) =>
    WithDepositContext m ->
    -- | Token symbol identifying the token to receive the operations.
    TokenId ->
    -- | Operations for the token.
    RawCbor ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleTokenUpdateHaskellManaged depositContext tokenId tokenOperations =
    withDeposit depositContext computeTransaction commitTransaction
  where
    senderAccount = depositContext ^. wtcSenderAccount
    -- Execute the transaction in a modified environment
    computeTransaction = do
        -- Charge the base cost for this transaction type
        tickEnergy Cost.tokenUpdateBaseCost
        -- Fetch the token from state
        tokenIndex <-
            lift (getTokenIndex tokenId) >>= \case
                Just tokenIndex -> return tokenIndex
                Nothing -> rejectTransaction $ NonExistentTokenId tokenId
        configuration <- lift $ getTokenConfiguration tokenIndex
        let cannonicalTokenId = _pltTokenId configuration
        let moduleRef = Token._pltModule configuration
        -- TODO Tick energy for loading the module into memory based on the module size. (Issue https://linear.app/concordium/issue/COR-1337)
        -- Invoke the token module with operations.
        (energy, _energyLimitReason) <- getEnergy
        (res, energyUsed) <- lift $ invokeTokenOperations energy moduleRef tokenIndex senderAccount tokenOperations
        tickEnergy energyUsed
        return (res, cannonicalTokenId)
    -- Process the successful transaction computation.
    commitTransaction _computeState (computeResult, cannonicalTokenId) =
        return $! case computeResult of
            Left PLTEOutOfEnergy -> TxReject OutOfEnergy
            Left (PLTEFail encodedRejectReason) ->
                TxReject . TokenUpdateTransactionFailed $
                    makeTokenModuleRejectReason cannonicalTokenId encodedRejectReason
            Right events -> TxSuccess events
    -- Call the module of the token with the operations and return the events emitted from the token module.
    invokeTokenOperations ::
        Energy ->
        TokenModuleRef ->
        Token.TokenIndex ->
        IndexedAccount m ->
        RawCbor ->
        SchedulerT m (Either (PLTExecutionError PLTTypes.EncodedTokenRejectReason) [Event], Energy)
    invokeTokenOperations energy _ tokenIndex sender parameter = do
        withBlockStateRollback $ do
            let tc =
                    TokenModule.TransactionContext
                        { tcSender = (fst sender, depositContext ^. wtcSenderAddress),
                          tcSenderAddress = depositContext ^. wtcSenderAddress
                        }
            (res, events, energyUsed) <- runPLTWithEnergy tokenIndex energy $ TokenModule.executeTokenUpdateTransaction tc parameter
            return ((events <$ res, energyUsed), isLeft res)

-- * Chain updates

-- | Handle a chain update message
handleChainUpdate ::
    forall m.
    (BlockStateOperations m) =>
    TVer.ChainUpdateWithStatus ->
    SchedulerT m (TxResult (TransactionOutcomesVersionFor (MPV m)))
handleChainUpdate (WithMetadata{wmdData = ui@UpdateInstruction{..}, ..}, maybeVerificationResult) = do
    cm <- getChainMetadata
    -- check that payload si
    if not (validatePayloadSize (protocolVersion @(MPV m)) (updatePayloadSize uiHeader))
        then return (TxInvalid InvalidPayloadSize)
        else -- check that the transaction is not expired
            if transactionExpired (updateTimeout uiHeader) (slotTime cm)
                then return (TxInvalid ExpiredTransaction)
                else do
                    -- Check that the sequence number is correct
                    expectedSequenceNumber <- getNextUpdateSequenceNumber (updateType uiPayload)
                    if updateSeqNumber uiHeader /= expectedSequenceNumber
                        then return (TxInvalid (NonSequentialNonce expectedSequenceNumber))
                        else do
                            -- Convert the payload to an update
                            case uiPayload of
                                ProtocolUpdatePayload u -> checkSigAndEnqueue $ UVProtocol u
                                ElectionDifficultyUpdatePayload u -> case sIsSupported SPTElectionDifficulty scpv of
                                    STrue -> checkSigAndEnqueue $ UVElectionDifficulty u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                EuroPerEnergyUpdatePayload u -> checkSigAndEnqueue $ UVEuroPerEnergy u
                                MicroGTUPerEuroUpdatePayload u -> checkSigAndEnqueue $ UVMicroGTUPerEuro u
                                FoundationAccountUpdatePayload u ->
                                    getAccountIndex u >>= \case
                                        Just ai -> checkSigAndEnqueue $ UVFoundationAccount ai
                                        Nothing -> return (TxInvalid (UnknownAccount u))
                                MintDistributionUpdatePayload u -> case sMintDistributionVersionFor scpv of
                                    SMintDistributionVersion0 -> checkSigAndEnqueue $ UVMintDistribution u
                                    SMintDistributionVersion1 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                TransactionFeeDistributionUpdatePayload u -> checkSigAndEnqueue $ UVTransactionFeeDistribution u
                                GASRewardsUpdatePayload u -> case sGasRewardsVersionFor scpv of
                                    SGASRewardsVersion0 -> checkSigAndEnqueue $ UVGASRewards u
                                    SGASRewardsVersion1 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                BakerStakeThresholdUpdatePayload u -> case sPoolParametersVersionFor scpv of
                                    SPoolParametersVersion0 -> checkSigAndEnqueue $ UVPoolParameters u
                                    SPoolParametersVersion1 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                AddAnonymityRevokerUpdatePayload u -> checkSigAndEnqueue $ UVAddAnonymityRevoker u
                                AddIdentityProviderUpdatePayload u -> checkSigAndEnqueue $ UVAddIdentityProvider u
                                CooldownParametersCPV1UpdatePayload u -> case sIsSupported SPTCooldownParametersAccessStructure scpv of
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                    STrue -> case sCooldownParametersVersionFor scpv of
                                        SCooldownParametersVersion0 -> case scpv of {}
                                        SCooldownParametersVersion1 -> checkSigAndEnqueue $ UVCooldownParameters u
                                PoolParametersCPV1UpdatePayload u -> case sPoolParametersVersionFor scpv of
                                    SPoolParametersVersion0 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                    SPoolParametersVersion1 -> checkSigAndEnqueue $ UVPoolParameters u
                                TimeParametersCPV1UpdatePayload u -> case sIsSupported SPTTimeParameters scpv of
                                    STrue -> checkSigAndEnqueue $ UVTimeParameters u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                MintDistributionCPV1UpdatePayload u -> case sMintDistributionVersionFor scpv of
                                    SMintDistributionVersion0 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                    SMintDistributionVersion1 -> checkSigAndEnqueue $ UVMintDistribution u
                                RootUpdatePayload (RootKeysRootUpdate u) -> checkSigAndEnqueue $ UVRootKeys u
                                RootUpdatePayload (Level1KeysRootUpdate u) -> checkSigAndEnqueue $ UVLevel1Keys u
                                RootUpdatePayload (Level2KeysRootUpdate u) -> case sauv of
                                    SAuthorizationsVersion0 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                RootUpdatePayload (Level2KeysRootUpdateV1 u) -> case sauv of
                                    SAuthorizationsVersion1 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                RootUpdatePayload (Level2KeysRootUpdateV2 u) -> case sauv of
                                    SAuthorizationsVersion2 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                RootUpdatePayload (Level2KeysRootUpdateV3 u) -> case sauv of
                                    SAuthorizationsVersion3 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                Level1UpdatePayload (Level1KeysLevel1Update u) -> checkSigAndEnqueue $ UVLevel1Keys u
                                Level1UpdatePayload (Level2KeysLevel1Update u) -> case sauv of
                                    SAuthorizationsVersion0 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                Level1UpdatePayload (Level2KeysLevel1UpdateV1 u) -> case sauv of
                                    SAuthorizationsVersion1 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                Level1UpdatePayload (Level2KeysLevel1UpdateV2 u) -> case sauv of
                                    SAuthorizationsVersion2 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                Level1UpdatePayload (Level2KeysLevel1UpdateV3 u) -> case sauv of
                                    SAuthorizationsVersion3 -> checkSigAndEnqueue $ UVLevel2Keys u
                                    _ -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                TimeoutParametersUpdatePayload u -> case sIsSupported SPTTimeoutParameters scpv of
                                    STrue -> checkSigAndEnqueue $ UVTimeoutParameters u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                MinBlockTimeUpdatePayload u -> case sIsSupported SPTMinBlockTime scpv of
                                    STrue -> checkSigAndEnqueue $ UVMinBlockTime u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                BlockEnergyLimitUpdatePayload u -> case sIsSupported SPTBlockEnergyLimit scpv of
                                    STrue -> checkSigAndEnqueue $ UVBlockEnergyLimit u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                GASRewardsCPV2UpdatePayload u -> case sGasRewardsVersionFor scpv of
                                    SGASRewardsVersion0 -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                    SGASRewardsVersion1 -> checkSigAndEnqueue $ UVGASRewards u
                                FinalizationCommitteeParametersUpdatePayload u -> case sIsSupported SPTFinalizationCommitteeParameters scpv of
                                    STrue -> checkSigAndEnqueue $ UVFinalizationCommitteeParameters u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                ValidatorScoreParametersUpdatePayload u -> case sIsSupported SPTValidatorScoreParameters scpv of
                                    STrue -> checkSigAndEnqueue $ UVValidatorScoreParameters u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                CreatePLTUpdatePayload payload -> case sSupportsPLT (sAccountVersionFor (protocolVersion @(MPV m))) of
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
                                    STrue ->
                                        checkSigThen $
                                            handleCreatePLT uiHeader payload >>= \case
                                                Left invalidReason -> return $ TxInvalid invalidReason
                                                Right valid -> buildValidTxSummary' valid
                                MaxLockDurationUpdatePayload u -> case sSupportsTokenParameters sauv of
                                    STrue -> checkSigAndEnqueue $ UVMaxLockDuration u
                                    SFalse -> return $ TxInvalid NotSupportedAtCurrentProtocolVersion
  where
    scpv :: SChainParametersVersion (ChainParametersVersionFor (MPV m))
    scpv = chainParametersVersion
    sauv :: SAuthorizationsVersion (AuthorizationsVersionFor (MPV m))
    sauv = sAuthorizationsVersionFor $ protocolVersion @(MPV m)
    checkSigThen :: SchedulerT m (TxResult tov) -> SchedulerT m (TxResult tov)
    checkSigThen cont = do
        case maybeVerificationResult of
            Just (TVer.Ok (TVer.ChainUpdateSuccess keysHash _)) -> do
                currentKeys <- getUpdateKeyCollection
                -- If the keys have not changed then the signature remains valid.
                if matchesUpdateKeysCollection currentKeys keysHash
                    then cont
                    else do
                        -- keys might have changed and as such we try to verify the signature again.
                        if not (checkAuthorizedUpdate currentKeys ui)
                            then return $ TxInvalid IncorrectSignature
                            else cont
            -- An invalid verification result or `Nothing` was supplied to this function.
            -- In either case we verify the transaction now.
            -- Note: we do not have special handling for 'TVer.TrustedSuccess'.
            -- Since the case is uncommon, it is reasonable to redo the verification.
            _ -> do
                newVerRes <- TVer.verifyChainUpdate ui
                case checkTransactionVerificationResult newVerRes of
                    Left failure -> return $ TxInvalid failure
                    Right _ -> cont
    checkSigAndEnqueue :: UpdateValue (ChainParametersVersionFor (MPV m)) (AuthorizationsVersionFor (MPV m)) -> SchedulerT m (TxResult (TransactionOutcomesVersionFor (MPV m)))
    checkSigAndEnqueue = checkSigThen . enqueue
    enqueue change = do
        enqueueUpdate (updateEffectiveTime uiHeader) change
        buildValidTxSummary
    -- Construct the transaction summary and signal the transaction is valid.
    buildValidTxSummary =
        buildValidTxSummary' $
            TxSuccess [UpdateEnqueued (updateEffectiveTime uiHeader) uiPayload]
    buildValidTxSummary' tsResult = do
        tsIndex <- bumpTransactionIndex
        return $
            TxValid
                TransactionSummary
                    { tsSender = Nothing,
                      tsSponsorDetails = conditionally cHasSponsorDetails Nothing,
                      tsHash = wmdHash,
                      tsCost = 0,
                      tsEnergyCost = 0,
                      tsType = TSTUpdateTransaction $ updateType uiPayload,
                      ..
                    }
    cHasSponsorDetails = (sHasSponsorDetails (sTransactionOutcomesVersionFor (protocolVersion @(MPV m))))

-- | Handler for processing chain update creating a new protocol level token.
-- It is assumed that the signatures have already been checked.
--
-- Unlike the other chain updates there is no support for queuing the update and the effective time
-- is required to be zero.
handleCreatePLT ::
    forall m.
    (BlockStateOperations m, PVSupportsPLT (MPV m)) =>
    UpdateHeader -> CreatePLT -> SchedulerT m (Either FailureKind ValidResult)
handleCreatePLT updateHeader payload = case sPltStateVersionFor (protocolVersion @(MPV m)) of
    SPLTStateV0 ->
        handleCreatePLTHaskellManaged updateHeader payload
    SPLTStateV1 -> RustScheduler.executeChainUpdate updateHeader payload

-- | Handler for processing chain update creating a new protocol level token, for protocol version where PLT state is managed in Haskell.
-- It is assumed that the signatures have already been checked.
--
-- Unlike the other chain updates there is no support for queuing the update and the effective time
-- is required to be zero.
handleCreatePLTHaskellManaged ::
    (BlockStateOperations m, PVSupportsHaskellManagedPLT (MPV m)) =>
    UpdateHeader -> CreatePLT -> SchedulerT m (Either FailureKind ValidResult)
handleCreatePLTHaskellManaged updateHeader payload = runExceptT $ do
    unless (updateEffectiveTime updateHeader == 0) $ throwError InvalidUpdateTime
    let tokenId = payload ^. cpltTokenId
    maybeExistingToken <- lift $ getTokenIndex tokenId
    when (isJust maybeExistingToken) $ throwError $ DuplicateTokenId tokenId
    let tokenModuleRef = payload ^. cpltTokenModule
    unless (tokenModuleRef == TokenModule.tokenModuleV0Ref) $ throwError $ InvalidTokenModuleRef tokenModuleRef
    createResult <- lift . withBlockStateRollback $ do
        let config =
                PLTConfiguration
                    { _pltTokenId = tokenId,
                      _pltModule = tokenModuleRef,
                      _pltDecimals = payload ^. cpltDecimals
                    }
        tokenIx <- createToken config
        (res, events) <- runPLT tokenIx $ TokenModule.initializeToken (payload ^. cpltInitializationParameters)
        return ((TokenCreated payload : events) <$ res, isLeft res)
    case createResult of
        Left (e :: TokenModule.InitializeTokenError) -> throwError $ TokenInitializeFailure (show e)
        Right events -> do
            lift incrementPLTUpdateSequenceNumber
            return $ TxSuccess events

handleUpdateCredentials ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    OrdMap.Map ID.CredentialIndex ID.CredentialDeploymentInformation ->
    [ID.CredentialRegistrationID] ->
    ID.AccountThreshold ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleUpdateCredentials wtc cdis removeRegIds threshold =
    withDeposit wtc c k
  where
    senderAccount = wtc ^. wtcSenderAccount
    senderAddress = wtc ^. wtcSenderAddress

    c = do
        tickEnergy Cost.updateCredentialsBaseCost
        creds <- getAccountCredentials (snd senderAccount)
        tickEnergy $ Cost.updateCredentialsVariableCost (OrdMap.size creds) (map (ID.credNumKeys . ID.credPubKeys) . OrdMap.elems $ cdis)
        cm <- lift getChainMetadata
        -- ensure none of the credentials have expired yet
        forM_ cdis $ \cdi -> do
            let expiry = ID.validTo cdi
            unless (isTimestampBefore (slotTime cm) expiry) $ rejectTransaction InvalidCredentials
        -- and ensure that this account is allowed to have multiple credentials
        allowed <- checkAccountIsAllowed (snd senderAccount) AllowedMultipleCredentials
        unless allowed $ rejectTransaction NotAllowedMultipleCredentials
        return creds

    k _ls existingCredentials = do
        cryptoParams <- TVer.getCryptographicParameters

        -- check that all credentials that are to be removed actually exist.
        -- This produces:
        --  * a list of credential regIds that were supposed to be removed, but don't exist on the account,
        --    in reverse order
        --  * a set of the credential indices to remove
        --  * a list of the credential indices to remove, without duplicates, in reverse order
        let (nonExistingRegIds, indicesToRemove, revListIndicesToRemove) =
                -- Here we do not care whether the list of credentials to remove has unique elements
                -- or not. As long as the lists are limited in length this should not matter, i.e.,
                -- this is not an abusable property.
                -- Because we should never have duplicate regids on the chain, each of them will only
                -- map to the unique key index. Thus the following map is well-defined.
                let existingCredIds = OrdMap.fromList . map (\(ki, v) -> (ID.credId v, ki)) . OrdMap.toList $ existingCredentials
                in  foldl'
                        ( \(nonExisting, existing, remList) rid ->
                            let rrid = ID.toRawCredRegId rid
                            in  case rrid `OrdMap.lookup` existingCredIds of
                                    Nothing -> (rid : nonExisting, existing, remList)
                                    Just ki -> (nonExisting, Set.insert ki existing, if Set.member ki existing then remList else ki : remList)
                        )
                        ([], Set.empty, [])
                        removeRegIds

        -- check that the indices after removal are disjoint from the indices that we are about to add
        let removalCheck =
                null nonExistingRegIds
                    && let existingIndices = OrdMap.keysSet existingCredentials
                           newIndices = OrdMap.keysSet cdis
                       in  Set.intersection existingIndices newIndices `Set.isSubsetOf` indicesToRemove

        -- check that the new threshold is no more than the number of credentials
        --
        let thresholdCheck = toInteger (OrdMap.size existingCredentials) + toInteger (OrdMap.size cdis) >= toInteger (Set.size indicesToRemove) + toInteger threshold

        let firstCredNotRemoved = 0 `notElem` indicesToRemove

        -- make sure that the credentials that are being added have not yet been used on the chain.
        -- This is a list of credential registration ids that already exist. The list is used for error
        -- reporting.
        (existingCredIds, newCredIds) <-
            foldM
                ( \(acc, newRids) cdi -> do
                    let rid = ID.cdvCredId . ID.cdiValues $ cdi
                    exists <- TVer.registrationIdExists rid
                    if exists || Set.member rid newRids
                        then return (rid : acc, rid `Set.insert` newRids)
                        else return (acc, rid `Set.insert` newRids)
                )
                ([], Set.empty)
                cdis

        let getIP cdi = TVer.getIdentityProvider $ ID.ipId $ ID.NormalACWP cdi
            getAR cdi = TVer.getAnonymityRevokers $ OrdMap.keys $ ID.cdvArData $ ID.cdiValues cdi
            -- verify the cryptographic proofs
            checkCDI cdi = do
                ip <- getIP cdi
                ar <- getAR cdi
                case ip of
                    Nothing -> return False
                    Just ipInfo -> case ar of
                        Nothing -> return False
                        Just arInfos
                            | null arInfos -> return False
                            | otherwise -> return $ AH.verifyCredential cryptoParams ipInfo arInfos (S.encode cdi) (Right senderAddress)
        -- check all the credential proofs.
        -- This is only done if all the previous checks have succeeded since this is by far the most computationally expensive part.
        checkProofs <- foldM (\check cdi -> if check then checkCDI cdi else return False) (firstCredNotRemoved && thresholdCheck && removalCheck && null existingCredIds) cdis
        if
            | checkProofs -> do
                -- check if stuff is correct
                let creds = traverse (ID.values . ID.NormalACWP) cdis
                case creds of
                    Nothing -> return (TxReject InvalidCredentials)
                    Just newCredentials -> do
                        updateAccountCredentials (fst senderAccount) (reverse revListIndicesToRemove) newCredentials threshold
                        return $
                            TxSuccess
                                [ CredentialsUpdated
                                    { cuAccount = senderAddress,
                                      cuNewCredIds = Set.toList newCredIds,
                                      cuRemovedCredIds = removeRegIds,
                                      cuNewThreshold = threshold
                                    }
                                ]
            -- try to provide a more fine-grained error by analyzing what went wrong
            -- at some point we should refine the scheduler monad to support cleaner error
            -- handling by adding MonadError capability to it. Until that is done this
            -- is a pretty clean alternative to avoid deep nesting.
            | not firstCredNotRemoved -> return (TxReject RemoveFirstCredential)
            | not thresholdCheck -> return (TxReject InvalidAccountThreshold)
            | not (null nonExistingRegIds) -> return (TxReject (NonExistentCredIDs nonExistingRegIds))
            | not removalCheck -> return (TxReject KeyIndexAlreadyInUse)
            | not (null existingCredIds) -> return (TxReject (DuplicateCredIDs existingCredIds))
            | otherwise -> return (TxReject InvalidCredentials)

-- | Charges energy based on payload size and emits a 'DataRegistered' event.
handleRegisterData ::
    (BlockStateOperations m) =>
    WithDepositContext m ->
    -- | The data to register.
    RegisteredData ->
    SchedulerT m (Maybe (TransactionSummary (TransactionOutcomesVersionFor (MPV m))))
handleRegisterData wtc regData =
    withDeposit wtc c defaultSuccess
  where
    c = do
        tickEnergy Cost.registerDataCost
        return [DataRegistered regData]

-- * Exposed methods.

-- | Make a valid block out of a list of transactions, respecting the given
--  maximum block size and block energy limit.
--
--  The preconditions of this function (which are not checked) are:
--
--  * The transactions appear grouped by their associated account address,
--    and the transactions in each group are ordered by increasing transaction nonce.
--  * Each transaction's nonce is equal or higher than the next nonce of the specified sender
--    account (if the account it exists).
--
--  The 'GroupedTransactions' ('perAccountTransactions' and 'credentialDeployments') are processed in
--  order of their arrival time, assuming that both lists are ordered by arrival time from earliest to
--  latest. For each group in 'perAccountTransactions', only the time of the first transaction in the
--  group is considered and the entire group is processed
--  in one sequence.
--
--  = Processing of transactions
--
--  Processing starts with an initial remaining block energy being the maximum block energy
--  (birk parameter) and the remaining block size being as specified by the parameter to this function.
--
--  Each transaction or credential deployment is processed as follows:
--
--  * It is checked whether the deposited energy (or in case of credential deployment the respective
--    energy cost) is not greater than the maximum block energy (in which case the transaction fails
--    with 'ExceedsMaxBlockEnergy').
--  * It is checked whether the deposited energy (or, in case of credential deployment, the respective
--    energy cost) and the transaction size is not greater than the remaining block energy / block size
--    (in which case the transaction is skipped and added to the list of unprocessed
--    transactions/credentials).
--  * If the previous checks passed, the transaction is executed.
--
--      * If execution fails with another 'FailureKind', the transaction / credential deployment is added
--        to the list of failed transactions/credentials.
--      * If execution succeeds ('TxValid'), the transaction / credential deployment is added to the list
--        of added transactions and the actual energy used by the transaction as well as the transaction
--        size is deducted from the remaining block energy / block size.
--
--  Only added transactions have an effect on the block state.
--
--  = Transaction groups
--  Groups allow early failure of transactions with a repeated nonce after a successful transaction
--  as well as a special failure kind ('SuccessorOfInvalidTransaction') for transactions which cannot
--  be accepted because a predecessor transaction (with a lower nonce) failed and no other transaction
--  with the same nonce was added.
--
--  The processing of transactions within a group has the following additional properties:
--
--  * After an added transactions, all following transactions with the same nonce directly fail with
--    'NonSequentialNonce' (whereas when processed individually, it might fail for another reason).
--    The next transaction with a higher nonce is processed normally.
--  * If a transaction fails and the next transaction has the same nonce, it is processed normally.
--  * If a transaction fails and the next transaction has a higher nonce all remaining transactions in
--    the group will fail with 'SuccessorOfInvalidTransaction' instead of 'NonSequentialNonce' (or the
--    failure it would fail with if processed individually). Note that because transactions are ordered
--    by nonce, all those remaining transactions are invalid at least because of a non-sequential nonce.
--
--  Note that this behaviour relies on the precondition of transactions within a group coming from the
--  same account and being ordered by increasing nonce.
--
--  = Result
--  The order of transactions in 'ftAdded' (this includes credential deployments) corresponds to the
--  order the transactions should appear on the block (i.e., the order they were executed on the current
--  block state).
--  There is no guarantee for any order in `ftFailed`, `ftFailedCredentials`, `ftUnprocessed`
--  and `ftUnprocessedCredentials`.
filterTransactions ::
    forall m.
    (BlockStateOperations m, MonadLogger m, TimeMonad m, MonadProtocolVersion m) =>
    -- | Maximum block size in bytes.
    Integer ->
    -- | Timeout for block construction.
    --  This is the absolute time after which we should stop trying to add new transctions to the block.
    UTCTime ->
    -- | Transactions to make a block out of.
    [TransactionGroup] ->
    SchedulerT m (FilteredTransactions (TransactionOutcomesVersionFor (MPV m)))
filterTransactions maxSize timeout groups0 = do
    maxEnergy <- getMaxBlockEnergy
    credLimit <- getAccountCreationLimit
    ftTrans <- runNext maxEnergy 0 credLimit False emptyFilteredTransactions groups0
    -- For each type of invalid message we only log the first 10 items so as to
    -- not to spend too much time in the logging phase. This makes it useful for debugging,
    -- but not a potential problem when a lot of invalid transactions are being sent.
    let (toReportTrans, restTrans) = splitAt 10 (ftFailed ftTrans)
    forM_ toReportTrans $ uncurry logInvalidTransaction
    unless (null restTrans) $ logEvent Scheduler LLWarning "Too many invalid transactions. Suppressing reporting the remaining ones."
    let (toReportCredentials, restCredentials) = splitAt 10 (ftFailedCredentials ftTrans)
    forM_ toReportCredentials $ uncurry logInvalidCredential
    unless (null restCredentials) $ logEvent Scheduler LLWarning "Too many invalid credentials. Suppressing reporting the remaining ones."
    let (toReportUpdates, restUpdates) = splitAt 10 (ftFailedUpdates ftTrans)
    forM_ toReportUpdates $ uncurry logInvalidChainUpdate
    unless (null restUpdates) $ logEvent Scheduler LLWarning "Too many invalid updates. Suppressing reporting the remaining ones."
    return ftTrans
  where
    -- Run next credential deployment or transaction group, depending on arrival time.
    runNext ::
        Energy -> -- \^Maximum block energy
        Integer -> -- \^Current size of transactions in the block.
        CredentialsPerBlockLimit -> -- \^Number of credentials until limit.
        Bool -> -- \^Whether or not the block timeout is reached
        FilteredTransactions (TransactionOutcomesVersionFor (MPV m)) -> -- \^Currently accumulated result
        [TransactionGroup] -> -- \^Grouped transactions to process
        SchedulerT m (FilteredTransactions (TransactionOutcomesVersionFor (MPV m)))
    -- All block items are processed. We accumulate the added items
    -- in reverse order, so reverse the list before returning.
    runNext _ _ _ _ fts [] = return fts{ftAdded = reverse (ftAdded fts)}
    runNext maxEnergy size credLimit True fts (g : groups) = case g of -- Time is up. Mark subsequent groups as unprocessed.
        TGAccountTransactions group ->
            let newFts = fts{ftUnprocessed = group ++ ftUnprocessed fts}
            in  runNext maxEnergy size credLimit True newFts groups
        TGCredentialDeployment c ->
            let newFts = fts{ftUnprocessedCredentials = c : ftUnprocessedCredentials fts}
            in  runNext maxEnergy size credLimit True newFts groups
        TGUpdateInstructions group ->
            let newFts = fts{ftUnprocessedUpdates = group ++ ftUnprocessedUpdates fts}
            in  runNext maxEnergy size credLimit True newFts groups
    runNext maxEnergy size credLimit False fts (g : groups) = case g of -- Time isn't up yet. Process groups until time is up.
        TGAccountTransactions group -> runTransactionGroup size fts group
        TGCredentialDeployment c -> runCredential c
        TGUpdateInstructions group -> runUpdateInstructions size fts group
      where
        -- Run a group of update instructions of one type
        runUpdateInstructions currentSize currentFts [] = runNext maxEnergy currentSize credLimit False currentFts groups
        runUpdateInstructions currentSize currentFts (ui : uis) = do
            -- Update instructions use no energy, so we only consider size
            let csize = currentSize + fromIntegral (wmdSize (fst ui))
            now <- currentTime
            if now >= timeout
                then do
                    -- Time is up. Mark this and all subsequent groups as unprocessed.
                    logEvent Scheduler LLWarning "Timeout reached for block construction."
                    let newFts = currentFts{ftUnprocessedUpdates = ui : uis ++ ftUnprocessedUpdates currentFts}
                    runNext maxEnergy currentSize credLimit True newFts groups
                else
                    if csize <= maxSize
                        then -- Chain updates have no account footprint
                            handleChainUpdate ui >>= \case
                                TxInvalid reason -> case uis of
                                    (nui : _)
                                        | ((==) `on` (updateSeqNumber . uiHeader . wmdData)) (fst ui) (fst nui) ->
                                            -- If there is another update with the same sequence number, we want to try that
                                            runUpdateInstructions currentSize currentFts{ftFailedUpdates = (ui, reason) : ftFailedUpdates currentFts} uis
                                    _ -> do
                                        -- Otherwise, any subsequent updates are also treated as failures
                                        let newFts =
                                                currentFts
                                                    { ftFailedUpdates =
                                                        (ui, reason)
                                                            : ((,SuccessorOfInvalidTransaction) <$> uis)
                                                            ++ ftFailedUpdates currentFts
                                                    }
                                        runNext maxEnergy currentSize credLimit False newFts groups
                                TxValid summary -> do
                                    let (invalid, rest) = span (((==) `on` (updateSeqNumber . uiHeader . wmdData . fst)) ui) uis
                                        curSN = updateSeqNumber $ uiHeader $ wmdData (fst ui)
                                        newFts =
                                            currentFts
                                                { ftFailedUpdates = ((,NonSequentialNonce (curSN + 1)) <$> invalid) ++ ftFailedUpdates currentFts,
                                                  ftAdded = (ui & _1 %~ toBlockItem, summary) : ftAdded currentFts
                                                }
                                    runUpdateInstructions csize newFts rest
                        -- The cumulative block size with this update is too high.
                        else case uis of
                            (nui : _)
                                | ((==) `on` (updateSeqNumber . uiHeader . wmdData . fst)) ui nui ->
                                    -- There is another update with the same sequence number, so try that
                                    let newFts = currentFts{ftUnprocessedUpdates = ui : ftUnprocessedUpdates currentFts}
                                    in  runUpdateInstructions currentSize newFts uis
                            _ ->
                                -- Otherwise, there's no chance of processing remaining updates
                                let newFts = currentFts{ftUnprocessedUpdates = ui : uis ++ ftUnprocessedUpdates currentFts}
                                in  runNext maxEnergy currentSize credLimit False newFts groups

        -- Run a single credential and continue with 'runNext'.
        runCredential :: TVer.CredentialDeploymentWithStatus -> SchedulerT m (FilteredTransactions (TransactionOutcomesVersionFor (MPV m)))
        runCredential cws@(c@WithMetadata{..}, verRes) = do
            totalEnergyUsed <- getUsedEnergy
            let csize = size + fromIntegral wmdSize
                energyCost = Cost.deployCredential (ID.credentialType c) (ID.credNumKeys . ID.credPubKeys $ c)
                cenergy = totalEnergyUsed + fromIntegral energyCost
            now <- currentTime
            if now >= timeout
                then do
                    -- Time is up. Mark this and all subsequent groups as unprocessed.
                    logEvent Scheduler LLWarning "Timeout reached for block construction."
                    let newFts = fts{ftUnprocessedCredentials = cws : ftUnprocessedCredentials fts}
                    runNext maxEnergy size credLimit True newFts groups
                else -- NB: be aware that credLimit is of an unsigned type, so it is crucial that we never wrap around
                    if credLimit > 0 && csize <= maxSize && cenergy <= maxEnergy
                        then
                            handleDeployCredential cws wmdHash >>= \case
                                Just (TxInvalid reason) -> do
                                    let newFts = fts{ftFailedCredentials = (cws, reason) : ftFailedCredentials fts}
                                    runNext maxEnergy size (credLimit - 1) False newFts groups -- NB: We keep the old size
                                Just (TxValid summary) -> do
                                    markEnergyUsed (tsEnergyCost summary)
                                    let newFts = fts{ftAdded = ((toBlockItem c, verRes), summary) : ftAdded fts}
                                    runNext maxEnergy csize (credLimit - 1) False newFts groups
                                Nothing -> error "Unreachable due to cenergy <= maxEnergy check."
                        else
                            if Cost.deployCredential (ID.credentialType c) (ID.credNumKeys . ID.credPubKeys $ c) > maxEnergy
                                then -- this case should not happen (it would mean we set the parameters of the chain wrong),
                                -- but we keep it just in case.
                                    let newFts = fts{ftFailedCredentials = (cws, ExceedsMaxBlockEnergy) : ftFailedCredentials fts}
                                    in  runNext maxEnergy size credLimit False newFts groups
                                else
                                    let newFts = fts{ftUnprocessedCredentials = cws : ftUnprocessedCredentials fts}
                                    in  runNext maxEnergy size credLimit False newFts groups

        -- Run all transactions in a group and continue with 'runNext'.
        runTransactionGroup ::
            Integer -> -- \^Current size of transactions in the block.
            FilteredTransactions (TransactionOutcomesVersionFor (MPV m)) ->
            [TVer.TransactionWithStatus] -> -- \^Current group to process.
            SchedulerT m (FilteredTransactions (TransactionOutcomesVersionFor (MPV m)))
        runTransactionGroup currentSize currentFts (t : ts) = do
            totalEnergyUsed <- getUsedEnergy
            let csize = currentSize + fromIntegral (transactionSize (fst t))
                tenergy = transactionGasAmount $ fst t
                cenergy = totalEnergyUsed + tenergy
            now <- currentTime
            if now >= timeout
                then do
                    -- Time is up. Mark this and all subsequent groups as unprocessed.
                    logEvent Scheduler LLWarning "Timeout reached for block construction."
                    let newFts = currentFts{ftUnprocessed = t : ts ++ ftUnprocessed currentFts}
                    runNext maxEnergy currentSize credLimit True newFts groups
                else
                    if csize <= maxSize && cenergy <= maxEnergy
                        -- The transaction fits regarding both block energy limit and max transaction size.
                        -- Thus try to add the transaction by executing it.
                        then
                            dispatch t >>= \case
                                -- The transaction was committed, add it to the list of added transactions.
                                Just (TxValid summary) -> do
                                    (newFts, rest) <- validTs t summary currentFts ts
                                    runTransactionGroup csize newFts rest
                                -- The transaction failed, add it to the list of failed transactions and
                                -- determine whether the following transactions have to fail as well.
                                Just (TxInvalid reason) ->
                                    let (newFts, rest) = invalidTs t reason currentFts ts
                                    in  runTransactionGroup currentSize newFts rest
                                Nothing -> error "Unreachable. Dispatch honors maximum transaction energy."
                        -- If the stated energy of a single transaction exceeds the block energy limit the
                        -- transaction is invalid. Add it to the list of failed transactions and
                        -- determine whether following transactions have to fail as well.
                        else
                            if tenergy > maxEnergy
                                then
                                    let (newFts, rest) = invalidTs t ExceedsMaxBlockEnergy currentFts ts
                                    in  runTransactionGroup currentSize newFts rest
                                else -- otherwise still try the remaining transactions in the group to avoid deadlocks from
                                -- one single too-big transaction (with same nonce).
                                    case ts of
                                        (nt : _)
                                            | transactionNonce (fst nt) == transactionNonce (fst t) ->
                                                let newFts = currentFts{ftUnprocessed = t : ftUnprocessed currentFts}
                                                in  runTransactionGroup currentSize newFts ts
                                        _ ->
                                            let newFts = currentFts{ftUnprocessed = t : ts ++ ftUnprocessed currentFts}
                                            in  runNext maxEnergy currentSize credLimit False newFts groups

        -- Group processed, continue with the next group or credential
        runTransactionGroup currentSize currentFts [] =
            runNext maxEnergy currentSize credLimit False currentFts groups

        -- Add a valid transaction to the list of added transactions, mark used energy and
        -- notify about the account effects. Then add all following transactions with the
        -- same nonce to the list of failed transactions, as they are invalid.
        -- NOTE: It is necessary that we process those invalid transactions directly,
        -- because while 'invalidTs' would classify them as 'NonSequentialNonce' as well,
        -- it would reject following valid transactions with a higher but correct nonce.
        -- The next transaction with a higher nonce (head of ts') should thus be processed
        -- with 'runNext'.
        validTs t summary currentFts ts = do
            markEnergyUsed (tsEnergyCost summary)
            let (invalid, rest) = span ((== transactionNonce (fst t)) . transactionNonce . fst) ts
            let nextNonce = transactionNonce (fst t) + 1
            let newFts =
                    currentFts
                        { ftFailed =
                            map (,NonSequentialNonce nextNonce) invalid
                                ++ ftFailed currentFts,
                          ftAdded = ((toBlockItem (fst t), snd t), summary) : ftAdded currentFts
                        }
            return (newFts, rest)

        -- Add a failed transaction (t, failure) to the list of failed transactions and
        -- check whether the remaining transactions from this group (ts) have a nonce
        -- greater than that of the failed transaction, in which case these are also added to the
        -- list of failed transactions with a 'SuccessorOfInvalidTransaction' failure.
        -- Returns the updated 'FilteredTransactions' and the yet to be processed transactions.
        invalidTs t failure currentFts ts =
            let newFailedEntry = (t, failure)
            in  -- NOTE: Following transactions with the same nonce could be valid. Therefore,
                -- if the next transaction has the same nonce as the failed, we continue with 'runNext'.
                -- Note that we rely on the precondition of transactions being ordered by nonce.
                case ts of
                    ((t0, _) : _)
                        | transactionNonce t0 > transactionNonce (fst t) ->
                            let failedSuccessors = map (,SuccessorOfInvalidTransaction) ts
                            in  ( currentFts{ftFailed = newFailedEntry : failedSuccessors ++ ftFailed currentFts},
                                  []
                                )
                    _ -> (currentFts{ftFailed = newFailedEntry : ftFailed currentFts}, ts)

-- | Execute transactions in sequence, collecting the outcomes of each transaction.
--  This is meant to execute the transactions of a given block.
--
--  Returns
--
--  * @Left Nothing@ if maximum block energy limit was exceeded.
--  * @Left (Just fk)@ if a transaction failed, with the failure kind of the first failed transaction.
--  * @Right outcomes@ if all transactions are successful, with the given outcomes.
runTransactions ::
    forall m.
    (BlockStateOperations m, MonadLogger m) =>
    [TVer.BlockItemWithStatus] ->
    SchedulerT m (Either (Maybe FailureKind) [(BlockItem, TransactionSummary (TransactionOutcomesVersionFor (MPV m)))])
runTransactions = go []
  where
    go valid (bi : ts) =
        predispatch bi >>= \case
            Just (TxValid summary) -> do
                markEnergyUsed (tsEnergyCost summary)
                go ((bi, summary) : valid) ts
            Just (TxInvalid reason) -> do
                logInvalidBlockItem (fst bi) reason
                return (Left (Just reason))
            Nothing -> return (Left Nothing)
    go valid [] = return (Right (reverse $ map (\(x, y) -> (fst x, y)) valid))

    predispatch ::
        TVer.BlockItemWithStatus ->
        SchedulerT m (Maybe (TxResult (TransactionOutcomesVersionFor (MPV m))))
    predispatch (WithMetadata{wmdData = NormalTransaction tr, ..}, verRes) = dispatch (WithMetadata{wmdData = tr, ..}, verRes)
    predispatch (WithMetadata{wmdData = CredentialDeployment cred, ..}, verRes) = handleDeployCredential (WithMetadata{wmdData = cred, ..}, verRes) wmdHash
    predispatch (WithMetadata{wmdData = ChainUpdate cu, ..}, verRes) = Just <$> handleChainUpdate (WithMetadata{wmdData = cu, ..}, verRes)
    predispatch (WithMetadata{wmdData = ExtendedTransaction tr, ..}, verRes) = dispatch (WithMetadata{wmdData = tr, ..}, verRes)

-- | Execute transactions in sequence. Like 'runTransactions' but only for side-effects on global state.
--
--  Returns
--
--  * @Left Nothing@ if maximum block energy limit was exceeded.
--  * @Left (Just fk)@ if a transaction failed, with the failure kind of the first failed transaction
--  * @Right ()@ if all transactions are successful.
--
--  This is more efficient than 'runTransactions' since it does not have to build a list
--  of results.
execTransactions ::
    forall m.
    (BlockStateOperations m, MonadLogger m) =>
    [TVer.BlockItemWithStatus] ->
    SchedulerT m (Either (Maybe FailureKind) ())
execTransactions = go
  where
    -- Same implementation as 'runTransactions', just that valid block items
    -- and transaction summaries are not collected.
    go (bi : ts) =
        predispatch bi >>= \case
            Nothing -> return (Left Nothing)
            Just (TxValid summary) -> do
                markEnergyUsed (tsEnergyCost summary)
                go ts
            Just (TxInvalid reason) -> do
                logInvalidBlockItem (fst bi) reason
                return (Left (Just reason))
    go [] = return (Right ())

    predispatch :: TVer.BlockItemWithStatus -> SchedulerT m (Maybe (TxResult (TransactionOutcomesVersionFor (MPV m))))
    predispatch (WithMetadata{wmdData = NormalTransaction tr, ..}, verRes) = dispatch (WithMetadata{wmdData = tr, ..}, verRes)
    predispatch (WithMetadata{wmdData = CredentialDeployment cred, ..}, verRes) = handleDeployCredential (WithMetadata{wmdData = cred, ..}, verRes) wmdHash
    predispatch (WithMetadata{wmdData = ChainUpdate cu, ..}, verRes) = Just <$> handleChainUpdate (WithMetadata{wmdData = cu, ..}, verRes)
    predispatch (WithMetadata{wmdData = ExtendedTransaction tr, ..}, verRes) = dispatch (WithMetadata{wmdData = tr, ..}, verRes)
