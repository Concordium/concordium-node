use crate::block_state_polymorph::token::{TokenPXRef, TokenPXRefMut};
use crate::failure::{ResultWithBlockStateFailure, ResultWithBlockStateFailureExt};
use crate::protocol_level_tokens::reject;
use crate::scheduler::p11::decode_transaction_cbor;
use crate::transaction_execution::{OutOfEnergyError, TransactionExecution};
use crate::{TOKEN_MODULE_REF, protocol_level_tokens::token_module};
use concordium_base::common::cbor;
use concordium_base::protocol_level_tokens::{
    CborHolderAccount, RawCbor, TokenId, TokenModuleInitializationParameters, TokenOperation,
    TokenOperations, TokenOperationsPayload,
};
use concordium_base::transactions;
use concordium_base::updates::CreatePlt;
use plt_block_state::entity::accounts::Account;
use plt_block_state::entity::block_state::TokenNotFoundByIdError;
use plt_block_state::entity::block_state::p11::BlockStateP11;
use plt_block_state::entity::{EntityContext, EntityContextTypes};
use plt_block_state::failure::BlockStateResult;
use plt_block_state::persistent::protocol_level_tokens::p9::TokenConfiguration;
use plt_scheduler_types::types::events::{BlockItemEvent, TokenCreateEvent};
use plt_scheduler_types::types::execution::{ChainUpdateOutcome, FailureKind, TransactionOutcome};
use plt_scheduler_types::types::queries::{
    TokenAccountInfo, TokenAccountState, TokenAuthorizations, TokenInfo, TokenState,
};
use plt_scheduler_types::types::reject_reasons::TransactionRejectReason;
use plt_scheduler_types::types::tokens::TokenAmount;

pub(crate) fn require_coin_info(holder: &CborHolderAccount) -> cbor::CborSerializationResult<()> {
    if holder.coin_info.is_none() {
        return Err(cbor::CborSerializationError::map_value_missing(
            cbor::MapKeyRef::Positive(1),
        ));
    }
    Ok(())
}

fn validate_holder_accounts(operation: &TokenOperation) -> cbor::CborSerializationResult<()> {
    match operation {
        TokenOperation::Transfer(details) => require_coin_info(&details.recipient),
        TokenOperation::AddAllowList(details)
        | TokenOperation::RemoveAllowList(details)
        | TokenOperation::AddDenyList(details)
        | TokenOperation::RemoveDenyList(details) => require_coin_info(&details.target),
        TokenOperation::AssignAdminRoles(details) | TokenOperation::RevokeAdminRoles(details) => {
            require_coin_info(&details.account)
        }
        TokenOperation::Mint(_)
        | TokenOperation::Burn(_)
        | TokenOperation::Pause(_)
        | TokenOperation::Unpause(_)
        | TokenOperation::UpdateMetadata(_) => Ok(()),
    }
}

/// Get the [`TokenId`]s of all protocol-level tokens registered on the chain.
pub fn query_plt_list<C: EntityContextTypes>(
    context: &EntityContext<C>,
    block_state: &BlockStateP11,
) -> BlockStateResult<Vec<TokenId>> {
    block_state.plt_list(context)
}

/// Get the token state associated with the given token id.
pub fn query_token_info<C: EntityContextTypes>(
    context: &EntityContext<C>,
    block_state: &BlockStateP11,
    token_id: &TokenId,
) -> ResultWithBlockStateFailure<TokenInfo, TokenNotFoundByIdError> {
    let token = block_state.token_by_id(context, token_id)??;

    let token_configuration = token.token_p9_base.token_configuration(context)?;
    let circulating_supply = token.token_p9_base.token_circulating_supply();

    let total_supply = TokenAmount {
        amount: circulating_supply,
        decimals: token_configuration.decimals,
    };

    let module_state = token_module::query_token_module_state(context, &token.token_p9_base)?;

    let token_state = TokenState {
        token_module_ref: token_configuration.module_ref,
        decimals: token_configuration.decimals,
        total_supply,
        module_state: RawCbor::from(cbor::cbor_encode(&module_state)),
    };

    let token_info = TokenInfo {
        // The token configuration contains the canonical token id specified in the original casing
        token_id: token_configuration.token_id,
        state: token_state,
    };

    Ok(token_info)
}

/// Get the list of tokens on an account
pub fn query_token_account_infos<C: EntityContextTypes>(
    context: &EntityContext<C>,
    block_state: &BlockStateP11,
    account: Account,
) -> BlockStateResult<Vec<TokenAccountInfo>> {
    account
        .token_account_states(context)
        .map(|(token_index, state)| {
            let token = block_state.token_by_index(context, token_index)?;
            let token_configuration = token.token_p9_base.token_configuration(context)?;

            let module_state = token_module::query_token_module_account_state(
                context,
                TokenPXRef::TokenP11(&token),
                account.account_index(),
                state.balance,
            )?;

            let balance = TokenAmount {
                amount: state.balance,
                decimals: token_configuration.decimals,
            };

            let account_state = TokenAccountState {
                balance,
                module_state: Some(RawCbor::from(cbor::cbor_encode(&module_state))),
            };

            Ok(TokenAccountInfo {
                token_id: token_configuration.token_id,
                account_state,
            })
        })
        .collect()
}

/// Get the authorizations of a token.
pub fn query_token_authorizations<C: EntityContextTypes>(
    context: &EntityContext<C>,
    block_state: &BlockStateP11,
    token_id: &TokenId,
) -> ResultWithBlockStateFailure<TokenAuthorizations, TokenNotFoundByIdError> {
    let token = block_state.token_by_id(context, token_id)??;

    let token_configuration = token.token_p9_base.token_configuration(context)?;

    let details = token_module::query_token_authorizations(context, &token)?;

    Ok(TokenAuthorizations {
        token_id: token_configuration.token_id,
        details: RawCbor::from(cbor::cbor_encode(&details)),
    })
}

/// Execute a create protocol-level token chain update modifying `block_state` accordingly.
/// Returns the events produced if successful, otherwise a failure kind is returned.
///
/// NOTICE: The caller must ensure to rollback state changes in case a failure kind is returned.
///
/// # Arguments
///
/// - `block_state` Block state that can be queried and updated during execution.
/// - `payload` The create PLT chain update.
///
/// # Errors
///
/// - [`ChainUpdateExecutionError`] If executing the update instruction failed.
///   Returning this error will terminate the scheduler.
pub fn execute_create_plt_chain_update<C: EntityContextTypes>(
    context: &mut EntityContext<C>,
    block_state: &mut BlockStateP11,
    payload: CreatePlt,
) -> BlockStateResult<ChainUpdateOutcome> {
    // Check that token id is not already used (notice that token_by_id lookup is case-insensitive
    // as the check should be)
    if let Ok(existing_token) = block_state.token_by_id(context, &payload.token_id)? {
        return Ok(ChainUpdateOutcome::Failed(FailureKind::DuplicateTokenId(
            existing_token
                .token_p9_base
                .token_configuration(context)?
                .token_id,
        )));
    }

    // Check token module ref matches the implemented token module
    if payload.token_module != TOKEN_MODULE_REF {
        return Ok(ChainUpdateOutcome::Failed(
            FailureKind::InvalidTokenModuleRef(payload.token_module),
        ));
    }

    let token_configuration = TokenConfiguration {
        token_id: payload.token_id.clone(),
        module_ref: payload.token_module,
        decimals: payload.decimals,
    };

    // Create token in block state
    let token_index = block_state.create_token(context, token_configuration.clone())?;
    let mut token = block_state.token_by_index(context, token_index)?;

    let mut events = Vec::new();
    events.push(BlockItemEvent::TokenCreated(TokenCreateEvent {
        payload: payload.clone(),
    }));

    let initialization_parameters = match decode_transaction_cbor::<
        TokenModuleInitializationParameters,
    >(payload.initialization_parameters)
    .and_then(|parameters| {
        if let Some(account) = &parameters.governance_account {
            require_coin_info(account)?;
        }
        Ok(parameters)
    }) {
        Ok(parameters) => parameters,
        Err(err) => {
            return Ok(ChainUpdateOutcome::Failed(
                FailureKind::TokenInitializeFailure(format!(
                    "Could not decode token initialization parameters: {}",
                    err
                )),
            ));
        }
    };

    // Initialize token in token module
    let token_initialize_result = token_module::initialize_token(
        context,
        &mut events,
        TokenPXRefMut::TokenP11(&mut token),
        initialization_parameters,
    )
    .nest()?;

    match token_initialize_result {
        Ok(()) => {
            // Increment protocol-level token update sequence number
            block_state.increment_plt_update_instruction_sequence_number(context);

            block_state.update_token(context, token)?;

            // Return events
            Ok(ChainUpdateOutcome::Success(events))
        }
        Err(err) => Ok(ChainUpdateOutcome::Failed(
            FailureKind::TokenInitializeFailure(err.to_string()),
        )),
    }
}

/// Execute a token update transaction payload modifying `block_state` accordingly.
/// Returns the events produced if successful, otherwise a reject reason.
/// Energy must be charged during execution by calling [`TransactionExecution::tick_energy`]. If
/// execution is out of energy, the function `tick_energy` returns an error which means execution must be stopped,
/// and the [`OutOfEnergy`](TransactionRejectReason::OutOfEnergy) reject reason must be returned.
///
/// NOTICE: The caller must ensure to rollback state changes in case of the transaction being rejected.
///
/// # Arguments
///
/// - `transaction_execution` Context of transaction execution that allows accessing sending account
///   and charging energy.
/// - `block_state` Block state that can be queried and updated during execution.
/// - `payload` The token update transaction payload to execute.
///
/// # Errors
///
/// - [`TransactionExecutionError`] If executing the transaction fails with an unrecoverable error.
///   Returning this error will terminate the scheduler.
pub fn execute_token_update_transaction<C: EntityContextTypes>(
    context: &mut EntityContext<C>,
    transaction_execution: &mut TransactionExecution,
    block_state: &mut BlockStateP11,
    payload: TokenOperationsPayload,
) -> BlockStateResult<TransactionOutcome> {
    // Charge energy
    if let Err(err) =
        transaction_execution.tick_energy(transactions::cost::PLT_OPERATIONS_TRANSACTIONS)
    {
        let _: OutOfEnergyError = err; // assert type of error
        return Ok(TransactionOutcome::Rejected(
            TransactionRejectReason::OutOfEnergy,
        ));
    }

    // Lookup token
    let mut token = match block_state.token_by_id(context, &payload.token_id)? {
        Ok(token) => token,
        Err(TokenNotFoundByIdError(_)) => {
            return Ok(TransactionOutcome::Rejected(
                TransactionRejectReason::NonExistentTokenId(payload.token_id),
            ));
        }
    };
    let token_configuration = token.token_p9_base.token_configuration(context)?;

    let mut events = Vec::new();

    // Decode operations
    let operations = match decode_transaction_cbor::<TokenOperations>(payload.operations).and_then(
        |operations| {
            operations
                .operations
                .iter()
                .try_for_each(validate_holder_accounts)?;
            Ok(operations)
        },
    ) {
        Ok(operations) => operations,
        Err(err) => {
            return Ok(TransactionOutcome::Rejected(
                reject::deserialization_failure(&token_configuration, err),
            ));
        }
    };

    // Execute operations
    for (index, operation) in operations.operations.into_iter().enumerate() {
        match token_module::execute_token_update_operation_at_index(
            transaction_execution,
            context,
            &mut events,
            TokenPXRefMut::TokenP11(&mut token),
            index,
            &operation,
        )
        .nest()?
        {
            Ok(()) => (),
            Err(reject_reason) => {
                return Ok(TransactionOutcome::Rejected(reject_reason));
            }
        };
    }

    // Write back the token
    block_state.update_token(context, token)?;

    // Return events
    Ok(TransactionOutcome::Success(events))
}

/// Execute [`TokenOperation`]
pub fn execute_token_update_operation<C: EntityContextTypes>(
    context: &mut EntityContext<C>,
    transaction_execution: &mut TransactionExecution,
    block_state: &mut BlockStateP11,
    operation_index: usize,
    token_id: &TokenId,
    token_operation: TokenOperation,
    events: &mut Vec<BlockItemEvent>,
) -> ResultWithBlockStateFailure<(), TransactionRejectReason> {
    // Lookup token
    let mut token =
        block_state
            .token_by_id(context, token_id)?
            .map_err(|_err: TokenNotFoundByIdError| {
                TransactionRejectReason::NonExistentTokenId(token_id.clone())
            })?;

    // Execute operation
    token_module::execute_token_update_operation_at_index(
        transaction_execution,
        context,
        events,
        TokenPXRefMut::TokenP11(&mut token),
        operation_index,
        &token_operation,
    )?;

    // Write back the token
    block_state.update_token(context, token)?;

    Ok(())
}
