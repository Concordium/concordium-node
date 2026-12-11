{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Concordium.Scheduler.ProtocolLevelTokens.Queries (
    QueryTokenModuleError (..),
    QueryLockError (..),
    SerializedLockId,
    queryTokenInfo,
    queryAccountTokens,
    queryPLTList,
    queryTokenAuthorizations,
    queryLockList,
    queryLocksByAccount,
    queryLockInfo,
) where

import Data.Functor

import Concordium.Types
import qualified Concordium.Types.Locks as Locks
import qualified Concordium.Types.Queries.Locks as LockQueries
import Concordium.Types.Queries.Tokens

import qualified Concordium.GlobalState.BlockState as BS
import Concordium.GlobalState.Types
import qualified Concordium.Scheduler.ProtocolLevelTokens.RustPLTScheduler.Queries as RustQ

data QueryTokenModuleError
    = -- | The requested token does not exist in the block.
      QTMEUnknownToken
    deriving (Eq)

instance Show QueryTokenModuleError where
    show QTMEUnknownToken = "unknown token"

-- | Get the 'TokenInfo' associated with a 'TokenId' in the given 'BlockState'.
queryTokenInfo ::
    forall m.
    (BS.BlockStateQuery m) =>
    TokenId ->
    BlockState m ->
    m (Either QueryTokenModuleError TokenInfo)
queryTokenInfo tokenId bs = case rustPLTStateVersion (protocolVersion @(MPV m)) of
    NoPLTState -> return (Left QTMEUnknownToken)
    RustPLTState ->
        RustQ.queryTokenInfo bs tokenId <&> \case
            Just tokenInfo -> Right tokenInfo
            Nothing -> Left QTMEUnknownToken

-- | Get the 'TokenAuthorizations' associated with a 'TokenId' in the given 'BlockState'.
queryTokenAuthorizations ::
    forall m.
    (BS.BlockStateQuery m) =>
    TokenId ->
    BlockState m ->
    m (Either QueryTokenModuleError TokenAuthorizations)
queryTokenAuthorizations tokenId bs = case rustPLTStateVersion (protocolVersion @(MPV m)) of
    NoPLTState -> return (Left QTMEUnknownToken)
    RustPLTState ->
        RustQ.queryTokenAuthorizations bs tokenId <&> \case
            Just out -> Right out
            Nothing -> Left QTMEUnknownToken

-- | Get the list of 'Token's on an account.
queryAccountTokens ::
    forall m.
    (PVSupportsPLT (MPV m), BS.BlockStateQuery m) =>
    IndexedAccount m -> BlockState m -> m [Token]
queryAccountTokens acc bs = case rustPLTStateVersion (protocolVersion @(MPV m)) of
    RustPLTState ->
        RustQ.queryTokenAccountInfos bs (fst acc)

-- | Get the list all tokens
queryPLTList ::
    forall m.
    (BS.BlockStateQuery m) =>
    BlockState m ->
    m [TokenId]
queryPLTList bs =
    case rustPLTStateVersion (protocolVersion @(MPV m)) of
        NoPLTState -> return []
        RustPLTState -> RustQ.queryPLTList bs

-- | An error that may occur as a result of a lock query.
data QueryLockError
    = -- | The requested lock does not exist in the block.
      QLEUnknownLock
    deriving (Eq)

instance Show QueryLockError where
    show QLEUnknownLock = "unknown lock"

-- | Get the list of all PLT lock ids that exist in the given block. Protocol versions without PLTs
-- return the empty list.
queryLockList ::
    forall m.
    (BS.BlockStateQuery m) =>
    BlockState m ->
    m [Locks.LockId]
queryLockList bs =
    case rustPLTStateVersion (protocolVersion @(MPV m)) of
        NoPLTState -> return []
        RustPLTState -> RustQ.queryLockList bs

-- | Get lock IDs and CBOR configurations with any grant to the resolved account.
-- Protocol versions without locks return no matches.
queryLocksByAccount ::
    forall m.
    (BS.BlockStateQuery m) =>
    AccountIndex ->
    BlockState m ->
    m [(Locks.LockId, RawCbor)]
queryLocksByAccount accountIndex bs =
    case rustPLTStateVersion (protocolVersion @(MPV m)) of
        NoPLTState -> return []
        RustPLTState -> RustQ.queryLocksByAccount bs accountIndex

type SerializedLockId = RustQ.SerializedLockId

-- | Get the 'LockQueries.LockInfo' for a given lock ID.
queryLockInfo ::
    forall m.
    (BS.BlockStateQuery m) =>
    SerializedLockId ->
    BlockState m ->
    m (Either QueryLockError LockQueries.LockInfo)
queryLockInfo lockId bs = case rustPLTStateVersion (protocolVersion @(MPV m)) of
    NoPLTState -> return (Left QLEUnknownLock)
    RustPLTState ->
        RustQ.queryLockInfo bs lockId <&> \case
            Just lockInfo -> Right lockInfo
            Nothing -> Left QLEUnknownLock
