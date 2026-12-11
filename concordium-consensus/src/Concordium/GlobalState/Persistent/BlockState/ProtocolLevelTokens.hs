{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- We suppress redundant constraint warnings since GHC does not detect when a constraint is used
-- for pattern matching. (See: https://gitlab.haskell.org/ghc/ghc/-/issues/20896)
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Protocol-level token state backed by the Rust PLT block state.
module Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens where

import Control.Arrow (second)
import Data.Bits (Bits)
import Data.Serialize (Serialize (put), runPut)
import Data.Word (Word64)

import qualified Concordium.Crypto.SHA256 as SHA256
import Concordium.Genesis.Data
import Concordium.Types
import Concordium.Types.Conditionally
import Concordium.Types.HashableTo

import Concordium.GlobalState.Persistent.BlobStore
import Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens.RustPLTBlockState as RustBS
import Concordium.GlobalState.Types (RustPLTStateVersion (..), rustPLTStateVersion)

-- | A token index is the index of a token in the PLT table.
newtype TokenIndex = TokenIndex {theTokenIndex :: Word64}
    deriving newtype (Eq, Ord, Serialize, Show, Num, Real, Enum, Integral, Bounded, Bits)

instance (MonadBlobStore m) => BlobStorable m TokenIndex

instance HashableTo SHA256.Hash TokenIndex where
    getHash = SHA256.hash . runPut . put . theTokenIndex

-- | Protocol-level token state is absent before P9 and Rust-managed thereafter.
data ProtocolLevelTokensForPV (pv :: ProtocolVersion) where
    ProtocolLevelTokensNone ::
        (PltStateVersionFor pv ~ 'PLTStateNone) =>
        ProtocolLevelTokensForPV pv
    ProtocolLevelTokensV1 ::
        (PltStateVersionFor pv ~ 'PLTStateV1) =>
        RustBS.ForeignPLTBlockStatePtr pv -> ProtocolLevelTokensForPV pv

instance
    forall m pv.
    (MonadBlobStore m, IsProtocolVersion pv) =>
    BlobStorable m (ProtocolLevelTokensForPV pv)
    where
    load = case rustPLTStateVersion (protocolVersion @pv) of
        NoPLTState -> return $ return ProtocolLevelTokensNone
        RustPLTState -> fmap ProtocolLevelTokensV1 <$> load
    storeUpdate ProtocolLevelTokensNone = return (return (), ProtocolLevelTokensNone)
    storeUpdate (ProtocolLevelTokensV1 fstate) = second ProtocolLevelTokensV1 <$> storeUpdate fstate

instance (MonadBlobStore m) => Cacheable m (ProtocolLevelTokensForPV pv) where
    cache = \case
        ProtocolLevelTokensNone -> return ProtocolLevelTokensNone
        ProtocolLevelTokensV1 fstate -> ProtocolLevelTokensV1 <$> cache fstate

instance
    (MonadBlobStore m, b ~ PltStatePresent (PltStateVersionFor pv)) =>
    MHashableTo m (Conditionally b ProtocolLevelTokensHash) (ProtocolLevelTokensForPV pv)
    where
    getHashM = \case
        ProtocolLevelTokensNone -> return CFalse
        ProtocolLevelTokensV1 fstate -> CTrue <$> getHashM fstate

-- | Get 'ForeignPLTBlockStatePtr' in the Rust managed version of 'ProtocolLevelTokensForPV'.
getRustPLTBlockState ::
    (PltStateVersionFor pv ~ 'PLTStateV1) =>
    ProtocolLevelTokensForPV pv ->
    RustBS.ForeignPLTBlockStatePtr pv
getRustPLTBlockState (ProtocolLevelTokensV1 state) = state

-- | Set 'ForeignPLTBlockStatePtr' in the Rust managed version of 'ProtocolLevelTokensForPV'.
makeRustPLTBlockState ::
    (PltStateVersionFor pv ~ 'PLTStateV1) =>
    RustBS.ForeignPLTBlockStatePtr pv ->
    ProtocolLevelTokensForPV pv
makeRustPLTBlockState = ProtocolLevelTokensV1

-- | An empty 'ProtocolLevelTokensForPV' with no tokens.
emptyProtocolLevelTokensForPV ::
    forall m pv.
    (MonadBlobStore m, IsProtocolVersion pv) =>
    m (ProtocolLevelTokensForPV pv)
emptyProtocolLevelTokensForPV = case rustPLTStateVersion (protocolVersion @pv) of
    NoPLTState -> return $ ProtocolLevelTokensNone
    RustPLTState -> ProtocolLevelTokensV1 <$> RustBS.empty

-- | Migrate the PLT state in Rust, or initialize it when PLTs are introduced.
migrateProtocolLevelTokensForPV ::
    forall t m.
    ( SupportMigration m t,
      MonadProtocolVersion m,
      MonadProtocolVersion (t m)
    ) =>
    StateMigrationParameters (MPV m) (MPV (t m)) ->
    ProtocolLevelTokensForPV (MPV m) ->
    t m (ProtocolLevelTokensForPV (MPV (t m)))
migrateProtocolLevelTokensForPV _ ProtocolLevelTokensNone = do
    -- When migrating from a version where there are no protocol-level tokens, we use the
    -- empty protocol level tokens (if the new state supports PLTs).
    emptyProtocolLevelTokensForPV
migrateProtocolLevelTokensForPV migration (ProtocolLevelTokensV1 oldState) =
    case rustPLTStateVersion (protocolVersion @(MPV (t m))) of
        NoPLTState -> case migration of {}
        RustPLTState -> ProtocolLevelTokensV1 <$> RustBS.migrate oldState
