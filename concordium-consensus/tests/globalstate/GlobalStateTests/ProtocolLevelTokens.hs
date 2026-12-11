{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module GlobalStateTests.ProtocolLevelTokens (tests) where

import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Control.Monad.Trans.Maybe
import qualified Data.ByteString.Base16.Lazy as B16
import qualified Data.ByteString.Lazy as LBS
import Test.HUnit
import Test.Hspec

import Concordium.Genesis.Data
import Concordium.Types
import Concordium.Types.HashableTo

import Concordium.GlobalState.Persistent.BlobStore
import Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens
import qualified Concordium.GlobalState.Persistent.BlockState.ProtocolLevelTokens.RustPLTBlockState as RustPLT

newtype P10BlobStore a = P10BlobStore {runP10BlobStore :: MemBlobStoreT IO a}
    deriving (Functor, Applicative, Monad, MonadIO)

instance MonadBlobStore P10BlobStore where
    storeRaw = P10BlobStore . storeRaw
    loadRaw = P10BlobStore . loadRaw
    flushStore = P10BlobStore flushStore
    getCallbacks = P10BlobStore getCallbacks
    withBlobPtr blobPtr = P10BlobStore . withBlobPtr blobPtr
    loadBlobPtr = P10BlobStore . loadBlobPtr

instance MonadProtocolVersion P10BlobStore where
    type MPV P10BlobStore = 'P10

newtype P11Migration m a = P11Migration {runP11Migration :: MaybeT m a}
    deriving (Functor, Applicative, Monad, MonadIO)

instance MonadTrans P11Migration where
    lift = P11Migration . lift

instance (MonadBlobStore m) => MonadBlobStore (P11Migration m) where
    storeRaw = lift . storeRaw
    loadRaw = lift . loadRaw
    flushStore = lift flushStore
    getCallbacks = lift getCallbacks
    withBlobPtr blobPtr = lift . withBlobPtr blobPtr
    loadBlobPtr = lift . loadBlobPtr

instance MonadProtocolVersion (P11Migration P10BlobStore) where
    type MPV (P11Migration P10BlobStore) = 'P11

-- | Load the original Haskell-written blob bytes through the production Rust loader.
withFixture :: LBS.ByteString -> MemBlobStoreT IO a -> IO a
withFixture hex action = do
    bytes <- either assertFailure pure (B16.decode hex)
    store <- newMemBlobStoreWithBytes bytes
    runMemBlobStoreT action store

emptyFixture, simpleFixture :: LBS.ByteString
emptyFixture = "00000000000000080000000000000000"
simpleFixture = "000000000000002806746f6b656e310505050505050505050505050505050505050505050505050505050505050505020000000000000025edbda48b85971b3a874334ca94f07e55e6a6e63eabca968d1257a3223e1b84e14002010100000000000000002503b0eab929105fd6df1ec793cbaf1b554a7a385520a9f7c902adf0219ace6dab4002000000000000000000003648b07111a93452374c7bcf66ee01959af6b4a52cb7cd299341e9ea77b378b0230300000201000000000000005d020000000000000030000000000000000901000000000000008a0000000000000011000000000000000000000000000000c86400000000000000090000000000000000d9000000000000002806746f6b656e3205050505050505050505050505050505050505050505050505050505050505050400000000000000010000000000000000110000000000000103000000000000013300000000000000000900000000000000013c0000000000000021000000000000000201000000000000000000000000000000f20000000000000155"

fixtureTestLoadEmpty :: Assertion
fixtureTestLoadEmpty = withFixture emptyFixture $ do
    state <- RustPLT.loadFromBlobRef @_ @'P9 (BlobRef 0)
    (actual :: RustPLT.ProtocolLevelTokensHash) <- getHashM state
    expected <- getHashM =<< RustPLT.empty @_ @'P9
    liftIO $ assertEqual "empty PLT hash" expected actual

fixtureTestLoadSimple :: Assertion
fixtureTestLoadSimple = withFixture simpleFixture $ do
    state <- RustPLT.loadFromBlobRef @_ @'P10 (BlobRef 358)
    (actual :: RustPLT.ProtocolLevelTokensHash) <- getHashM state
    liftIO $ assertEqual "Haskell PLT hash" "d202e9153fea3fdd22c594be21d471c07e9619abc0baad3faca5c81f0bb1504b" (show actual)

fixtureTestMigrateEmpty :: Assertion
fixtureTestMigrateEmpty = withFixture emptyFixture . runP10BlobStore $ do
    old <- makeRustPLTBlockState <$> RustPLT.loadFromBlobRef (BlobRef 0)
    migrated <-
        runMaybeT . runP11Migration $
            migrateProtocolLevelTokensForPV
                (StateMigrationParametersP10ToP11 (error "PLT migration does not inspect P11 migration data"))
                old
    new <- maybe (liftIO $ assertFailure "P10-to-P11 PLT migration unexpectedly failed") pure migrated
    reloaded <- loadRef =<< storeRef new
    (actual :: RustPLT.ProtocolLevelTokensHash) <- getHashM (getRustPLTBlockState reloaded)
    expected <- getHashM =<< RustPLT.empty @_ @'P11
    liftIO $ assertEqual "migrated empty PLT hash" expected actual

tests :: Spec
tests = describe "GlobalStateTests.ProtocolLevelTokens" $ do
    it "loads Haskell-written empty PLTs with Rust" fixtureTestLoadEmpty
    it "preserves the Haskell hash of populated PLTs loaded with Rust" fixtureTestLoadSimple
    it "migrates Haskell-written empty P10 PLTs to P11" fixtureTestMigrateEmpty
