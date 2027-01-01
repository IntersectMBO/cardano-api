{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Rpc.Server.Internal.UtxoRpc.Query
  ( readParamsMethod
  , readParamsFill
  , readUtxosMethod
  , readUtxosFill
  , searchUtxosMethod
  , searchUtxosFill
  , readGenesisMethod
  , readGenesisFill
  , readEraSummaryMethod
  , readEraSummaryFill
  , paginateByTxIn
  , parseStartToken
  )
where

import Cardano.Api
import Cardano.Api.Experimental.Era
import Cardano.Api.Parser.Text qualified as P
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as U5c
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as UtxoRpc
import Cardano.Rpc.Server.Internal.Error
import Cardano.Rpc.Server.Internal.FieldMask
import Cardano.Rpc.Server.Internal.Monad
import Cardano.Rpc.Server.Internal.Orphans ()
import Cardano.Rpc.Server.Internal.TimedCache (readThroughCache)
import Cardano.Rpc.Server.Internal.UtxoRpc.Predicate
import Cardano.Rpc.Server.Internal.UtxoRpc.Type
import Cardano.Rpc.Server.NodeKernelAccess

import Cardano.Crypto.Hash.Class qualified as Crypto (hashToBytes)
import Cardano.Ledger.Shelley.Genesis qualified as L (ShelleyGenesis, sgNetworkMagic)
import Ouroboros.Consensus.Cardano.Block (CardanoEras)
import Ouroboros.Consensus.HardFork.History qualified as History

import RIO hiding (toList)

import Data.Map.Strict qualified as Map
import Data.ProtoLens (defMessage)
import Data.Text qualified as Text (null, pack)
import Data.Time.Clock (UTCTime)
import GHC.IsList
import Network.GRPC.Spec
import System.FS.API (MountPoint (..), SomeHasFS (..))
import System.FS.IO (ioHasFS)
import System.FilePath (takeDirectory)

import Proto.Google.Protobuf.FieldMask_Fields qualified as FieldMask (paths)

-- | Handle the @ReadParams@ RPC method.
-- Honours the field mask: protocol parameters and the era are queried only for @values@,
-- chain tip queries only for @ledger_tip@.
readParamsMethod
  :: MonadRpc e m
  => Proto UtxoRpc.ReadParamsRequest
  -> m (Proto UtxoRpc.ReadParamsResponse)
readParamsMethod req = do
  nodeConnInfo <- grab
  let fieldMask = resolve $ getProto req ^. U5c.fieldMask . FieldMask.paths
  fmap Proto . runFill (runLocalQuery nodeConnInfo) fieldMask $
    readParamsFill doQueryPParams queryLedgerTip
 where
  doQueryPParams :: LocalQuery UtxoRpc.PParams
  doQueryPParams = queryInCurrentEra $ \eon -> do
    pparams <- throwEither =<< throwEither =<< queryProtocolParameters (convert eon)
    pure . getProto $ obtainCommonConstraints eon (protocolParamsToUtxoRpcPParams eon pparams)

-- | The fields of a @ReadParams@ response, each from the query that obtains it.
readParamsFill
  :: Applicative m
  => m UtxoRpc.PParams
  -- ^ Queries the protocol parameters
  -> m UtxoRpc.ChainPoint
  -- ^ Queries the chain tip
  -> FieldFill m UtxoRpc.ReadParamsResponse
readParamsFill doQueryPParams doQueryTip =
  fillSub @"values" (fill @"cardano" doQueryPParams) <> fill @"ledgerTip" doQueryTip

-- | Handle the @ReadUtxos@ RPC method.
-- Looks up specific UTxO entries by their 'TxIn' keys and returns them
-- along with the ledger tip.
-- Returns an empty response when no keys are provided, matching other
-- UTxO RPC implementations (Dolos, cardano-node-api, Dingo).
-- Rejects a key whose output index exceeds 65535 with @INVALID_ARGUMENT@.
-- Honours the field mask: the UTxO query runs only for @items@, the chain tip
-- queries only for @ledger_tip@, and each item is built only from the fields selected.
readUtxosMethod
  :: MonadRpc e m
  => Proto UtxoRpc.ReadUtxosRequest
  -> m (Proto UtxoRpc.ReadUtxosResponse)
readUtxosMethod req
  | null $ req ^. U5c.keys = pure defMessage
  | otherwise = do
      let keyCount = length $ req ^. U5c.keys
      when (keyCount > maxUtxoQueryKeys)
        $ throwGrpcErrorWithMessage GrpcInvalidArgument
        $ "too many keys: "
          <> tshow keyCount
          <> ", maximum "
          <> tshow maxUtxoQueryKeys
          <> "; batch your requests"

      utxoFilter <-
        QueryUTxOByTxIn . fromList
          <$> mapM
            (either (throwGrpcErrorWithMessage GrpcInvalidArgument) pure . txoRefUtxoRpcToTxIn)
            (req ^. U5c.keys)

      nodeConnInfo <- grab
      let doQueryUtxoFields :: LocalQuery [UtxoFields]
          doQueryUtxoFields = queryInCurrentEra $ \eon -> do
            let sbe = convert eon
            utxo <- throwEither =<< throwEither =<< queryUtxo sbe utxoFilter
            pure . utxoToUtxoFields sbe $ toLedgerUTxO sbe utxo
      let fieldMask = resolve $ getProto req ^. U5c.fieldMask . FieldMask.paths
      fmap Proto . runFill (runLocalQuery nodeConnInfo) fieldMask $
        readUtxosFill doQueryUtxoFields queryLedgerTip

-- | The fields of a @ReadUtxos@ response, each from the query that obtains it.
readUtxosFill
  :: Monad m
  => m [UtxoFields]
  -- ^ Queries the UTxO entries of the requested keys
  -> m UtxoRpc.ChainPoint
  -- ^ Queries the chain tip
  -> FieldFill m UtxoRpc.ReadUtxosResponse
readUtxosFill doQueryUtxoFields doQueryTip =
  fillEach @"items" doQueryUtxoFields (`fillFrom` utxoFill) <> fill @"ledgerTip" doQueryTip

-- | Bounds per-request UTxO lookups the node performs: ReadUtxos keys and
-- SearchUtxos predicate address terms. SearchUtxos pagination caps at 10_000 per page.
maxUtxoQueryKeys :: Int
maxUtxoQueryKeys = 20_000

-- | Handle the @SearchUtxos@ RPC method.
-- Filters the UTxO set by a predicate and returns a paginated result.
-- The predicate must contain exact address matches so the query can be
-- narrowed; broad predicates are rejected with @INVALID_ARGUMENT@.
-- Honours the field mask: the UTxO query runs only for @items@ or @next_token@,
-- the chain tip queries only for @ledger_tip@, and each item is built only from
-- the fields selected.
searchUtxosMethod
  :: MonadRpc e m
  => Proto UtxoRpc.SearchUtxosRequest
  -> m (Proto UtxoRpc.SearchUtxosResponse)
searchUtxosMethod req = do
  let maxItems = req ^. U5c.maxItems

  startCursor <- fromEither . parseStartToken $ req ^. U5c.maybe'startToken

  (compiledPredicate, utxoFilter) <- case req ^. U5c.maybe'predicate of
    Just p
      -- Counted on raw terms: repeated addresses would dodge a distinct-address
      -- cap, and compiling/merging the predicate still costs one step per term.
      | not . null . drop maxUtxoQueryKeys $ predicateLeaves p ->
          throwGrpcErrorWithMessage GrpcInvalidArgument $
            "predicate names more than "
              <> tshow maxUtxoQueryKeys
              <> " address terms (repeated addresses count); batch your requests"
      | Just compiled <- compileUtxoPredicate p ->
          pure (compiled, QueryUTxOByAddress $ compiledPredicateAddresses compiled)
    _ ->
      throwGrpcErrorWithMessage
        GrpcInvalidArgument
        "predicate too broad: must contain exact address match to avoid fetching the entire UTxO set"

  nodeConnInfo <- grab
  let doQueryPage :: LocalQuery ([UtxoFields], Maybe Text)
      doQueryPage = queryInCurrentEra $ \eon -> obtainCommonConstraints eon $ do
        let sbe = convert eon
        utxo <- throwEither =<< throwEither =<< queryUtxo sbe utxoFilter
        let (page, nextTok) =
              paginateByTxIn (matchesCompiledPredicate compiledPredicate) (unUTxO utxo) startCursor maxItems
            toUtxoFields (txIn, txOut) =
              txInTxOutToUtxoFields sbe (toShelleyTxIn txIn) (toShelleyTxOut sbe txOut)
        pure (map toUtxoFields page, nextTok)
  let fieldMask = resolve $ getProto req ^. U5c.fieldMask . FieldMask.paths
  fmap Proto . runFill (runLocalQuery nodeConnInfo) fieldMask $
    searchUtxosFill doQueryPage queryLedgerTip

-- | The fields of a @SearchUtxos@ response, each from the query that obtains it.
-- The page query runs once for @items@ and @next_token@ together.
searchUtxosFill
  :: Applicative m
  => m ([UtxoFields], Maybe Text)
  -- ^ Queries one page of matching UTxO entries and the token of the next page
  -> m UtxoRpc.ChainPoint
  -- ^ Queries the chain tip
  -> FieldFill m UtxoRpc.SearchUtxosResponse
searchUtxosFill doQueryPage doQueryTip =
  fillShared doQueryPage (fillEach @"items" fst (`fillFrom` utxoFill) <> fill @"maybe'nextToken" snd)
    <> fill @"ledgerTip" doQueryTip

-- | Handle the @ReadGenesis@ RPC method.
-- Returns the chain's identity - the Shelley genesis hash and the CAIP-2 chain
-- identifier - together with the @cardano@ config, the Byron, Shelley, Alonzo
-- and Conway genesis parameters mapped by 'genesisBundleToProto'.
--
-- The whole Shelley genesis comes from the bundle's cache, so the file is only
-- read on a cache miss. The @FAILED_PRECONDITION@ that
-- 'readShelleyGenesisWithInitialFunds' raises for a genesis file that has
-- changed since the node started is therefore raised on cache misses only: a
-- file edited while the cache is warm goes unnoticed until the cache next
-- empties, which is at most five idle minutes later.
-- Honours the field mask: the Shelley genesis is read only for @caip2@ or @cardano@,
-- and 'genesisBundleToProto' runs only for @cardano@.
readGenesisMethod
  :: MonadRpc e m
  => Proto UtxoRpc.ReadGenesisRequest
  -> m (Proto UtxoRpc.ReadGenesisResponse)
readGenesisMethod req = do
  nodeKernelAccess <- grabNodeKernelAccess
  let genesisBundle@GenesisBundle
        { shelleyGenesisHash
        , shelleyGenesis = (shelleyGenesisFile, shelleyGenesisCache)
        } = genesisConfig nodeKernelAccess
      doReadShelley =
        readThroughCache shelleyGenesisCache $
          readShelleyGenesisWithInitialFunds shelleyGenesisFile shelleyGenesisHash
  let fieldMask = resolve $ getProto req ^. U5c.fieldMask . FieldMask.paths
  fmap Proto . runFill id fieldMask $
    readGenesisFill
      (Crypto.hashToBytes $ unGenesisHashShelley shelleyGenesisHash)
      doReadShelley
      (getProto . genesisBundleToProto genesisBundle)

-- | The fields of a @ReadGenesis@ response. The Shelley genesis is read once, and
-- only when @caip2@ or @cardano@ is selected; the conversion runs only for @cardano@.
readGenesisFill
  :: Applicative m
  => ByteString
  -- ^ The Blake2b-256 hash of the Shelley genesis file
  -> m L.ShelleyGenesis
  -- ^ Reads the Shelley genesis with its initial funds
  -> (L.ShelleyGenesis -> UtxoRpc.Genesis)
  -- ^ Converts the Shelley genesis and the rest of the bundle to the @cardano@ field
  -> FieldFill m UtxoRpc.ReadGenesisResponse
readGenesisFill genesisHash doReadShelley toCardano =
  fill @"genesis" (pure genesisHash)
    <> fillShared
      doReadShelley
      (fill @"caip2" (networkMagicToCaip2 . L.sgNetworkMagic) <> fill @"cardano" toCardano)

-- | Re-read the Shelley genesis file to recover the network's initial funds.
--
-- The genesis consensus keeps in memory is compacted, with the initial funds
-- erased, so the file is the only place they can come from.
readShelleyGenesisWithInitialFunds
  :: forall e m
   . MonadRpc e m
  => ShelleyGenesisFile In
  -- ^ Path to the Shelley genesis file, as the node was configured with it
  -> GenesisHashShelley
  -- ^ Blake2b-256 hash the node computed over that file at startup
  -> m L.ShelleyGenesis
readShelleyGenesisWithInitialFunds shelleyGenesisFile@(File path) bootGenesisHash = do
  -- 'readShelleyGenesis' is the node's own boot-time path: it reads the bytes,
  -- hashes them and checks them against the hash we pass in, then decodes.
  -- Running it at IO because its 'MonadIOTransError' needs a 'MonadCatch' that
  -- 'MonadRpc' does not provide.
  ShelleyConfig bootGenesis _ <-
    either rejectGenesisFile pure
      =<< liftIO (runExceptT (readShelleyGenesis shelleyGenesisFile (Just bootGenesisHash)))
  -- An injection file is named relative to the genesis file's own directory,
  -- which is where consensus mounts it when it injects the funds itself.
  let genesisDirectory = SomeHasFS . ioHasFS . MountPoint $ takeDirectory path
  either (rejectInitialFunds . displayException) pure
    =<< tryAny (liftIO $ resolveShelleyInitialFunds genesisDirectory bootGenesis)
 where
  -- Both helpers carry explicit signatures because their result type is
  -- polymorphic, which MonoLocalBinds would otherwise refuse to generalise on
  -- GHC 9.6 and 9.10.
  rejectGenesisFile :: ShelleyGenesisError -> m a
  rejectGenesisFile = \case
    -- Deliberately not 'renderShelleyGenesisError' for this one: its wording
    -- blames the hash given in the node's configuration file, whereas the hash
    -- we compare against is the one the node itself computed at startup.
    ShelleyGenesisHashMismatch{} ->
      throwGrpcErrorWithMessage GrpcFailedPrecondition $
        "The Shelley genesis file "
          <> tshow path
          <> " has changed since the node started, so it no longer describes the genesis the node is running on."
    err -> throwGrpcErrorWithMessage GrpcInternal $ renderShelleyGenesisError err

  rejectInitialFunds :: String -> m a
  rejectInitialFunds reason =
    throwGrpcErrorWithMessage GrpcInternal $
      "Cannot resolve the initial funds of the Shelley genesis file "
        <> tshow path
        <> ": "
        <> Text.pack reason

-- | Handle the @ReadEraSummary@ RPC method.
-- Returns the node's hard-fork era summary: one entry per era the node's
-- ledger state has seen so far, with name and start/end boundaries. See
-- 'eraSummariesToProto' for exactly which fields are populated.
-- Honours the field mask: the era history is read only for @cardano@, and each
-- era's name, start and end are converted only when selected.
readEraSummaryMethod
  :: MonadRpc e m
  => Proto UtxoRpc.ReadEraSummaryRequest
  -> m (Proto UtxoRpc.ReadEraSummaryResponse)
readEraSummaryMethod req = do
  nodeKernelAccess <- grabNodeKernelAccess
  let fieldMask = resolve $ getProto req ^. U5c.fieldMask . FieldMask.paths
  fmap Proto . runFill id fieldMask $
    readEraSummaryFill (readHardForkSummary nodeKernelAccess) (nodeKernelSystemStart nodeKernelAccess)

-- | The fields of a @ReadEraSummary@ response. The era history is read only when
-- the mask selects @cardano@, and each era's fields are converted only when selected.
readEraSummaryFill
  :: Monad m
  => m (History.Summary (CardanoEras StandardCrypto))
  -- ^ Reads the node's hard-fork era summary
  -> SystemStart
  -- ^ The system start of the chain
  -> FieldFill m UtxoRpc.ReadEraSummaryResponse
readEraSummaryFill doReadSummary systemStart =
  fillSub @"cardano" $
    fillEach @"summaries" (eraSummaryEntries <$> doReadSummary) (`fillFrom` eraSummaryFill systemStart)

-- | The CAIP-2 chain identifier for a Cardano network, keyed on the Shelley
-- network magic.
-- This follows Dolos, the reference UTxO RPC implementation: the three
-- well-known networks get their conventional names, and any other network is
-- identified by its magic.
networkMagicToCaip2 :: Word32 -> Text
networkMagicToCaip2 = \case
  764824073 -> "cardano:mainnet"
  1 -> "cardano:preprod"
  2 -> "cardano:preview"
  magic -> "cardano:" <> tshow magic

-- | Paginate a 'Map' of UTxO entries using cursor-based pagination.
-- The map is already ordered by 'TxIn'\'s 'Ord' instance (lexicographic on 'TxId', then numeric
-- on 'TxIx'), so no sort is needed.
-- The start token is the 'renderTxIn' of the last item on the previous page;
-- all items up to and including it are skipped, so the next page begins
-- immediately after that cursor.
paginateByTxIn
  :: (a -> Bool)
  -- ^ keep only entries whose value satisfies the predicate
  -> Map TxIn a
  -- ^ UTxO entries to paginate, in the map's key order
  -> Maybe TxIn
  -- ^ start cursor: the last 'TxIn' from the previous page, or 'Nothing' for the first page
  -> Int32
  -- ^ maximum number of items per page (0 defaults to 'defaultPageSize',
  -- capped at 'maxPageSize')
  -> ([(TxIn, a)], Maybe Text)
  -- ^ page of results and the next start token ('Nothing' when there are no more pages)
paginateByTxIn keep items startCursor maxItems = (page, nextToken)
 where
  -- 'Map.split' excludes the cursor key itself.
  afterCursor =
    maybe items (\cursor -> snd $ Map.split cursor items) startCursor
  -- Lazy: 'take'/'drop' below force only the page plus one match.
  matching = filter (keep . snd) $ Map.toAscList afterCursor
  limit = min (if maxItems > 0 then fromIntegral maxItems else defaultPageSize) maxPageSize
  page = take limit matching
  hasMore = not . null $ drop limit matching
  nextToken = do
    guard hasMore
    pure . renderTxIn . fst $ last page
  defaultPageSize = 100
  maxPageSize = 10_000

-- | Parse the optional @start_token@ of a paginated request into a cursor.
-- An absent or empty token (the proto3 default) means the first page; any other
-- token that is not a rendered 'TxIn' gives an @INVALID_ARGUMENT@ 'Left'.
parseStartToken
  :: Maybe Text
  -- ^ The request's @start_token@
  -> Either GrpcException (Maybe TxIn)
parseStartToken startToken =
  forM (mfilter (not . Text.null) startToken) $ \token ->
    first (const $ invalidStartToken token) $ P.runParser parseTxIn token
 where
  invalidStartToken token =
    grpcErrorWithMessage GrpcInvalidArgument $ "invalid start_token " <> token

-- | A local state query session at the volatile tip.
type LocalQuery = LocalStateQueryExpr BlockInMode ChainPoint QueryInMode () IO

-- | Run a local state query session at the volatile tip.
runLocalQuery
  :: MonadIO m
  => LocalNodeConnectInfo
  -- ^ Connects to the node
  -> LocalQuery a
  -- ^ The queries to run in the session
  -> m a
runLocalQuery nodeConnInfo =
  liftIO . (throwEither <=< executeLocalStateQueryExpr nodeConnInfo VolatileTip)

-- | Run a query in the node's current era, which must be Conway or later.
queryInCurrentEra
  :: (forall era. Era era -> LocalQuery a)
  -- ^ Builds the query for the current era
  -> LocalQuery a
queryInCurrentEra query = do
  AnyCardanoEra era <- throwEither =<< queryCurrentEra
  eon <- forEraInEon @Era era (error "Minimum Conway era required") pure
  query eon

-- | Query the @ledger_tip@ chain point.
queryLedgerTip :: LocalQuery UtxoRpc.ChainPoint
queryLedgerTip = do
  chainPoint <- throwEither =<< queryChainPoint
  chainBlockNo <- throwEither =<< queryChainBlockNo
  systemStart <- throwEither =<< querySystemStart
  eraHistory <- throwEither =<< queryEraHistory
  timestamp <- slotToTimestamp systemStart eraHistory chainPoint
  pure . getProto $ mkChainPointMsg chainPoint chainBlockNo timestamp

slotToTimestamp
  :: HasCallStack
  => MonadIO m
  => SystemStart -> EraHistory -> ChainPoint -> m UTCTime
slotToTimestamp systemStart eraHistory = \case
  ChainPointAtGenesis -> do
    let SystemStart t = systemStart
    pure t
  ChainPoint slotNo _ ->
    throwEither $ slotToUTCTime systemStart eraHistory slotNo
