{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Rpc.Server.Internal.UtxoRpc.Type.TxOutput
  ( multiAssetToUtxoRpcMultiassets
  , txOutToUtxoRpcTxOutput
  , utxoRpcTxOutputToTxOut
  , txoRefUtxoRpcToTxIn
  , UtxoFields (..)
  , utxoToUtxoFields
  , txInTxOutToUtxoFields
  , utxoFill
  , anyUtxoDataUtxoRpcToUtxo
  )
where

import Cardano.Api.Era
import Cardano.Api.Error
import Cardano.Api.Ledger qualified as L
import Cardano.Api.Monad.Error
import Cardano.Api.Plutus
import Cardano.Api.Pretty (docToText)
import Cardano.Api.Serialise.Raw
import Cardano.Api.Tx
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as U5c
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as UtxoRpc
import Cardano.Rpc.Server.Internal.FieldMask
  ( FieldFill
  , fill
  )
import Cardano.Rpc.Server.Internal.Orphans ()
import Cardano.Rpc.Server.Internal.UtxoRpc.Type.BigInt
import Cardano.Rpc.Server.Internal.UtxoRpc.Type.PlutusData
import Cardano.Rpc.Server.Internal.UtxoRpc.Type.Script

import Cardano.Ledger.Api qualified as L
import Cardano.Ledger.BaseTypes (txIxFromIntegral)
import Cardano.Ledger.Hashes qualified as L (ScriptHash (..), originalBytes)
import Cardano.Ledger.Mary.Value qualified as L (AssetName (..), multiAssetFromList)

import RIO hiding (toList)

import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Short qualified as SBS
import Data.ProtoLens (defMessage)
import Data.Text qualified as Text
import GHC.IsList
import Network.GRPC.Spec

-- | Per-UTxO inputs of 'utxoFill'. The fields are lazy: a field the mask
-- does not select is never computed.
data UtxoFields = UtxoFields
  { utxoFieldsRef :: UtxoRpc.TxoRef
  , utxoFieldsNativeBytes :: ByteString
  , utxoFieldsCardano :: UtxoRpc.TxOutput
  }

-- | The lazy per-field inputs of the @AnyUtxoData@ messages of a ledger UTxO set.
utxoToUtxoFields :: ShelleyBasedEra era -> L.UTxO (ShelleyLedgerEra era) -> [UtxoFields]
utxoToUtxoFields sbe = map (uncurry $ txInTxOutToUtxoFields sbe) . toList . L.unUTxO

-- | The lazy per-field inputs of the @AnyUtxoData@ message of a UTxO entry.
txInTxOutToUtxoFields
  :: forall era
   . ShelleyBasedEra era
  -- ^ The era of the UTxO entry
  -> L.TxIn
  -- ^ The input of the UTxO entry
  -> L.TxOut (ShelleyLedgerEra era)
  -- ^ The output of the UTxO entry
  -> UtxoFields
txInTxOutToUtxoFields sbe txIn txOut =
  UtxoFields
    { utxoFieldsRef = getProto $ inject txIn
    , utxoFieldsNativeBytes =
        shelleyBasedEraConstraints sbe $
          L.serialize' (L.eraProtVerHigh @(ShelleyLedgerEra era)) txOut
    , utxoFieldsCardano = getProto $ txOutToUtxoRpcTxOutput sbe txOut
    }

-- | Fill the fields of the @AnyUtxoData@ message that a mask selects, each from
-- the matching field of the 'UtxoFields' of a UTxO entry.
utxoFill :: FieldFill ((->) UtxoFields) UtxoRpc.AnyUtxoData
utxoFill =
  fill @"nativeBytes" utxoFieldsNativeBytes
    <> fill @"txoRef" utxoFieldsRef
    <> fill @"cardano" utxoFieldsCardano

-- | Convert UTxO RPC @AnyUtxoData@ messages to a ledger UTxO set of the given
-- era. When two messages share a 'UtxoRpc.TxoRef', the first one wins.
anyUtxoDataUtxoRpcToUtxo
  :: forall era m
   . HasCallStack
  => MonadThrow m
  => ShelleyBasedEra era
  -- ^ The era of the UTxO set
  -> [Proto UtxoRpc.AnyUtxoData]
  -- ^ The UTxO entry messages
  -> m (L.UTxO (ShelleyLedgerEra era))
anyUtxoDataUtxoRpcToUtxo sbe = fmap (L.UTxO . fromList) . foldM f mempty
 where
  f
    :: [(L.TxIn, L.TxOut (ShelleyLedgerEra era))]
    -> Proto UtxoRpc.AnyUtxoData
    -> m [(L.TxIn, L.TxOut (ShelleyLedgerEra era))]
  f acc e = do
    txOut <- utxoRpcTxOutputToTxOut sbe $ e ^. U5c.cardano
    txIn <-
      liftEitherError
        . first (stringException . Text.unpack)
        . txoRefUtxoRpcToTxIn @(Either Text)
        $ e ^. U5c.txoRef
    pure $ (toShelleyTxIn txIn, txOut) : acc

-- | Convert a UTxO RPC 'UtxoRpc.TxoRef' to a 'TxIn'.
-- Fails on an invalid hash or an output index above 65535.
txoRefUtxoRpcToTxIn :: MonadError Text m => Proto UtxoRpc.TxoRef -> m TxIn
txoRefUtxoRpcToTxIn txoRef = do
  txId' <-
    either (throwError . ("Invalid TxoRef hash: " <>) . docToText . prettyError) pure
      . deserialiseFromRawBytes AsTxId
      $ txoRef ^. U5c.hash
  txIx' <- txIxFromIntegral ix ?! ("Invalid TxoRef index: " <> tshow ix)
  pure $ TxIn txId' txIx'
 where
  ix = txoRef ^. U5c.index

-- | Convert a ledger transaction output to the UTxO RPC 'UtxoRpc.TxOutput'
-- message. Multi-assets exist from Mary onwards: Shelley and Allegra values are
-- plain 'L.Coin'. Output values hold no zero quantities or empty policies: their
-- compact form drops them.
txOutToUtxoRpcTxOutput
  :: forall era
   . ShelleyBasedEra era
  -> L.TxOut (ShelleyLedgerEra era)
  -> Proto UtxoRpc.TxOutput
txOutToUtxoRpcTxOutput sbe txOut = case sbe of
  ShelleyBasedEraShelley -> toTxOutput mempty
  ShelleyBasedEraAllegra -> toTxOutput mempty
  ShelleyBasedEraMary -> toTxOutput . maryValueMultiAsset $ txOut ^. L.valueTxOutL
  ShelleyBasedEraAlonzo -> toTxOutput . maryValueMultiAsset $ txOut ^. L.valueTxOutL
  ShelleyBasedEraBabbage -> toTxOutput . maryValueMultiAsset $ txOut ^. L.valueTxOutL
  ShelleyBasedEraConway -> toTxOutput . maryValueMultiAsset $ txOut ^. L.valueTxOutL
  ShelleyBasedEraDijkstra -> toTxOutput . maryValueMultiAsset $ txOut ^. L.valueTxOutL
 where
  maryValueMultiAsset :: L.MaryValue -> L.MultiAsset
  maryValueMultiAsset (L.MaryValue _ multiAsset) = multiAsset

  toTxOutput :: L.AnyEraTxOut (ShelleyLedgerEra era) => L.MultiAsset -> Proto UtxoRpc.TxOutput
  toTxOutput multiAsset = do
    let
      -- CAVEAT: this is a canonical re-encoding, not guaranteed to be the
      -- original on-chain bytes. The ledger does not memoise TxOut (unlike
      -- TxBody, Data and scripts), and its decoders accept non-canonical
      -- encodings, so decode-then-encode may differ from the submitter's
      -- bytes for historical outputs.
      originalCbor = L.serialize' (L.eraProtVerHigh @(ShelleyLedgerEra era)) txOut
      -- datums exist from Alonzo onwards
      datumRpc =
        txOut ^. L.datumTxOutG >>= \case
          L.NoDatum ->
            Nothing
          L.DatumHash dataHash ->
            Just $
              defMessage
                & U5c.hash .~ dataHashBytes dataHash
                & U5c.maybe'payload .~ Nothing -- we don't have it
                & U5c.maybe'originalCbor .~ Nothing
          L.Datum binaryData -> do
            let datumData = L.binaryDataToData binaryData
            Just $
              defMessage
                & U5c.hash .~ dataHashBytes (L.hashBinaryData binaryData)
                & U5c.payload .~ scriptDataToUtxoRpcPlutusData (fromPlutusData $ L.getPlutusData datumData)
                & U5c.originalCbor .~ L.originalBytes datumData
      -- reference scripts exist from Babbage onwards
      referenceScript = join $ txOut ^. L.referenceScriptTxOutG

    defMessage
      & U5c.address .~ L.serialiseAddr (txOut ^. L.addrTxOutL)
      & U5c.coin .~ inject (txOut ^. L.coinTxOutL)
      & U5c.assets .~ multiAssetToUtxoRpcMultiassets multiAsset
      & U5c.maybe'datum .~ datumRpc
      & U5c.script .~ maybe defMessage (ledgerScriptToUtxoRpcScript sbe) referenceScript
      & U5c.originalCbor .~ originalCbor

  dataHashBytes :: L.DataHash -> ByteString
  dataHashBytes = L.hashToBytes . L.extractHash

-- | Convert a ledger 'L.MultiAsset' to UTxO RPC 'UtxoRpc.Multiasset' messages,
-- one per policy. Zero quantities are left out, but a policy stays, with an
-- empty asset list, when all its quantities are zero.
multiAssetToUtxoRpcMultiassets :: L.MultiAsset -> [Proto UtxoRpc.Multiasset]
multiAssetToUtxoRpcMultiassets (L.MultiAsset multiAsset) =
  toList multiAsset <&> \(L.PolicyID (L.ScriptHash policyHash), policyAssets) -> do
    let assets =
          filter ((/= 0) . snd) (toList policyAssets) <&> \(L.AssetName assetName, quantity) -> do
            defMessage
              & U5c.name .~ SBS.fromShort assetName
              -- we don't have access to info if the coin was minted in the transaction,
              -- maybe we should add it later
              -- & U5c.maybe'mintCoin .~ Nothing
              & U5c.quantity .~ inject quantity
    defMessage
      & U5c.policyId .~ L.hashToBytes policyHash
      & U5c.assets .~ assets

-- | Convert a UTxO RPC 'UtxoRpc.TxOutput' message to a ledger transaction output
-- of the given era. Fails on a malformed field, on a value that has no compact
-- form, and on a field the era cannot hold: multi-assets before Mary, datums
-- before Alonzo, and inline datums and reference scripts before Babbage.
utxoRpcTxOutputToTxOut
  :: forall era m
   . HasCallStack
  => MonadThrow m
  => ShelleyBasedEra era
  -- ^ The era of the transaction output
  -> Proto UtxoRpc.TxOutput
  -- ^ The transaction output message
  -> m (L.TxOut (ShelleyLedgerEra era))
utxoRpcTxOutputToTxOut sbe txOutput = shelleyBasedEraConstraints sbe $ do
  let addressBytes = txOutput ^. U5c.address
  address <-
    liftEitherError $
      L.decodeAddr addressBytes
        ?! SerialiseAsRawBytesError
          ( "Unable to deserialise AddressInEra era, address (hex): "
              <> BSC.unpack (Base16.encode addressBytes)
          )
  datum <-
    case txOutput ^. U5c.maybe'datum of
      Just datumRpc ->
        case datumRpc ^. U5c.maybe'originalCbor of
          Just cbor ->
            either (throwM . stringException) (pure . L.Datum) . L.makeBinaryData $ SBS.toShort cbor
          Nothing ->
            fmap (L.DatumHash . L.unsafeMakeSafeHash) . liftEitherError $
              L.hashFromBytes (datumRpc ^. U5c.hash)
                ?! SerialiseAsRawBytesError "Unable to deserialise Hash ScriptData"
      Nothing -> pure L.NoDatum
  referenceScript <- utxoRpcScriptToLedgerScript sbe $ txOutput ^. U5c.script
  coin <- L.Coin <$> txOutput ^. U5c.coin . to utxoRpcBigIntToInteger
  multiAsset <- fmap (L.multiAssetFromList . join) . forM (txOutput ^. U5c.assets) $ \policyAssets -> do
    policyId <-
      fmap (L.PolicyID . L.ScriptHash) . liftEitherError $
        L.hashFromBytes (policyAssets ^. U5c.policyId)
          ?! SerialiseAsRawBytesError "Unable to deserialise ScriptHash"
    forM (policyAssets ^. U5c.assets) $ \asset -> do
      let assetNameBytes = asset ^. U5c.name
      when (BS.length assetNameBytes > 32) . throwErrorM $
        SerialiseAsRawBytesError
          "Unable to deserialise AssetName (the bytestring should be no longer than 32 bytes long \
          \which corresponds to a hex representation of 64 characters)"
      quantity <- asset ^. U5c.quantity . to utxoRpcBigIntToInteger
      pure (policyId, L.AssetName $ SBS.toShort assetNameBytes, quantity)
  let maryValue = L.MaryValue coin multiAsset
      rejectMultiAssets :: m ()
      rejectMultiAssets = unless (multiAsset == mempty) $ unsupported "multi-assets"
      rejectDatum :: m ()
      rejectDatum = unless (datum == L.NoDatum) $ unsupported "datums"
      rejectReferenceScript :: m ()
      rejectReferenceScript = unless (null referenceScript) $ unsupported "reference scripts"
      babbageEraTxOut
        :: L.BabbageEraTxOut (ShelleyLedgerEra era)
        => L.Value (ShelleyLedgerEra era)
        -> m (L.TxOut (ShelleyLedgerEra era))
      babbageEraTxOut value = do
        txOut <- mkTxOut address value
        pure $
          txOut
            & L.datumTxOutL .~ datum
            & L.referenceScriptTxOutL .~ referenceScript
  case sbe of
    ShelleyBasedEraShelley -> do
      rejectMultiAssets
      rejectDatum
      rejectReferenceScript
      mkTxOut address coin
    ShelleyBasedEraAllegra -> do
      rejectMultiAssets
      rejectDatum
      rejectReferenceScript
      mkTxOut address coin
    ShelleyBasedEraMary -> do
      rejectDatum
      rejectReferenceScript
      mkTxOut address maryValue
    ShelleyBasedEraAlonzo -> do
      rejectReferenceScript
      dataHash <- case datum of
        L.NoDatum -> pure L.SNothing
        L.DatumHash datumHash -> pure $ L.SJust datumHash
        L.Datum _ -> unsupported "inline datums"
      txOut <- mkTxOut address maryValue
      pure $ txOut & L.dataHashTxOutL .~ dataHash
    ShelleyBasedEraBabbage -> babbageEraTxOut maryValue
    ShelleyBasedEraConway -> babbageEraTxOut maryValue
    ShelleyBasedEraDijkstra -> babbageEraTxOut maryValue
 where
  -- the ledger constructors call 'error' on a value without a compact form
  mkTxOut :: L.EraTxOut era' => L.Addr -> L.Value era' -> m (L.TxOut era')
  mkTxOut address value = do
    when (isNothing $ L.toCompact value) . throwM . stringException $
      "Cannot decode UTxORPC TxOutput: the value has no compact form: " <> show value
    pure $ L.mkBasicTxOut address value

  unsupported :: String -> m a
  unsupported fields =
    throwM . stringException $
      "Cannot decode UTxORPC TxOutput: " <> show sbe <> " has no " <> fields
