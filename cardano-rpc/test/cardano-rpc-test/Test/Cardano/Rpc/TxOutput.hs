{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Rpc.TxOutput where

import Cardano.Api.Address (byronAddressInEra)
import Cardano.Api.Era
  ( AnyShelleyBasedEra (..)
  , ShelleyBasedEra (..)
  , shelleyBasedEraConstraints
  )
import Cardano.Api.Experimental.Era
import Cardano.Api.Ledger qualified as L
import Cardano.Api.Plutus (hashScriptDataBytes)
import Cardano.Api.Serialise.Raw
import Cardano.Api.Tx
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as U5c
import Cardano.Rpc.Server.Internal.UtxoRpc.Type

import Cardano.Ledger.Api qualified as L (Addr (..), serialiseAddr)
import Cardano.Ledger.Binary (decodeFull')

import RIO

import Data.ByteString qualified as BS
import Data.ProtoLens (defMessage)
import Network.GRPC.Spec (Proto (..))

import Test.Gen.Cardano.Api.Typed
  ( genAddressByron
  , genAddressInEra
  , genTxId
  , genTxOutUTxOContext
  )

import Hedgehog
import Hedgehog qualified as H
import Hedgehog.Extras qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree)
import Test.Tasty.Hedgehog (testPropertyNamed)

era :: Era ConwayEra
era = ConwayEra

-- | A ledger transaction output survives the conversion to a UTxO RPC
-- 'U5c.TxOutput' and back, in every Shelley-based era.
test_roundtrip_tx_output :: [TestTree]
test_roundtrip_tx_output =
  [ testPropertyNamed (show sbe) (fromString (show sbe)) $ txOutputRoundTrip sbe
  | AnyShelleyBasedEra sbe <- [minBound .. maxBound]
  ]

txOutputRoundTrip :: ShelleyBasedEra era -> Property
txOutputRoundTrip sbe = H.property $ shelleyBasedEraConstraints sbe $ do
  txOut <- forAll $ toShelleyTxOut sbe <$> genTxOutWithByronAddresses sbe
  H.tripping
    txOut
    (txOutToUtxoRpcTxOutput sbe)
    (first @Either displayException . utxoRpcTxOutputToTxOut sbe)

-- | Test that TxOutput fields carry raw bytes on the wire
hprop_tx_output_wire_format :: Property
hprop_tx_output_wire_format = H.property $ do
  txOut@(TxOut addressInEra _ datum _) <- forAll $ genTxOutUTxOContext (convert era)

  let protoTxOutput = txOutToUtxoRpcTxOutput (convert era) $ toShelleyTxOut (convert era) txOut

  H.note_ "Address field carries raw ledger address bytes"
  protoTxOutput ^. U5c.address === serialiseToRawBytes addressInEra

  H.note_ "Original CBOR field roundtrips to the ledger-serialised TxOut"
  decodedTxOut <-
    H.leftFail $ decodeFull' (eraProtVerHigh era) (protoTxOutput ^. U5c.originalCbor)
  decodedTxOut === obtainCommonConstraints era (toShelleyTxOut (convert era) txOut)

  case datum of
    TxOutDatumNone -> pure ()
    TxOutDatumHash _ scriptDataHash -> do
      H.note_ "Datum hash field carries the raw script data hash"
      protoTxOutput ^. U5c.datum . U5c.hash === serialiseToRawBytes scriptDataHash
    TxOutDatumInline _ hashableScriptData -> do
      H.note_ "Inline datum hash field carries the datum hash, not the datum CBOR"
      protoTxOutput ^. U5c.datum . U5c.hash
        === serialiseToRawBytes (hashScriptDataBytes hashableScriptData)

-- | The decoder rejects what a ledger output of the era cannot hold, and
-- decodes the same field from the first era that has it.
hprop_tx_output_decoder_rejects_what_the_era_cannot_hold :: Property
hprop_tx_output_decoder_rejects_what_the_era_cannot_hold = H.propertyOnce $ do
  keyHash <- H.nothingFail . L.hashFromBytes $ BS.replicate 28 0
  let address = L.Addr L.Testnet (L.KeyHashObj $ L.KeyHash keyHash) L.StakeRefNull
      txOutput :: Proto U5c.TxOutput
      txOutput =
        defMessage
          & U5c.address .~ L.serialiseAddr address
          & U5c.coin .~ inject @Integer 2000000
      asset = defMessage & U5c.name .~ "token" & U5c.quantity .~ inject @Integer 1
      multiasset = defMessage & U5c.policyId .~ BS.replicate 28 1 & U5c.assets .~ [asset]
      withMultiasset = txOutput & U5c.assets .~ [multiasset]
      withDatumHash = txOutput & U5c.datum .~ (defMessage & U5c.hash .~ BS.replicate 32 2)
      -- the CBOR encoding of the integer 42
      withInlineDatum = txOutput & U5c.datum .~ (defMessage & U5c.originalCbor .~ "\x18\x2a")
      withScript =
        txOutput & U5c.script .~ (defMessage & U5c.native . U5c.scriptPubkeyHash .~ BS.replicate 28 3)
      withNegativeCoin = txOutput & U5c.coin .~ inject @Integer (-1)

  H.note_ "The output without optional fields decodes in every era"
  forM_ [minBound .. maxBound] $ \(AnyShelleyBasedEra sbe) ->
    H.assertWith txOutput $ isDecodedIn sbe

  H.note_ "Multi-assets need Mary"
  H.assertWith withMultiasset $ not . isDecodedIn ShelleyBasedEraAllegra
  H.assertWith withMultiasset $ isDecodedIn ShelleyBasedEraMary

  H.note_ "Datum hashes need Alonzo"
  H.assertWith withDatumHash $ not . isDecodedIn ShelleyBasedEraMary
  H.assertWith withDatumHash $ isDecodedIn ShelleyBasedEraAlonzo

  H.note_ "Inline datums and reference scripts need Babbage"
  H.assertWith withInlineDatum $ not . isDecodedIn ShelleyBasedEraAlonzo
  H.assertWith withInlineDatum $ isDecodedIn ShelleyBasedEraBabbage
  H.assertWith withScript $ not . isDecodedIn ShelleyBasedEraAlonzo
  H.assertWith withScript $ isDecodedIn ShelleyBasedEraBabbage

  H.note_ "A negative coin has no compact form"
  H.assertWith withNegativeCoin $ not . isDecodedIn ShelleyBasedEraConway

-- | A 'U5c.TxoRef' index above 65535 is rejected rather than wrapped into a smaller 'TxIx'.
hprop_txo_ref_index_above_max_is_rejected :: Property
hprop_txo_ref_index_above_max_is_rejected = H.property $ do
  txId' <- forAll genTxId
  outputIndex <- forAll . Gen.word32 $ Range.linear 65536 maxBound
  let txoRef =
        defMessage
          & U5c.hash .~ serialiseToRawBytes txId'
          & U5c.index .~ outputIndex
  H.assertWith (txoRefUtxoRpcToTxIn @(Either Text) txoRef) isLeft

isDecodedIn :: ShelleyBasedEra era -> Proto U5c.TxOutput -> Bool
isDecodedIn sbe = isRight . utxoRpcTxOutputToTxOut @_ @(Either SomeException) sbe

-- | A transaction output with a Shelley or a Byron address:
-- 'genTxOutUTxOContext' generates Shelley addresses only.
genTxOutWithByronAddresses :: ShelleyBasedEra era -> Gen (TxOut CtxUTxO era)
genTxOutWithByronAddresses sbe = do
  TxOut _ value datum referenceScript <- genTxOutUTxOContext sbe
  address <- Gen.choice [genAddressInEra sbe, byronAddressInEra <$> genAddressByron]
  pure $ TxOut address value datum referenceScript
