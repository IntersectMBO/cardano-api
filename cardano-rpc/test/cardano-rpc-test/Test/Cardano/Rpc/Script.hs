{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Rpc.Script where

import Cardano.Api.Era
import Cardano.Api.Ledger qualified as L
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as U5c
import Cardano.Rpc.Server.Internal.UtxoRpc.Type.Script
  ( ledgerNativeScriptToUtxoRpcNativeScript
  , utxoRpcScriptToLedgerScript
  )

import Cardano.Ledger.Allegra.Scripts qualified as L
import Cardano.Ledger.Api qualified as L (DijkstraEra)
import Cardano.Ledger.Core qualified as L (EraScript (NativeScript))
import Cardano.Ledger.Dijkstra.Scripts qualified as L
import Cardano.Ledger.Hashes qualified as L (ScriptHash (..))
import Cardano.Ledger.Shelley.Scripts qualified as L

import RIO

import Data.ByteString qualified as BS
import Data.ProtoLens (defMessage)
import GHC.IsList (fromList)
import Network.GRPC.Spec (Proto)

import Hedgehog
import Hedgehog.Extras qualified as H

-- | A Dijkstra guard script has no utxorpc counterpart yet, so it must convert to
-- the empty 'NativeScript' message rather than crashing.
hprop_dijkstra_guard_script_converts_to_empty_native_script :: Property
hprop_dijkstra_guard_script_converts_to_empty_native_script = H.propertyOnce $ do
  rawHash <- H.nothingFail $ L.hashFromBytes (BS.replicate 28 0)
  let guardScript = L.RequireGuard (L.KeyHashObj (L.KeyHash rawHash))

  ledgerNativeScriptToUtxoRpcNativeScript ShelleyBasedEraDijkstra guardScript === defMessage

-- | Dijkstra guard scripts nested in a script list convert to empty
-- 'NativeScript' messages, so the other scripts keep their list positions.
hprop_dijkstra_guard_scripts_preserve_rpc_list_positions :: Property
hprop_dijkstra_guard_scripts_preserve_rpc_list_positions = H.propertyOnce $ do
  rawKeyHash <- H.nothingFail $ L.hashFromBytes (BS.replicate 28 0)
  rawScriptHash <- H.nothingFail $ L.hashFromBytes (BS.replicate 28 1)
  let keyGuard = L.RequireGuard (L.KeyHashObj (L.KeyHash rawKeyHash))
      scriptGuard = L.RequireGuard (L.ScriptHashObj (L.ScriptHash rawScriptHash))
      scripts :: [L.NativeScript L.DijkstraEra]
      scripts = [keyGuard, L.RequireTimeStart (L.SlotNo 42), scriptGuard]
      expected = [defMessage, defMessage & U5c.invalidBefore .~ 42, defMessage]
      encodeScript = ledgerNativeScriptToUtxoRpcNativeScript ShelleyBasedEraDijkstra
  encodeScript keyGuard === defMessage
  encodeScript scriptGuard === defMessage
  encodeScript (L.RequireAllOf $ fromList scripts) ^. U5c.scriptAll . U5c.items === expected
  encodeScript (L.RequireAnyOf $ fromList scripts) ^. U5c.scriptAny . U5c.items === expected
  encodeScript (L.RequireMOf 2 $ fromList scripts) ^. U5c.scriptNOfK . U5c.scripts === expected
  encodeScript (L.RequireMOf 2 $ fromList scripts) ^. U5c.scriptNOfK . U5c.k === 2

-- | A Dijkstra native script that isn't a guard script still converts via the
-- classic view patterns shared with earlier eras.
hprop_dijkstra_signature_script_sets_pubkey_hash :: Property
hprop_dijkstra_signature_script_sets_pubkey_hash = H.propertyOnce $ do
  rawHash <- H.nothingFail $ L.hashFromBytes (BS.replicate 28 0)
  let signatureScript = L.RequireSignature (L.KeyHash rawHash)
      result = ledgerNativeScriptToUtxoRpcNativeScript ShelleyBasedEraDijkstra signatureScript

  result ^. U5c.scriptPubkeyHash === L.hashToBytes rawHash

-- | Shelley native scripts have no time locks, so one fails to decode there and
-- decodes from Allegra on.
hprop_shelley_native_script_time_lock_is_rejected :: Property
hprop_shelley_native_script_time_lock_is_rejected = H.propertyOnce $ do
  let nativeScript = defMessage & U5c.scriptAll . U5c.items .~ [defMessage & U5c.invalidBefore .~ 42]
      script = defMessage & U5c.native .~ nativeScript
  H.assertWith script $ not . isDecodedIn ShelleyBasedEraShelley
  H.assertWith script $ isDecodedIn ShelleyBasedEraAllegra

-- | A Plutus script of a language the era does not support fails to decode
-- rather than being dropped.
hprop_plutus_script_language_the_era_lacks_is_rejected :: Property
hprop_plutus_script_language_the_era_lacks_is_rejected = H.propertyOnce $ do
  let plutusV1 = defMessage & U5c.plutusV1 .~ "\x41\x01"
      plutusV4 = defMessage & U5c.plutusV4 .~ "\x41\x01"
  H.assertWith plutusV1 $ not . isDecodedIn ShelleyBasedEraMary
  H.assertWith plutusV1 $ isDecodedIn ShelleyBasedEraAlonzo
  H.assertWith plutusV4 $ not . isDecodedIn ShelleyBasedEraConway
  H.assertWith plutusV4 $ isDecodedIn ShelleyBasedEraDijkstra

isDecodedIn :: ShelleyBasedEra era -> Proto U5c.Script -> Bool
isDecodedIn sbe = isRight . utxoRpcScriptToLedgerScript @_ @(Either SomeException) sbe
