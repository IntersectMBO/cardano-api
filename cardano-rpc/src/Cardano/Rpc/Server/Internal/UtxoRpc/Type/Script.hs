{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Rpc.Server.Internal.UtxoRpc.Type.Script
  ( utxoRpcNativeScriptToLedger
  , utxoRpcScriptToLedgerScript
  , ledgerScriptToUtxoRpcScript
  , ledgerNativeScriptToUtxoRpcNativeScript
  )
where

import Cardano.Api.Block
import Cardano.Api.Era
import Cardano.Api.Error
import Cardano.Api.Ledger qualified as L
import Cardano.Api.Monad.Error ((?!))
import Cardano.Api.Plutus (removePlutusScriptDoubleEncoding)
import Cardano.Api.Serialise.Raw (SerialiseAsRawBytesError (..))
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as U5c
import Cardano.Rpc.Proto.Api.UtxoRpc.Query qualified as UtxoRpc

import Cardano.Base.Bytes (byteArrayToByteString)
import Cardano.Ledger.Allegra.Scripts qualified as L
import Cardano.Ledger.Alonzo.Scripts qualified as L
  ( AlonzoScript (NativeScript, PlutusScript)
  , mkBinaryPlutusScript
  , plutusScriptBinary
  )
import Cardano.Ledger.Api qualified as L (ShelleyEra)
import Cardano.Ledger.Core qualified as L (EraScript (..))
import Cardano.Ledger.Dijkstra.Scripts qualified as L
import Cardano.Ledger.Plutus.Language qualified as L (Language (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts qualified as L

import RIO

import Data.ProtoLens (defMessage)
import GHC.IsList (fromList)
import Network.GRPC.Spec

-- | Convert a UTxO RPC 'UtxoRpc.NativeScript' message to a ledger native script
-- of the given era. Fails on a malformed key hash, on a message with no variant
-- set, and on a time lock in the Shelley era, whose native scripts have none.
utxoRpcNativeScriptToLedger
  :: forall era m
   . HasCallStack
  => MonadThrow m
  => ShelleyBasedEra era
  -- ^ The era of the native script
  -> Proto UtxoRpc.NativeScript
  -- ^ The native script message
  -> m (L.NativeScript (ShelleyLedgerEra era))
utxoRpcNativeScriptToLedger sbe = case sbe of
  ShelleyBasedEraShelley -> decodeNativeScript noTimeLock noTimeLock
  ShelleyBasedEraAllegra -> allegraEraNativeScript
  ShelleyBasedEraMary -> allegraEraNativeScript
  ShelleyBasedEraAlonzo -> allegraEraNativeScript
  ShelleyBasedEraBabbage -> allegraEraNativeScript
  ShelleyBasedEraConway -> allegraEraNativeScript
  ShelleyBasedEraDijkstra -> allegraEraNativeScript
 where
  allegraEraNativeScript
    :: L.AllegraEraScript era'
    => Proto UtxoRpc.NativeScript
    -> m (L.NativeScript era')
  allegraEraNativeScript =
    decodeNativeScript (pure . L.RequireTimeExpire) (pure . L.RequireTimeStart)

  noTimeLock :: SlotNo -> m a
  noTimeLock _ =
    throwM . stringException $
      "Cannot decode UTxORPC NativeScript: " <> show sbe <> " has no time locks"

-- | Decode a native script message, building its time locks with the given
-- functions.
decodeNativeScript
  :: forall era m
   . HasCallStack
  => MonadThrow m
  => L.ShelleyEraScript era
  => (SlotNo -> m (L.NativeScript era))
  -- ^ Builds the time lock of an @invalid_hereafter@ slot
  -> (SlotNo -> m (L.NativeScript era))
  -- ^ Builds the time lock of an @invalid_before@ slot
  -> Proto UtxoRpc.NativeScript
  -- ^ The native script message
  -> m (L.NativeScript era)
decodeNativeScript mkTimeExpire mkTimeStart = go
 where
  go :: Proto UtxoRpc.NativeScript -> m (L.NativeScript era)
  go scriptRpc =
    fromMaybe (throwM . stringException $ "Cannot decode UTxORPC NativeScript") $
      (signature <$> scriptRpc ^. U5c.maybe'scriptPubkeyHash)
        <|> (mkTimeExpire . SlotNo <$> scriptRpc ^. U5c.maybe'invalidHereafter)
        <|> (mkTimeStart . SlotNo <$> scriptRpc ^. U5c.maybe'invalidBefore)
        <|> (allOf <$> scriptRpc ^. U5c.maybe'scriptAll)
        <|> (anyOf <$> scriptRpc ^. U5c.maybe'scriptAny)
        <|> (nOfK <$> scriptRpc ^. U5c.maybe'scriptNOfK)

  signature paymentKeyHash =
    fmap (L.RequireSignature . L.KeyHash) . liftEitherError $
      L.hashFromBytes paymentKeyHash
        ?! SerialiseAsRawBytesError "Unable to deserialise Hash PaymentKey"

  allOf scriptsRpc = L.RequireAllOf . fromList <$> mapM go (scriptsRpc ^. U5c.items)

  anyOf scriptsRpc = L.RequireAnyOf . fromList <$> mapM go (scriptsRpc ^. U5c.items)

  nOfK scriptsRpc =
    L.RequireMOf (fromIntegral $ scriptsRpc ^. U5c.k) . fromList <$> mapM go (scriptsRpc ^. U5c.scripts)

-- | Convert a UTxO RPC 'UtxoRpc.Script' message to a ledger script of the given
-- era. The empty message carries no script and gives 'L.SNothing'. Plutus script
-- bytes lose the outer layer of the old double CBOR encoding, if present. Fails
-- on a malformed native script and on a Plutus language the era does not support.
utxoRpcScriptToLedgerScript
  :: forall era m
   . HasCallStack
  => MonadThrow m
  => ShelleyBasedEra era
  -- ^ The era of the script
  -> Proto UtxoRpc.Script
  -- ^ The script message
  -> m (L.StrictMaybe (L.Script (ShelleyLedgerEra era)))
utxoRpcScriptToLedgerScript sbe protoScript =
  fromMaybe (pure L.SNothing) $
    (nativeScript <$> protoScript ^. U5c.maybe'native)
      <|> (fmap L.SJust . plutusScript L.PlutusV1 <$> protoScript ^. U5c.maybe'plutusV1)
      <|> (fmap L.SJust . plutusScript L.PlutusV2 <$> protoScript ^. U5c.maybe'plutusV2)
      <|> (fmap L.SJust . plutusScript L.PlutusV3 <$> protoScript ^. U5c.maybe'plutusV3)
      <|> (fmap L.SJust . plutusScript L.PlutusV4 <$> protoScript ^. U5c.maybe'plutusV4)
 where
  nativeScript :: Proto UtxoRpc.NativeScript -> m (L.StrictMaybe (L.Script (ShelleyLedgerEra era)))
  nativeScript script =
    shelleyBasedEraConstraints sbe $
      L.SJust . L.fromNativeScript <$> utxoRpcNativeScriptToLedger sbe script

  plutusScript :: L.Language -> ByteString -> m (L.Script (ShelleyLedgerEra era))
  plutusScript language bytes = case sbe of
    ShelleyBasedEraShelley -> noPlutusScripts
    ShelleyBasedEraAllegra -> noPlutusScripts
    ShelleyBasedEraMary -> noPlutusScripts
    ShelleyBasedEraAlonzo -> alonzoEraPlutusScript
    ShelleyBasedEraBabbage -> alonzoEraPlutusScript
    ShelleyBasedEraConway -> alonzoEraPlutusScript
    ShelleyBasedEraDijkstra -> alonzoEraPlutusScript
   where
    binary = L.PlutusBinary . SBS.toShort . removePlutusScriptDoubleEncoding $ fromStrictBytes bytes

    alonzoEraPlutusScript :: L.AlonzoEraScript era' => m (L.Script era')
    alonzoEraPlutusScript =
      either throwM (pure . L.fromPlutusScript) $
        L.mkBinaryPlutusScript language binary
          ?! stringException
            ("Cannot decode UTxORPC Script: " <> show sbe <> " does not support " <> show language)

    noPlutusScripts :: m a
    noPlutusScripts =
      throwM . stringException $
        "Cannot decode UTxORPC Script: " <> show sbe <> " has no Plutus scripts"

-- | Convert a ledger script to the UTxO RPC 'UtxoRpc.Script' message,
-- dispatching native scripts to the 'UtxoRpc.NativeScript' oneof field and
-- plutus scripts to the field of their language version.
ledgerScriptToUtxoRpcScript
  :: ShelleyBasedEra era
  -> L.Script (ShelleyLedgerEra era)
  -> Proto UtxoRpc.Script
ledgerScriptToUtxoRpcScript sbe script = case sbe of
  ShelleyBasedEraShelley ->
    defMessage & U5c.native .~ ledgerNativeScriptToUtxoRpcNativeScript sbe script
  ShelleyBasedEraAllegra ->
    defMessage & U5c.native .~ ledgerNativeScriptToUtxoRpcNativeScript sbe script
  ShelleyBasedEraMary ->
    defMessage & U5c.native .~ ledgerNativeScriptToUtxoRpcNativeScript sbe script
  ShelleyBasedEraAlonzo -> alonzoScriptToUtxoRpcScript sbe script
  ShelleyBasedEraBabbage -> alonzoScriptToUtxoRpcScript sbe script
  ShelleyBasedEraConway -> alonzoScriptToUtxoRpcScript sbe script
  ShelleyBasedEraDijkstra -> alonzoScriptToUtxoRpcScript sbe script

alonzoScriptToUtxoRpcScript
  :: L.AlonzoEraScript (ShelleyLedgerEra era)
  => ShelleyBasedEra era
  -> L.AlonzoScript (ShelleyLedgerEra era)
  -> Proto UtxoRpc.Script
alonzoScriptToUtxoRpcScript sbe = \case
  L.NativeScript nativeScript ->
    defMessage & U5c.native .~ ledgerNativeScriptToUtxoRpcNativeScript sbe nativeScript
  L.PlutusScript plutusScript -> plutusScriptToUtxoRpcScript plutusScript

-- | Convert a ledger Plutus script to the UTxO RPC 'UtxoRpc.Script' message,
-- dispatching on the Plutus language version to select the corresponding oneof
-- field. This is a pure projection of the script bytes: no CBOR decoding involved.
plutusScriptToUtxoRpcScript :: L.AlonzoEraScript era => L.PlutusScript era -> Proto UtxoRpc.Script
plutusScriptToUtxoRpcScript plutusScript = do
  let bytes = byteArrayToByteString . L.unPlutusBinary $ L.plutusScriptBinary plutusScript
  case L.plutusScriptLanguage plutusScript of
    L.PlutusV1 -> defMessage & U5c.plutusV1 .~ bytes
    L.PlutusV2 -> defMessage & U5c.plutusV2 .~ bytes
    L.PlutusV3 -> defMessage & U5c.plutusV3 .~ bytes
    L.PlutusV4 -> defMessage & U5c.plutusV4 .~ bytes

-- | Convert a ledger native script directly to the UTxO RPC 'UtxoRpc.NativeScript'
-- message.
--
-- Each group of eras has its own concrete native script type: 'MultiSig' at
-- Shelley, 'Timelock' from Allegra up to Conway (all sharing the same six view
-- patterns), and Dijkstra's own type, which additionally supports a guard script.
ledgerNativeScriptToUtxoRpcNativeScript
  :: ShelleyBasedEra era
  -> L.NativeScript (ShelleyLedgerEra era)
  -> Proto UtxoRpc.NativeScript
ledgerNativeScriptToUtxoRpcNativeScript sbe nativeScript = case sbe of
  ShelleyBasedEraShelley -> shelleyMultiSigToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraAllegra -> allegraEraScriptToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraMary -> allegraEraScriptToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraAlonzo -> allegraEraScriptToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraBabbage -> allegraEraScriptToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraConway -> allegraEraScriptToUtxoRpcNativeScript nativeScript
  ShelleyBasedEraDijkstra -> dijkstraNativeScriptToUtxoRpcNativeScript nativeScript

-- | Shelley's 'MultiSig' has only these four constructors, and ledger declares a
-- 'COMPLETE' pragma for exactly this set at 'L.ShelleyEra'. GHC 9.12.4 does not
-- resolve that pragma here in practice (verified directly: the same match without
-- a wildcard triggers @-Wincomplete-patterns@, apparently because the pragma is
-- keyed to the type family application 'L.NativeScript' 'L.ShelleyEra' rather than
-- its reduction), so a defensive wildcard is required.
shelleyMultiSigToUtxoRpcNativeScript :: L.NativeScript L.ShelleyEra -> Proto UtxoRpc.NativeScript
shelleyMultiSigToUtxoRpcNativeScript = \case
  L.RequireSignature keyHash ->
    defMessage & U5c.scriptPubkeyHash .~ L.hashToBytes (L.unKeyHash keyHash)
  L.RequireAllOf scripts ->
    defMessage & U5c.scriptAll . U5c.items .~ map shelleyMultiSigToUtxoRpcNativeScript (toList scripts)
  L.RequireAnyOf scripts ->
    defMessage & U5c.scriptAny . U5c.items .~ map shelleyMultiSigToUtxoRpcNativeScript (toList scripts)
  L.RequireMOf k scripts -> do
    let nScriptsOf =
          defMessage
            & U5c.k .~ fromIntegral k
            & U5c.scripts .~ map shelleyMultiSigToUtxoRpcNativeScript (toList scripts)
    defMessage & U5c.scriptNOfK .~ nScriptsOf
  _ ->
    error
      "shelleyMultiSigToUtxoRpcNativeScript: impossible - every ShelleyEra MultiSig \
      \constructor is matched above"

-- | Shared body for the Allegra, Mary, Alonzo, Babbage and Conway native script
-- representations, all of which are 'Timelock' under the hood. The view patterns
-- have no 'COMPLETE' pragma at this polymorphic use (only at each concrete era), so
-- the wildcard below is unreachable in practice but required by the compiler.
allegraEraScriptToUtxoRpcNativeScript
  :: L.AllegraEraScript era'
  => L.NativeScript era'
  -> Proto UtxoRpc.NativeScript
allegraEraScriptToUtxoRpcNativeScript = \case
  L.RequireSignature keyHash ->
    defMessage & U5c.scriptPubkeyHash .~ L.hashToBytes (L.unKeyHash keyHash)
  L.RequireAllOf scripts ->
    defMessage & U5c.scriptAll . U5c.items .~ map allegraEraScriptToUtxoRpcNativeScript (toList scripts)
  L.RequireAnyOf scripts ->
    defMessage & U5c.scriptAny . U5c.items .~ map allegraEraScriptToUtxoRpcNativeScript (toList scripts)
  L.RequireMOf k scripts -> do
    let nScriptsOf =
          defMessage
            & U5c.k .~ fromIntegral k
            & U5c.scripts .~ map allegraEraScriptToUtxoRpcNativeScript (toList scripts)
    defMessage & U5c.scriptNOfK .~ nScriptsOf
  L.RequireTimeExpire (SlotNo slotNo) ->
    defMessage & U5c.invalidHereafter .~ slotNo
  L.RequireTimeStart (SlotNo slotNo) ->
    defMessage & U5c.invalidBefore .~ slotNo
  _ ->
    error
      "allegraEraScriptToUtxoRpcNativeScript: impossible - every AllegraEraScript \
      \NativeScript constructor is matched above"

-- | Dijkstra's native script type has its own seven constructors: the six classic
-- ones plus a guard script. Upstream ships no 'COMPLETE' pragma for this set
-- (tracked as an upstream nit), so a wildcard is required even though it is
-- unreachable.
dijkstraNativeScriptToUtxoRpcNativeScript
  :: L.DijkstraEraScript era'
  => L.NativeScript era'
  -> Proto UtxoRpc.NativeScript
dijkstraNativeScriptToUtxoRpcNativeScript = \case
  L.RequireSignature keyHash ->
    defMessage & U5c.scriptPubkeyHash .~ L.hashToBytes (L.unKeyHash keyHash)
  L.RequireAllOf scripts ->
    defMessage
      & U5c.scriptAll . U5c.items .~ map dijkstraNativeScriptToUtxoRpcNativeScript (toList scripts)
  L.RequireAnyOf scripts ->
    defMessage
      & U5c.scriptAny . U5c.items .~ map dijkstraNativeScriptToUtxoRpcNativeScript (toList scripts)
  L.RequireMOf k scripts -> do
    let nScriptsOf =
          defMessage
            & U5c.k .~ fromIntegral k
            & U5c.scripts .~ map dijkstraNativeScriptToUtxoRpcNativeScript (toList scripts)
    defMessage & U5c.scriptNOfK .~ nScriptsOf
  L.RequireTimeExpire (SlotNo slotNo) ->
    defMessage & U5c.invalidHereafter .~ slotNo
  L.RequireTimeStart (SlotNo slotNo) ->
    defMessage & U5c.invalidBefore .~ slotNo
  L.RequireGuard _credential ->
    -- utxorpc has no guard-script variant yet (tracked as
    -- https://github.com/IntersectMBO/cardano-api/issues/1263); emit the empty
    -- message rather than omitting the script, to keep script-list positions stable.
    defMessage
  _ ->
    error
      "dijkstraNativeScriptToUtxoRpcNativeScript: impossible - every DijkstraEraScript \
      \NativeScript constructor is matched above"
