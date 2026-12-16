{-# LANGUAGE GADTs #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- | Hard-coded fixtures shared by the transaction balancing test modules.
module Test.Cardano.Api.Transaction.Fixtures
  ( loadPlutusWitness
  , mkUtxos
  , mkScriptAddress
  , mkKeyHashAddress
  , mkTxOutput
  , testSystemStart
  , mkCredential
  , mkTxIn
  , conwayPParams
  )
where

import Cardano.Api
import Cardano.Api.Ledger qualified as L
import Cardano.Api.Parser.Text qualified as P

import Cardano.Base.Bytes (byteArrayFromByteString)
import Cardano.Ledger.Alonzo.Core qualified as L
import Cardano.Ledger.Credential qualified as L

import Control.Exception.Safe (throwString)
import Control.Monad.Trans.Fail (errorFail)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as B
import Data.Maybe
import Data.Time (UTCTime (..), fromGregorian)
import GHC.Exts (IsList (..))
import GHC.Stack
import System.IO.Unsafe (unsafePerformIO)

import Test.Cardano.Api.Orphans ()
import Test.Cardano.Ledger.Mary.Arbitrary (mkAssetNamePartial)

import Hedgehog (MonadTest)
import Hedgehog qualified as H
import Hedgehog.Extras qualified as H

loadPlutusWitness
  :: HasCallStack
  => MonadFail m
  => MonadIO m
  => MonadTest m
  => ConwayEraOnwards era
  -> m (ScriptHash, ScriptWitness WitCtxMint era)
loadPlutusWitness ceo = do
  envelope <-
    H.leftFailM
      $ fmap (deserialiseFromJSON @TextEnvelope) . H.evalIO
      $ B.readFile "test/cardano-api-test/files/input/plutus/v3.alwaysTrue.json"
  ScriptInAnyLang (PlutusScriptLanguage PlutusScriptV3) s@(PlutusScript PlutusScriptV3 script) <-
    H.leftFail $ deserialiseFromTextEnvelopeAnyOf textEnvTypes envelope
  let scriptLangInEra = case ceo of
        ConwayEraOnwardsConway -> PlutusScriptV3InConway
        ConwayEraOnwardsDijkstra -> PlutusScriptV3InDijkstra
  pure
    ( hashScript s
    , PlutusScriptWitness
        scriptLangInEra
        PlutusScriptV3
        (PScript script)
        NoScriptDatumForMint
        (unsafeHashableScriptData (ScriptDataMap []))
        (ExecutionUnits 0 0)
    )

textEnvTypes :: [FromSomeType HasTextEnvelope ScriptInAnyLang]
textEnvTypes =
  [ FromSomeType
      (AsScript AsPlutusScriptV3)
      (ScriptInAnyLang (PlutusScriptLanguage PlutusScriptV3))
  ]

mkUtxos
  :: BabbageEraOnwards era
  -> Maybe L.ScriptHash
  -- ^ add an asset to the utxo if the script hash is provided
  -> UTxO era
mkUtxos beo mScriptHash = babbageEraOnwardsConstraints beo $ do
  let sbe = convert beo
  UTxO
    [
      ( mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      , TxOut
          ( AddressInEra
              (ShelleyAddressInEra sbe)
              ( ShelleyAddress
                  L.Testnet
                  (mkCredential "keyHash-ebe9de78a37f84cc819c0669791aa0474d4f0a764e54b9f90cfe2137")
                  L.StakeRefNull
              )
          )
          ( TxOutValueShelleyBased
              sbe
              ( L.MaryValue
                  (L.Coin 4_000_000)
                  ( L.MultiAsset $
                      fromList
                        [ (L.PolicyID scriptHash, [(mkAssetNamePartial (byteArrayFromByteString "eeee"), 1)])
                        | scriptHash <- maybeToList mScriptHash
                        ]
                  )
              )
          )
          TxOutDatumNone
          ReferenceScriptNone
      )
    ]

-- | Make an address from a script hash
mkScriptAddress :: ShelleyBasedEra era -> L.ScriptHash -> AddressInEra era
mkScriptAddress sbe scriptHash =
  AddressInEra
    (ShelleyAddressInEra sbe)
    ( ShelleyAddress
        L.Testnet
        (L.ScriptHashObj scriptHash)
        L.StakeRefNull
    )

-- | A hard-coded key-hash address, the payment address used by the
-- balancing tests.
mkKeyHashAddress :: ShelleyBasedEra era -> AddressInEra era
mkKeyHashAddress sbe =
  AddressInEra
    (ShelleyAddressInEra sbe)
    ( ShelleyAddress
        L.Testnet
        (mkCredential "keyHash-ebe9de78a37f84cc819c0669791aa0474d4f0a764e54b9f90cfe2137")
        L.StakeRefNull
    )

-- | Make a single txout with an optional asset
mkTxOutput
  :: BabbageEraOnwards era
  -> AddressInEra era
  -> L.Coin
  -- ^ output ADA
  -> Maybe L.ScriptHash
  -- ^ there will be an asset in the txout if provided
  -> [TxOut CtxTx era]
mkTxOutput beo address coin mScriptHash = babbageEraOnwardsConstraints beo $ do
  let sbe = convert beo
  [ TxOut
      address
      ( TxOutValueShelleyBased
          sbe
          ( L.MaryValue
              coin
              ( L.MultiAsset $
                  fromList
                    [ (L.PolicyID scriptHash, [(mkAssetNamePartial (byteArrayFromByteString "eeee"), 2)])
                    | scriptHash <- maybeToList mScriptHash
                    ]
              )
          )
      )
      TxOutDatumNone
      ReferenceScriptNone
    ]

-- | 2021-09-01T00:00:00Z, the system start used by the balancing tests.
testSystemStart :: SystemStart
testSystemStart = SystemStart $ UTCTime (fromGregorian 2021 9 1) 0

mkCredential :: HasCallStack => Text -> L.Credential k
mkCredential = errorFail @String . L.parseCredential

mkTxIn :: HasCallStack => Text -> TxIn
mkTxIn = either error id . P.runParser parseTxIn

-- | Conway protocol parameters, decoded once per test process.
conwayPParams :: L.PParams (ShelleyLedgerEra ConwayEra)
conwayPParams = unsafePerformIO $ do
  let path = "test/cardano-api-test/files/input/protocol-parameters/conway.json"
  Aeson.eitherDecodeFileStrict' path
    >>= either (throwString . (("Cannot decode " <> path <> ": ") <>)) pure
{-# NOINLINE conwayPParams #-}
