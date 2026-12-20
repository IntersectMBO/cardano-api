{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}

-- | Transactions in the context of a consensus mode, and other types used in
-- the transaction submission protocol.
module Cardano.Api.Consensus.Internal.InMode
  ( -- * Transaction in a consensus mode
    TxInMode (..)
  , fromConsensusGenTx
  , fromConsensusLocalTxMonitorTx
  , toConsensusGenTx

    -- * Transaction id in a consensus mode
  , TxIdInMode (..)
  , toConsensusTxId

    -- * Transaction validation errors
  , TxValidationError (..)
  , TxValidationErrorInCardanoMode (..)
  , fromConsensusApplyTxErr
  )
where

import Cardano.Api.Consensus.Internal.Mode
import Cardano.Api.Era
import Cardano.Api.Internal.Orphans ()
import Cardano.Api.Pretty
import Cardano.Api.Tx.Internal.Body
import Cardano.Api.Tx.Internal.Sign

import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Shelley.API qualified as Ledger
import Cardano.Protocol.Crypto (StandardCrypto)
import Ouroboros.Consensus.Byron.Ledger qualified as Consensus
import Ouroboros.Consensus.Cardano.Block qualified as Consensus
import Ouroboros.Consensus.HardFork.Combinator qualified as Consensus
import Ouroboros.Consensus.HardFork.Combinator.AcrossEras (EraMismatch)
import Ouroboros.Consensus.Ledger.SupportsMempool qualified as Consensus
import Ouroboros.Consensus.Shelley.HFEras qualified as Consensus
import Ouroboros.Consensus.Shelley.Ledger qualified as Consensus
import Ouroboros.Consensus.TypeFamilyWrappers qualified as Consensus

import Data.Aeson (ToJSON (..), (.=))
import Data.Aeson qualified as Aeson
import Data.SOP.Strict (NS (S, Z))
import Data.Text qualified as Text
import GHC.Generics

-- ----------------------------------------------------------------------------
-- Transactions in the context of a consensus mode
--

-- | A 'Tx' in one of the eras supported by a given protocol mode.
--
-- For multi-era modes such as the 'CardanoMode' this type is a sum of the
-- different transaction types for all the eras. It is used in the
-- LocalTxSubmission protocol.
data TxInMode where
  -- | Shelley based transactions.
  TxInMode
    :: ShelleyBasedEra era
    -> Tx era
    -> TxInMode
  -- | Legacy Byron transactions and things we can
  -- post to the chain which are not actually transactions.
  -- This covers: update proposals, votes and delegation certs.
  TxInByronSpecial
    :: Consensus.GenTx Consensus.ByronBlock
    -> TxInMode

deriving instance Show TxInMode

fromConsensusGenTx
  :: ()
  => Consensus.CardanoBlock StandardCrypto ~ block
  => Consensus.GenTx block
  -> TxInMode
fromConsensusGenTx = \case
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (Z tx')) ->
    TxInByronSpecial tx'
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (Z tx'))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraShelley (ShelleyTx ShelleyBasedEraShelley shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (Z tx')))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraAllegra (ShelleyTx ShelleyBasedEraAllegra shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (Z tx'))))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraMary (ShelleyTx ShelleyBasedEraMary shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (Z tx')))))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraAlonzo (ShelleyTx ShelleyBasedEraAlonzo shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (Z tx'))))))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraBabbage (ShelleyTx ShelleyBasedEraBabbage shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (S (Z tx')))))))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraConway (ShelleyTx ShelleyBasedEraConway shelleyEraTx)
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (S (S (Z tx'))))))))) ->
    let Consensus.ShelleyTx _txid (Ledger.unwrapMempoolTx -> shelleyEraTx) = tx'
     in TxInMode ShelleyBasedEraDijkstra (ShelleyTx ShelleyBasedEraDijkstra shelleyEraTx)

-- | Convert a transaction served by the LocalTxMonitor mini protocol.
--
-- Before Dijkstra the node serves the submission form, which carries the
-- @is_valid@ flag from Alonzo on, and the transaction is converted exactly as
-- 'fromConsensusGenTx' does. CIP-0167 removes the flag from the submission
-- form, so from Dijkstra on the node serves the block form instead, which
-- carries its phase-2 verdict: the resulting 'Tx' keeps the @is_valid@ flag.
fromConsensusLocalTxMonitorTx
  :: ()
  => Consensus.CardanoBlock StandardCrypto ~ block
  => Consensus.LocalTxMonitorTx block
  -> TxInMode
fromConsensusLocalTxMonitorTx = \case
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (Z (Consensus.ByronLocalTxMonitorTx tx'))) ->
      TxInByronSpecial tx'
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (Z (Consensus.ShelleyLocalTxMonitorTx tx')))) ->
      TxInMode ShelleyBasedEraShelley (ShelleyTx ShelleyBasedEraShelley (Ledger.unwrapMempoolTx tx'))
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx'))))) ->
      TxInMode ShelleyBasedEraAllegra (ShelleyTx ShelleyBasedEraAllegra (Ledger.unwrapMempoolTx tx'))
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx')))))) ->
      TxInMode ShelleyBasedEraMary (ShelleyTx ShelleyBasedEraMary (Ledger.unwrapMempoolTx tx'))
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (S (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx'))))))) ->
      TxInMode ShelleyBasedEraAlonzo (ShelleyTx ShelleyBasedEraAlonzo (Ledger.unwrapMempoolTx tx'))
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (S (S (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx')))))))) ->
      TxInMode ShelleyBasedEraBabbage (ShelleyTx ShelleyBasedEraBabbage (Ledger.unwrapMempoolTx tx'))
  Consensus.HardForkLocalTxMonitorTx
    (Consensus.OneEraLocalTxMonitorTx (S (S (S (S (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx'))))))))) ->
      TxInMode ShelleyBasedEraConway (ShelleyTx ShelleyBasedEraConway (Ledger.unwrapMempoolTx tx'))
  -- Dijkstra: the block form, phase-2 flag included, no mempool wrapper.
  Consensus.HardForkLocalTxMonitorTx
    ( Consensus.OneEraLocalTxMonitorTx
        (S (S (S (S (S (S (S (Z (Consensus.ShelleyLocalTxMonitorTx tx')))))))))
      ) ->
      TxInMode ShelleyBasedEraDijkstra (ShelleyTx ShelleyBasedEraDijkstra tx')

toConsensusGenTx
  :: ()
  => Consensus.CardanoBlock StandardCrypto ~ block
  => TxInMode
  -> Consensus.GenTx block
toConsensusGenTx (TxInByronSpecial gtx) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (Z gtx))
toConsensusGenTx (TxInMode ShelleyBasedEraShelley (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (Z tx')))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraAllegra (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (Z tx'))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraMary (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (Z tx')))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraAlonzo (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (Z tx'))))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraBabbage (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (Z tx')))))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraConway (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (S (Z tx'))))))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)
toConsensusGenTx (TxInMode ShelleyBasedEraDijkstra (ShelleyTx _ tx)) =
  Consensus.HardForkGenTx (Consensus.OneEraGenTx (S (S (S (S (S (S (S (Z tx')))))))))
 where
  tx' = Consensus.mkShelleyTx (UnsafeMkMempoolTx tx)

-- ----------------------------------------------------------------------------
-- Transaction ids in the context of a consensus mode
--

-- | A 'TxId' in one of the eras supported by a given protocol mode.
--
-- For multi-era modes such as the 'CardanoMode' this type is a sum of the
-- different transaction types for all the eras. It is used in the
-- LocalTxMonitoring protocol.
--
-- TODO Rename to TxIdInEra
data TxIdInMode where
  TxIdInMode
    :: CardanoEra era
    -> TxId
    -> TxIdInMode

toConsensusTxId
  :: ()
  => Consensus.CardanoBlock StandardCrypto ~ block
  => TxIdInMode
  -> Consensus.TxId (Consensus.GenTx block)
toConsensusTxId (TxIdInMode ByronEra txid) =
  Consensus.HardForkGenTxId . Consensus.OneEraGenTxId . Z $ Consensus.WrapGenTxId txid'
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.ByronBlock)
  txid' = Consensus.ByronTxId $ toByronTxId txid
toConsensusTxId (TxIdInMode ShelleyEra txid) =
  Consensus.HardForkGenTxId (Consensus.OneEraGenTxId (S (Z (Consensus.WrapGenTxId txid'))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardShelleyBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode AllegraEra txid) =
  Consensus.HardForkGenTxId (Consensus.OneEraGenTxId (S (S (Z (Consensus.WrapGenTxId txid')))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardAllegraBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode MaryEra txid) =
  Consensus.HardForkGenTxId (Consensus.OneEraGenTxId (S (S (S (Z (Consensus.WrapGenTxId txid'))))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardMaryBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode AlonzoEra txid) =
  Consensus.HardForkGenTxId
    (Consensus.OneEraGenTxId (S (S (S (S (Z (Consensus.WrapGenTxId txid')))))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardAlonzoBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode BabbageEra txid) =
  Consensus.HardForkGenTxId
    (Consensus.OneEraGenTxId (S (S (S (S (S (Z (Consensus.WrapGenTxId txid'))))))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardBabbageBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode ConwayEra txid) =
  Consensus.HardForkGenTxId
    (Consensus.OneEraGenTxId (S (S (S (S (S (S (Z (Consensus.WrapGenTxId txid')))))))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardConwayBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid
toConsensusTxId (TxIdInMode DijkstraEra txid) =
  Consensus.HardForkGenTxId
    (Consensus.OneEraGenTxId (S (S (S (S (S (S (S (Z (Consensus.WrapGenTxId txid'))))))))))
 where
  txid' :: Consensus.TxId (Consensus.GenTx Consensus.StandardDijkstraBlock)
  txid' = Consensus.ShelleyTxId $ toShelleyTxId txid

-- ----------------------------------------------------------------------------
-- Transaction validation errors in the context of eras and consensus modes
--

-- | The transaction validations errors that can occur from trying to submit a
-- transaction to a local node. The errors are specific to an era.
data TxValidationError era where
  ByronTxValidationError
    :: Consensus.ApplyTxErr Consensus.ByronBlock
    -> TxValidationError era
  ShelleyTxValidationError
    :: ShelleyBasedEra era
    -> Consensus.ApplyTxErr (Consensus.ShelleyBlock (ConsensusProtocol era) (ShelleyLedgerEra era))
    -> TxValidationError era

deriving instance Generic (TxValidationError era)

instance Show (TxValidationError era) where
  showsPrec p = \case
    ByronTxValidationError err ->
      showParen
        (p >= 11)
        ( showString "ByronTxValidationError "
            . showsPrec 11 err
        )
    ShelleyTxValidationError sbe err ->
      shelleyBasedEraConstraints sbe $
        showParen
          (p >= 11)
          ( showString "ShelleyTxValidationError "
              . showString (show sbe)
              . showString " "
              . showsPrec 11 err
          )

instance ToJSON (TxValidationError era) where
  toJSON = \case
    ByronTxValidationError err ->
      Aeson.object
        [ "kind" .= Aeson.String "ByronTxValidationError"
        , "error" .= toJSON err
        ]
    ShelleyTxValidationError sbe err ->
      shelleyBasedEraConstraints sbe $
        Aeson.object
          [ "kind" .= Aeson.String "ShelleyTxValidationError"
          , "era" .= toJSON (Text.pack (show sbe))
          , "error" .= appTxErrToJson sbe err
          ]

appTxErrToJson
  :: ()
  => ShelleyBasedEra era
  -> Consensus.ApplyTxErr (Consensus.ShelleyBlock (ConsensusProtocol era) (ShelleyLedgerEra era))
  -> Aeson.Value
appTxErrToJson w e = shelleyBasedEraConstraints w $ toJSON e

-- | A 'TxValidationError' in one of the eras supported by a given protocol
-- mode.
--
-- This is used in the LocalStateQuery protocol.
data TxValidationErrorInCardanoMode where
  TxValidationErrorInCardanoMode
    :: ()
    => TxValidationError era
    -> TxValidationErrorInCardanoMode
  TxValidationEraMismatch
    :: ()
    => EraMismatch
    -> TxValidationErrorInCardanoMode

deriving instance Show TxValidationErrorInCardanoMode

instance ToJSON TxValidationErrorInCardanoMode where
  toJSON = \case
    TxValidationErrorInCardanoMode err ->
      Aeson.object
        [ "tag" .= Aeson.String "TxValidationErrorInCardanoMode"
        , "contents" .= toJSON err
        ]
    TxValidationEraMismatch err ->
      Aeson.object
        [ "tag" .= Aeson.String "TxValidationEraMismatch"
        , "contents" .= toJSON (textShow err)
        ]

fromConsensusApplyTxErr
  :: ()
  => Consensus.CardanoBlock StandardCrypto ~ block
  => Consensus.ApplyTxErr block
  -> TxValidationErrorInCardanoMode
fromConsensusApplyTxErr = \case
  Consensus.ApplyTxErrByron err ->
    TxValidationErrorInCardanoMode $ ByronTxValidationError err
  Consensus.ApplyTxErrShelley err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraShelley err
  Consensus.ApplyTxErrAllegra err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraAllegra err
  Consensus.ApplyTxErrMary err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraMary err
  Consensus.ApplyTxErrAlonzo err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraAlonzo err
  Consensus.ApplyTxErrBabbage err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraBabbage err
  Consensus.ApplyTxErrConway err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraConway err
  Consensus.ApplyTxErrDijkstra err ->
    TxValidationErrorInCardanoMode $ ShelleyTxValidationError ShelleyBasedEraDijkstra err
  Consensus.ApplyTxErrWrongEra err ->
    TxValidationEraMismatch err
