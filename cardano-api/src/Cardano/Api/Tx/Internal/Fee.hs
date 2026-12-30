{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- | Calculating fees.
module Cardano.Api.Tx.Internal.Fee
  ( -- * Contents

    -- ** Transaction fees
    evaluateTransactionFee
  , calculateMinTxFee
  , estimateTransactionKeyWitnessCount

    -- ** Script execution units
  , evaluateTransactionExecutionUnits
  , evaluateTransactionExecutionUnitsShelley
  , ScriptExecutionError (..)

    -- ** Transaction balance
  , evaluateTransactionBalance

    -- ** Automated transaction building
  , estimateBalancedTxBody
  , estimateOrCalculateBalancedTxBody
  , makeTransactionBodyAutoBalance
  , calcReturnAndTotalCollateral
  , CollateralError (..)
  , AutoBalanceError (..)
  , BalancedTxBody (..)
  , FeeEstimationMode (..)
  , RequiredShelleyKeyWitnesses (..)
  , RequiredByronKeyWitnesses (..)
  , TotalReferenceScriptsSize (..)
  , TxBodyErrorAutoBalance (..)
  , TxFeeEstimationError (..)

    -- ** Minimum UTxO calculation
  , calculateMinimumUTxO

    -- ** Internal helpers
  , EvalTxExecutionUnitsLog
  , ResolvablePointers (..)
  , evaluateLedgerTransactionExecutionUnits
  , calculateMinLedgerTxFee
  , nativeScriptKeyWitnessCount
  , registeredPoolIds
  , substituteExecutionUnits
  , handleExUnitsErrors
  )
where

import Cardano.Api.Address
import Cardano.Api.Certificate.Internal
import Cardano.Api.Era.Internal.Core
import Cardano.Api.Era.Internal.Eon.AlonzoEraOnwards
import Cardano.Api.Era.Internal.Eon.BabbageEraOnwards
import Cardano.Api.Era.Internal.Eon.Convert
import Cardano.Api.Era.Internal.Eon.ConwayEraOnwards
import Cardano.Api.Era.Internal.Eon.MaryEraOnwards
import Cardano.Api.Era.Internal.Eon.ShelleyBasedEra
import Cardano.Api.Era.Internal.Feature
import Cardano.Api.Error
import Cardano.Api.Experimental.Era (obtainCommonConstraints)
import Cardano.Api.Experimental.Tx.Internal.Certificate qualified as Exp
import Cardano.Api.Ledger.Internal.Reexport qualified as L
import Cardano.Api.Plutus
import Cardano.Api.Pretty
import Cardano.Api.ProtocolParameters
import Cardano.Api.Query.Internal.Type.QueryInMode
import Cardano.Api.Tx.Internal.Body
import Cardano.Api.Tx.Internal.Body.Lens qualified as A
import Cardano.Api.Tx.Internal.Sign
import Cardano.Api.UTxO (UTxO (..))
import Cardano.Api.Value.Internal

import Cardano.Base.Bytes (byteArrayToShortByteString)
import Cardano.Ledger.Alonzo.Core qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.Context qualified as Plutus
import Cardano.Ledger.Alonzo.Scripts qualified as Alonzo
import Cardano.Ledger.Api qualified as L
import Cardano.Ledger.Coin qualified as L
import Cardano.Ledger.Conway.Governance qualified as L
import Cardano.Ledger.Credential as Ledger (Credential, credKeyHashWitness)
import Cardano.Ledger.Dijkstra.TxBody qualified as Dijkstra
import Cardano.Ledger.Keys (asWitness)
import Cardano.Ledger.Plutus.Language qualified as Plutus
import Cardano.Ledger.State qualified as L (EraUTxO (..), ScriptsProvided (..))

import Control.Monad (unless, when)
import Data.Bifunctor (bimap, first, second)
import Data.Bitraversable (bitraverse)
import Data.ByteString.Short (ShortByteString)
import Data.Function ((&))
import Data.List (sortBy)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.OSet.Strict qualified as OSet
import Data.Ord (Down (Down), comparing)
import Data.Ratio
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Exts (IsList (..))
import GHC.Stack
import Lens.Micro ((.~), (^.))
import Prettyprinter (punctuate)

-- | Type synonym for logs returned by the ledger's @evalTxExUnitsWithLogs@ function.
-- for scripts in transactions.
type EvalTxExecutionUnitsLog = [Text]

data AutoBalanceError era
  = AutoBalanceEstimationError (TxFeeEstimationError era)
  | AutoBalanceCalculationError (TxBodyErrorAutoBalance era)
  deriving Show

instance Error (AutoBalanceError era) where
  prettyError = \case
    AutoBalanceEstimationError e -> prettyError e
    AutoBalanceCalculationError e -> prettyError e

estimateOrCalculateBalancedTxBody
  :: HasCallStack
  => ShelleyBasedEra era
  -> FeeEstimationMode era
  -- ^ If pool owners sign a Dijkstra update that changes only the BLS key, include them in
  -- the witness count given here: the ledger does not require them, so the fee does not cover them.
  -> L.PParams (ShelleyLedgerEra era)
  -> TxBodyContent BuildTx era
  -> L.PState (ShelleyLedgerEra era)
  -- ^ Current and pending parameters for pools registered or updated by the transaction.
  -> Map StakeCredential L.Coin
  -> AddressInEra era
  -> Either (AutoBalanceError era) (BalancedTxBody era)
estimateOrCalculateBalancedTxBody era feeEstMode pparams txBodyContent poolState stakeDelegDeposits changeAddr =
  case feeEstMode of
    CalculateWithSpendableUTxO utxo systemstart ledgerEpochInfo mOverride ->
      first AutoBalanceCalculationError $
        makeTransactionBodyAutoBalance
          era
          systemstart
          ledgerEpochInfo
          (LedgerProtocolParameters pparams)
          poolState
          stakeDelegDeposits
          utxo
          txBodyContent
          changeAddr
          mOverride
    EstimateWithoutSpendableUTxO
      totalPotentialCollateral
      totalUTxOValue
      exUnitsMap
      (RequiredShelleyKeyWitnesses numKeyWits)
      (RequiredByronKeyWitnesses numByronWits)
      (TotalReferenceScriptsSize totalRefScriptsSize) ->
        forShelleyBasedEraInEon
          era
          (Left $ AutoBalanceEstimationError TxFeeEstimationOnlyMaryOnwardsSupportedError)
          ( \w ->
              first AutoBalanceEstimationError $
                estimateBalancedTxBody
                  w
                  txBodyContent
                  pparams
                  (registeredPoolIds poolState)
                  stakeDelegDeposits
                  exUnitsMap
                  totalPotentialCollateral
                  numKeyWits
                  numByronWits
                  totalRefScriptsSize
                  changeAddr
                  totalUTxOValue
          )

data TxFeeEstimationError era
  = TxFeeEstimationScriptExecutionError (TxBodyErrorAutoBalance era)
  | TxFeeEstimationBalanceError (TxBodyErrorAutoBalance era)
  | TxFeeEstimationxBodyError TxBodyError
  | TxFeeEstimationFinalConstructionError TxBodyError
  | TxFeeEstimationOnlyMaryOnwardsSupportedError
  deriving Show

instance Error (TxFeeEstimationError era) where
  prettyError = \case
    TxFeeEstimationScriptExecutionError e -> prettyError e
    TxFeeEstimationBalanceError e -> prettyError e
    TxFeeEstimationxBodyError e -> prettyError e
    TxFeeEstimationFinalConstructionError e -> prettyError e
    TxFeeEstimationOnlyMaryOnwardsSupportedError ->
      "Only mary era onwards supported."

-- | Use when you do not have access to the UTxOs you intend to spend
estimateBalancedTxBody
  :: forall era
   . HasCallStack
  => MaryEraOnwards era
  -> TxBodyContent BuildTx era
  -> L.PParams (ShelleyLedgerEra era)
  -> Set PoolId
  -- ^ The set of registered stake pools, being
  --   unregistered in this transaction.
  -> Map StakeCredential L.Coin
  -- ^ A map of all deposits for stake credentials that are being
  --   unregistered in this transaction.
  -> Map ScriptWitnessIndex ExecutionUnits
  -- ^ Plutus script execution units.
  -> Coin
  -- ^ Total potential collateral amount. The content of the collateral
  --   inputs is not visible to this function, so they are assumed to
  --   contain no native tokens. To use collateral inputs that carry
  --   native tokens, provide 'txReturnCollateral' and 'txTotalCollateral'
  --   explicitly.
  -> Int
  -- ^ The number of key witnesses to be added to the transaction.
  -> Int
  -- ^ The number of Byron key witnesses to be added to the transaction.
  -> Int
  -- ^ The size of all reference scripts in bytes.
  -> AddressInEra era
  -- ^ Change address.
  -> Value
  -- ^ Total value of the UTxOs being spent, including native assets.
  -> Either (TxFeeEstimationError era) (BalancedTxBody era)
estimateBalancedTxBody
  w
  txbodycontent
  pparams
  poolids
  stakeDelegDeposits
  exUnitsMap
  totalPotentialCollateral
  intendedKeyWits
  byronwits
  sizeOfAllReferenceScripts
  changeaddr
  totalUTxOValue = do
    let sbe = convert w
    -- The ledger requires collateral only for transactions that run Plutus
    -- scripts, so collateral inputs on a transaction without them are an
    -- error: the ledger would ignore them, but they would cost fees and
    -- require the collateral UTxOs to stay unspent.
    first (TxFeeEstimationBalanceError . TxBodyErrorCollateral) $
      checkCollateralOnlyWithPlutusScripts sbe txbodycontent

    -- Step 1. Substitute those execution units into the tx
    txbodycontent1 <-
      maryEraOnwardsConstraints w
        $ first TxFeeEstimationScriptExecutionError
        $ substituteExecutionUnits exUnitsMap txbodycontent

    -- Step 2. We need to calculate the current balance of the tx. The user
    -- must at least provide the total value of the UTxOs they intend to spend
    -- for us to calulate the balance. NB: We must:
    --  1. Subtract certificate and proposal deposits
    -- from the total available Ada value!
    -- Page 24 Shelley ledger spec
    let certificates = convCertificates sbe $ txCertificates txbodycontent1

        proposalProcedures :: OSet.OSet (L.ProposalProcedure (ShelleyLedgerEra era))
        proposalProcedures =
          maryEraOnwardsConstraints w $
            maybe mempty (convProposalProcedures . unFeatured) (txProposalProcedures txbodycontent1)

        totalDeposits :: L.Coin
        totalDeposits =
          -- Because we do not have access to the ledger state and to reduce the complexity of this function's
          -- type signature, we assume the user is trying to register a stake pool that has not been
          -- registered before and has not included duplicate stake pool registration certificates.
          let assumeStakePoolHasNotBeenRegistered = const False
           in sum
                [ maryEraOnwardsConstraints w $
                    L.getTotalDepositsTxCerts pparams assumeStakePoolHasNotBeenRegistered certificates
                , maryEraOnwardsConstraints w
                    $ mconcat
                    $ map (^. L.pProcDepositL)
                    $ toList proposalProcedures
                ]

        availableUTxOValue =
          mconcat
            [ totalUTxOValue
            , negateValue (lovelaceToValue totalDeposits)
            ]

    -- Deposits larger than the declared ADA make the fake input negative; the ledger rejects
    -- negative coins when compacting outputs.
    let availableAda = selectLovelace availableUTxOValue
    when (availableAda < 0) . Left . TxFeeEstimationBalanceError $
      TxBodyErrorBalanceNegative availableAda mempty

    let partialChange = toLedgerValue w $ calculatePartialChangeValue sbe availableUTxOValue txbodycontent1

    -- Check the asset balance before building the change output: the ledger compacts
    -- outputs eagerly and errors on negative quantities.
    let L.MaryValue partialCoin partialMultiAsset =
          maryEraOnwardsConstraints w partialChange :: L.MaryValue
    unless (L.pointwise (>=) (L.MaryValue (L.Coin 0) partialMultiAsset) mempty)
      $ Left . TxFeeEstimationBalanceError
      $ TxBodyErrorBalanceNegative partialCoin partialMultiAsset

    let maxLovelaceChange = L.Coin (2 ^ (64 :: Integer)) - 1
        changeWithMaxLovelace = partialChange & A.adaAssetL sbe .~ maxLovelaceChange
        changeTxOut =
          forShelleyBasedEraInEon
            sbe
            (lovelaceToTxOutValue sbe maxLovelaceChange)
            (\w' -> maryEraOnwardsConstraints w' $ TxOutValueShelleyBased sbe changeWithMaxLovelace)

    let (dummyCollRet, dummyTotColl) = maybeDummyTotalCollAndCollReturnOutput sbe txbodycontent changeaddr

    -- Step 3. Create a tx body with out max lovelace fee. This is strictly for
    -- calculating our fee with evaluateTransactionFee.
    let maxLovelaceFee = L.Coin (2 ^ (32 :: Integer) - 1)
    txbody1ForFeeEstimateOnly <-
      first TxFeeEstimationxBodyError $ -- TODO: impossible to fail now
        createTransactionBody
          sbe
          txbodycontent1
            { txFee = TxFeeExplicit sbe maxLovelaceFee
            , txOuts =
                TxOut changeaddr changeTxOut TxOutDatumNone ReferenceScriptNone
                  : txOuts txbodycontent
            , txReturnCollateral = dummyCollRet
            , txTotalCollateral = dummyTotColl
            }
    let fee =
          evaluateTransactionFee
            sbe
            pparams
            txbody1ForFeeEstimateOnly
            (fromIntegral intendedKeyWits)
            (fromIntegral byronwits)
            sizeOfAllReferenceScripts

    -- Step 4. We use the fee to calculate the required collateral
    (retColl, reqCol) <-
      forEraInEon
        (convert sbe)
        (pure (TxReturnCollateralNone, TxTotalCollateralNone))
        ( \w' ->
            babbageEraOnwardsConstraints w'
              $ first (TxFeeEstimationBalanceError . TxBodyErrorCollateral)
              $ calcReturnAndTotalCollateral
                w'
                fee
                pparams
                (txInsCollateral txbodycontent)
                (txReturnCollateral txbodycontent)
                (txTotalCollateral txbodycontent)
                changeaddr
                (A.mkAdaValue sbe totalPotentialCollateral)
        )

    -- Step 5. Now we can calculate the balance of the tx. What matter here are:
    --  1. The original outputs
    --  2. Tx fee
    --  3. Return and total collateral
    txbody2 <-
      first TxFeeEstimationxBodyError $ -- TODO: impossible to fail now
        createTransactionBody
          sbe
          txbodycontent1
            { txFee = TxFeeExplicit sbe fee
            , txReturnCollateral = retColl
            , txTotalCollateral = reqCol
            }

    let fakeUTxO = createFakeUTxO sbe changeaddr txbodycontent1 availableUTxOValue
        balance =
          evaluateTransactionBalance sbe pparams poolids stakeDelegDeposits fakeUTxO txbody2
        balanceTxOut = TxOut changeaddr balance TxOutDatumNone ReferenceScriptNone

    -- Step 6. Check all txouts have the min required UTxO value
    first (TxFeeEstimationBalanceError . uncurry TxBodyErrorMinUTxONotMet)
      . mapM_ (checkMinUTxOValue sbe pparams)
      $ txOuts txbodycontent1

    -- check if the balance is positive or negative
    -- in one case we can produce change, in the other the inputs are insufficient
    finalTxOuts <-
      first TxFeeEstimationBalanceError $
        checkAndIncludeChange sbe pparams balanceTxOut (txOuts txbodycontent1)

    -- Step 7.

    -- Create the txbody with the final fee and change output. This should work
    -- provided that the fee and change are less than 2^32-1, and so will
    -- fit within the encoding size we picked above when calculating the fee.
    -- Yes this could be an over-estimate by a few bytes if the fee or change
    -- would fit within 2^16-1. That's a possible optimisation.
    let finalTxBodyContent =
          txbodycontent1
            { txFee = TxFeeExplicit sbe fee
            , txOuts = finalTxOuts
            , txReturnCollateral = retColl
            , txTotalCollateral = reqCol
            }
    txbody3 <-
      first TxFeeEstimationFinalConstructionError $ -- TODO: impossible to fail now. We need to implement a function
      -- that simply creates a transaction body because we have already
      -- validated the transaction body earlier within makeTransactionBodyAutoBalance
        createTransactionBody sbe finalTxBodyContent
    return
      ( BalancedTxBody
          finalTxBodyContent
          txbody3
          balanceTxOut
          fee
      )

--- ----------------------------------------------------------------------------
--- Transaction fees
---

-- | Transaction fees can be computed for a proposed transaction based on the
-- expected number of key witnesses (i.e. signatures).
--
-- When possible, use 'calculateMinTxFee', as it provides a more accurate
-- estimate:
evaluateTransactionFee
  :: forall era
   . ()
  => ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxBody era
  -> Word
  -- ^ The number of Shelley key witnesses
  -> Word
  -- ^ The number of Byron key witnesses
  -> Int
  -- ^ Reference script size in bytes
  -> L.Coin
evaluateTransactionFee sbe pp txbody keywitcount byronwitcount refScriptsSize =
  shelleyBasedEraConstraints sbe $
    case makeSignedTransaction' (toCardanoEra sbe) [] txbody of
      ShelleyTx _ tx ->
        L.estimateMinFeeTx pp tx (fromIntegral keywitcount) (fromIntegral byronwitcount) refScriptsSize

-- | Estimate the minimum transaction fee by analyzing the transaction structure
-- and determining the required number and type of key witnesses.
--
-- It requires access to the relevant portion of the UTXO set to look up any
-- transaction inputs (txins) included in the transaction. However, it cannot
-- reliably determine the number of witnesses required for native scripts.
--
-- Therefore, the number of witnesses needed for native scripts must be provided
-- as an additional argument.
calculateMinTxFee
  :: forall era
   . ()
  => ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> UTxO era
  -> L.PState (ShelleyLedgerEra era)
  -- ^ Current and pending pool parameters used to determine which owners must sign.
  -- A Dijkstra BLS-only update needs no owner signatures. Add any made anyway to the count below.
  -> TxBody era
  -> Word
  -- ^ Key witnesses to charge on top of those 'L.calcMinFeeTx' already counts from the
  -- transaction, UTxO and pool state, such as native script signatures.
  -> L.Coin
calculateMinTxFee sbe pp utxo poolState txbody keywitcount =
  shelleyBasedEraConstraints sbe $
    case makeSignedTransaction' (toCardanoEra sbe) [] txbody of
      ShelleyTx _ tx ->
        calculateMinLedgerTxFee sbe (toLedgerUTxO sbe utxo) pp poolState tx (fromIntegral keywitcount)

-- | Minimum fee of a ledger transaction, counting the key witnesses the ledger requires.
-- In a phase-2 valid Dijkstra transaction, top-level witnesses are checked against the
-- pool state after the pool registrations of the sub-transactions.
-- A phase-2 invalid Dijkstra transaction needs no owner signatures, but may still be charged for
-- them.
calculateMinLedgerTxFee
  :: forall era
   . ShelleyBasedEra era
  -- ^ Era of the transaction.
  -> L.UTxO (ShelleyLedgerEra era)
  -- ^ Outputs spent or referenced by the transaction.
  -> L.PParams (ShelleyLedgerEra era)
  -- ^ Protocol parameters.
  -> L.PState (ShelleyLedgerEra era)
  -- ^ Current and pending pool parameters before the transaction.
  -> L.Tx L.TopTx (ShelleyLedgerEra era)
  -- ^ Transaction to price.
  -> Int
  -- ^ Key witnesses added to those the ledger counts.
  -> L.Coin
calculateMinLedgerTxFee sbe utxo pp poolState tx extraWitnesses =
  shelleyBasedEraConstraints sbe $
    L.calcMinFeeTx utxo pp witnessPoolState tx extraWitnesses
 where
  -- Dijkstra checks top-level witnesses after applying valid sub-transactions.
  -- Deposit calculations still use the original pool state.
  witnessPoolState :: L.PState (ShelleyLedgerEra era)
  witnessPoolState = case sbe of
    ShelleyBasedEraShelley -> poolState
    ShelleyBasedEraAllegra -> poolState
    ShelleyBasedEraMary -> poolState
    ShelleyBasedEraAlonzo -> poolState
    ShelleyBasedEraBabbage -> poolState
    ShelleyBasedEraConway -> poolState
    ShelleyBasedEraDijkstra
      | tx ^. L.isPhase2ValidTxL == L.Phase2Valid ->
          List.foldl'
            registerPool
            poolState
            [ params
            | subTx <- toList $ tx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL
            , L.RegPoolTxCert params <- toList $ subTx ^. L.bodyTxL . L.certsTxBodyL
            ]
      | otherwise -> poolState

  -- As the ledger's POOL rule: a new pool enters 'psStakePools', an update waits in
  -- 'psFutureStakePoolParams'. Dijkstra compares a top-level update with the latest of these
  -- to decide if owners must sign.
  registerPool :: L.PState ledgerEra -> L.StakePoolParams ledgerEra -> L.PState ledgerEra
  registerPool state params
    | Map.member poolId (L.psStakePools state) =
        state{L.psFutureStakePoolParams = Map.insert poolId params (L.psFutureStakePoolParams state)}
    | otherwise =
        state{L.psStakePools = Map.insert poolId (stakePoolStateForBalancing params) (L.psStakePools state)}
   where
    poolId = L.sppId params

-- | The most signatures that the native scripts of a transaction can need, for every purpose
-- and including reference scripts. The ledger cannot derive them from the transaction.
nativeScriptKeyWitnessCount
  :: forall era
   . ShelleyBasedEra era
  -> L.UTxO (ShelleyLedgerEra era)
  -- ^ Outputs spent or referenced by the transaction.
  -> L.Tx L.TopTx (ShelleyLedgerEra era)
  -- ^ Transaction that needs the scripts.
  -> Word
nativeScriptKeyWitnessCount sbe utxo tx =
  shelleyBasedEraConstraints sbe $
    let
      L.ScriptsProvided provided = L.getScriptsProvided utxo tx
      needed =
        L.getScriptsHashesNeeded @(ShelleyLedgerEra era) $ L.getScriptsNeeded utxo (tx ^. L.bodyTxL)
     in
      fromIntegral @Int $
        sum
          [ maxWitnessesInSimpleScript script
          | ledgerScript <- Map.elems $ Map.restrictKeys provided needed
          , ScriptInEra _ (SimpleScript script) <- [fromShelleyBasedScript sbe ledgerScript]
          ]

-- This is a rough conservative estimate of the maximum number of witnesses
-- needed for a simple script to be satisfied. It is conservative because it
-- assumes that each key hash only appears once, and it assumes the worst
-- scenario. A more accurate estimate for the maximum could be computed by
-- keeping track of the possible combinations of key hashes that have
-- potentially already been counted, but that would increase complexity a lot,
-- and it would still be a conservative estimate.
maxWitnessesInSimpleScript :: SimpleScript -> Int
maxWitnessesInSimpleScript = \case
  RequireSignature _ -> 1
  RequireTimeBefore _ -> 0
  RequireTimeAfter _ -> 0
  RequireAllOf simpleScripts -> sum $ map maxWitnessesInSimpleScript simpleScripts
  RequireAnyOf simpleScripts -> maximum $ 0 : map maxWitnessesInSimpleScript simpleScripts
  RequireMOf n simpleScripts -> sum $ take n $ sortBy (comparing Down) (map maxWitnessesInSimpleScript simpleScripts)
  -- Count the key witness directly identified by the guard credential.
  -- Any signer requirements inside a referenced script are not inferred here.
  RequireGuard cred -> maybe 0 (const 1) (credKeyHashWitness cred)

-- | Provide an approximate count of the key witnesses (i.e. signatures)
-- required for a transaction.
--
-- Certificates, withdrawals, extra key witnesses and votes are deduplicated against
-- each other, mirroring the key hash set ledger's @getWitsVKeyNeeded@ computes, so a
-- key acting in several of those roles is counted once. A pool registration
-- certificate counts one key witness for the operator and one for every owner.
--
-- This estimate is not exact and may overestimate the required number of witnesses.
-- The function makes conservative assumptions, including:
--
-- * Treating all inputs as originating from distinct addresses. In reality,
--   multiple inputs may share the same address, requiring only one witness per address.
--
-- * Assuming regular and collateral inputs are distinct, even though they may overlap.
--
-- * Counting inputs and collateral inputs on top of the deduplicated set rather than
--   against it, because their key hashes are only known from the UTxO. The result stays
--   an upper bound: the number of inputs is at least the number of input key hashes
--   missing from that set. Use 'calculateMinTxFee' with the 'UTxO' and current
--   pool state for a more accurate fee.
--
-- * Counting one witness per genesis key of a pre-Conway update proposal, on top of
--   the deduplicated set, because the actual signers are the genesis delegate keys,
--   which are only known from ledger state.
--
-- TODO: Consider implementing a more precise calculation that leverages the UTXO set
-- to determine which inputs correspond to distinct addresses. Additionally, the
-- estimate can be refined by distinguishing between Shelley and Byron-style witnesses.
estimateTransactionKeyWitnessCount :: TxBodyContent BuildTx era -> Word
estimateTransactionKeyWitnessCount
  TxBodyContent
    { txIns
    , txInsCollateral
    , txExtraKeyWits
    , txWithdrawals
    , txCertificates
    , txUpdateProposal
    , txVotingProcedures
    } =
    fromIntegral $
      Set.size knowableKeyHashes
        + sum (map estimateTxInWitnesses txIns)
        + case txInsCollateral of
          TxInsCollateral _ txins ->
            length txins
          _ -> 0
        + case txUpdateProposal of
          TxUpdateProposal _ (UpdateProposal updatePerGenesisKey _) ->
            Map.size updatePerGenesisKey
          _ -> 0
   where
    -- The roles whose key hashes the body already pins down, unioned the way ledger's
    -- 'Cardano.Ledger.Conway.UTxO.getConwayWitsVKeyNeeded' unions them.
    knowableKeyHashes :: Set (L.KeyHash L.Witness)
    knowableKeyHashes =
      extraKeyHashes <> withdrawalKeyHashes <> certificateKeyHashes <> voteKeyHashes

    extraKeyHashes :: Set (L.KeyHash L.Witness)
    extraKeyHashes = Set.map asWitness $ convExtraKeyWitnesses txExtraKeyWits

    withdrawalKeyHashes :: Set (L.KeyHash L.Witness)
    withdrawalKeyHashes = case txWithdrawals of
      TxWithdrawalsNone -> mempty
      TxWithdrawals _ withdrawals ->
        Set.fromList $
          mapMaybe (\(StakeAddress _ credential, _, _) -> credKeyHashWitness credential) withdrawals

    -- For pool registrations, 'getVKeyWitnessTxCert' identifies the operator.
    -- Count the owners separately.
    certificateKeyHashes :: Set (L.KeyHash L.Witness)
    certificateKeyHashes = case txCertificates of
      TxCertificatesNone -> mempty
      TxCertificates sbe credWits ->
        shelleyBasedEraConstraints sbe $
          Set.unions
            [ maybe mempty Set.singleton (L.getVKeyWitnessTxCert certificate) <> ownerKeyHashes certificate
            | (Exp.Certificate certificate, _) <- toList credWits
            ]

    -- Without pool state, conservatively count all owners even for BLS-only updates.
    ownerKeyHashes :: L.EraTxCert ledgerera => L.TxCert ledgerera -> Set (L.KeyHash L.Witness)
    ownerKeyHashes certificate = case certificate of
      L.RegPoolTxCert poolParams -> Set.map asWitness (L.sppOwners poolParams)
      _ -> mempty

    voteKeyHashes :: Set (L.KeyHash L.Witness)
    voteKeyHashes = case maybe TxVotingProceduresNone unFeatured txVotingProcedures of
      TxVotingProceduresNone -> mempty
      TxVotingProcedures votingProcedures _scriptWitnessMap ->
        Map.foldrWithKey'
          (\voter _ keyHashes -> maybe keyHashes (`Set.insert` keyHashes) (voterKeyHashWitness voter))
          mempty
          (L.unVotingProcedures votingProcedures)

    estimateTxInWitnesses :: (TxIn, BuildTxWith BuildTx (Witness WitCtxTxIn era)) -> Int
    estimateTxInWitnesses (_, BuildTxWith (KeyWitness _)) = 1
    estimateTxInWitnesses (_, BuildTxWith (ScriptWitness _ (SimpleScriptWitness _ (SScript simpleScript)))) = maxWitnessesInSimpleScript simpleScript
    estimateTxInWitnesses (_, BuildTxWith (ScriptWitness _ (SimpleScriptWitness _ (SReferenceScript _)))) = 0
    estimateTxInWitnesses (_, BuildTxWith (ScriptWitness _ (PlutusScriptWitness{}))) = 0

    -- Mirrors ledger's 'Cardano.Ledger.Conway.UTxO.voterWitnesses': a committee or
    -- DRep voter needs a VKey witness only when its credential is key-based.
    voterKeyHashWitness :: L.Voter -> Maybe (L.KeyHash L.Witness)
    voterKeyHashWitness (L.CommitteeVoter credential) = credKeyHashWitness credential
    voterKeyHashWitness (L.DRepVoter credential) = credKeyHashWitness credential
    voterKeyHashWitness (L.StakePoolVoter poolId) = Just (asWitness poolId)

-- ----------------------------------------------------------------------------
-- Script execution units
--

type PlutusScriptBytes = ShortByteString

data ResolvablePointers where
  ResolvablePointers
    :: ( Ledger.Era (ShelleyLedgerEra era)
       , Show (L.PlutusPurpose L.AsIx (ShelleyLedgerEra era))
       , Show (L.PlutusPurpose L.AsItem (ShelleyLedgerEra era))
       , Show (Alonzo.PlutusScript (ShelleyLedgerEra era))
       )
    => ShelleyBasedEra era
    -> !( Map
            (L.PlutusPurpose L.AsIx (ShelleyLedgerEra era))
            ( L.PlutusPurpose L.AsItem (ShelleyLedgerEra era)
            , Maybe (PlutusScriptBytes, Plutus.Language)
            , Ledger.ScriptHash
            )
        )
    -> ResolvablePointers

deriving instance Show ResolvablePointers

-- | This data type represents the possible reasons for a script’s execution
-- failure, as reported by the  'evaluateTransactionExecutionUnits' function.
--
-- The first three errors relate to issues before executing the script,
-- while the last two arise during script execution.
--
-- TODO: Consider replacing @ScriptWitnessIndex@ with the ledger’s @PlutusPurpose
-- AsIx ledgerera@. This change would require parameterizing the
-- @ScriptExecutionError@.
data ScriptExecutionError
  = -- | The script depends on a 'TxIn' that has not been provided in the
    -- given 'UTxO' subset. The given 'UTxO' must cover all the inputs
    -- the transaction references.
    ScriptErrorMissingTxIn TxIn
  | -- | The 'TxIn' the script is spending does not have a 'ScriptDatum'.
    -- All inputs guarded by Plutus scripts need to have been created with
    -- a 'ScriptDatum'.
    ScriptErrorTxInWithoutDatum TxIn
  | -- | The 'ScriptDatum' provided does not match the one from the 'UTxO'.
    -- This means the wrong 'ScriptDatum' value has been provided.
    ScriptErrorWrongDatum (Hash ScriptData)
  | -- | The script evaluation failed. This usually means it evaluated to an
    -- error value. This is not a case of running out of execution units
    -- (which is not possible for 'evaluateTransactionExecutionUnits' since
    -- the whole point of it is to discover how many execution units are
    -- needed).
    ScriptErrorEvaluationFailed DebugPlutusFailure
  | -- | The execution units overflowed a 64bit word. Congratulations if
    -- you encounter this error. With the current style of cost model this
    -- would need a script to run for over 7 months, which is somewhat more
    -- than the expected maximum of a few milliseconds.
    ScriptErrorExecutionUnitsOverflow
  | -- | An attempt was made to spend a key witnessed tx input
    -- with a script witness.
    ScriptErrorNotPlutusWitnessedTxIn ScriptWitnessIndex ScriptHash
  | -- | The redeemer pointer points to a script hash that does not exist
    -- in the transaction nor in the UTxO as a reference script"
    ScriptErrorRedeemerPointsToUnknownScriptHash ScriptWitnessIndex
  | -- | A redeemer pointer points to a script that does not exist.
    ScriptErrorMissingScript
      ScriptWitnessIndex -- The invalid pointer
      ResolvablePointers -- A mapping a pointers that are possible to resolve
  | -- | A cost model was missing for a language which was used.
    ScriptErrorMissingCostModel Plutus.Language
  | forall era.
    ( Plutus.EraPlutusContext (ShelleyLedgerEra era)
    , Show (Plutus.ContextError (ShelleyLedgerEra era))
    ) =>
    ScriptErrorTranslationError (Plutus.ContextError (ShelleyLedgerEra era))

deriving instance Show ScriptExecutionError

instance Error ScriptExecutionError where
  prettyError = \case
    ScriptErrorMissingTxIn txin ->
      "The supplied UTxO is missing the txin " <> pretty (renderTxIn txin)
    ScriptErrorTxInWithoutDatum txin ->
      mconcat
        [ "The Plutus script witness for the txin does not have a script datum "
        , "(according to the UTxO). The txin in question is "
        , pretty (renderTxIn txin)
        ]
    ScriptErrorWrongDatum dh ->
      mconcat
        [ "The Plutus script witness has the wrong datum (according to the UTxO). "
        , "The expected datum value has hash " <> pshow dh
        ]
    ScriptErrorEvaluationFailed plutusDebugFailure ->
      pretty $ renderDebugPlutusFailure plutusDebugFailure
    ScriptErrorExecutionUnitsOverflow ->
      mconcat
        [ "The execution units required by this Plutus script overflows a 64bit "
        , "word. In a properly configured chain this should be practically "
        , "impossible. So this probably indicates a chain configuration problem, "
        , "perhaps with the values in the cost model."
        ]
    ScriptErrorNotPlutusWitnessedTxIn scriptWitness scriptHash ->
      mconcat
        [ pretty (renderScriptWitnessIndex scriptWitness)
        , " is not a Plutus script witnessed tx input and cannot be spent using a "
        , "Plutus script witness.The script hash is " <> pshow scriptHash <> "."
        ]
    ScriptErrorRedeemerPointsToUnknownScriptHash scriptWitness ->
      mconcat
        [ pretty (renderScriptWitnessIndex scriptWitness)
        , " points to a script hash that is not known."
        ]
    ScriptErrorMissingScript rdmrPtr resolveable ->
      mconcat
        [ "The redeemer pointer: " <> pshow rdmrPtr <> " points to a Plutus "
        , "script that does not exist.\n"
        , "The pointers that can be resolved are: " <> pshow resolveable
        ]
    ScriptErrorMissingCostModel language ->
      "No cost model was found for language " <> pshow language
    ScriptErrorTranslationError e ->
      "Error translating the transaction context: " <> pshow e

-- | Compute the 'ExecutionUnits' required for each script in the transaction.
--
-- This process involves executing all scripts and counting the actual execution units
-- consumed.
evaluateTransactionExecutionUnits
  :: forall era
   . ()
  => CardanoEra era
  -> SystemStart
  -> LedgerEpochInfo
  -> LedgerProtocolParameters era
  -> UTxO era
  -> TxBody era
  -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
evaluateTransactionExecutionUnits era systemstart epochInfo pp utxo txbody =
  case makeSignedTransaction' era [] txbody of
    ShelleyTx sbe tx' -> evaluateTransactionExecutionUnitsShelley sbe systemstart epochInfo pp utxo tx'

evaluateTransactionExecutionUnitsShelley
  :: forall era
   . ()
  => ShelleyBasedEra era
  -> SystemStart
  -> LedgerEpochInfo
  -> LedgerProtocolParameters era
  -> UTxO era
  -> L.Tx L.TopTx (ShelleyLedgerEra era)
  -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
evaluateTransactionExecutionUnitsShelley sbe systemstart epochInfo (LedgerProtocolParameters pp) utxo tx =
  forEraInEon
    (convert sbe)
    Map.empty
    (\w -> evaluateLedgerTransactionExecutionUnits w systemstart epochInfo pp (toLedgerUTxO sbe utxo) tx)

-- | Evaluate top-level redeemers using the ledger transaction and UTxO directly.
evaluateLedgerTransactionExecutionUnits
  :: forall era
   . AlonzoEraOnwards era
  -> SystemStart
  -> LedgerEpochInfo
  -> L.PParams (ShelleyLedgerEra era)
  -> L.UTxO (ShelleyLedgerEra era)
  -> L.Tx L.TopTx (ShelleyLedgerEra era)
  -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
evaluateLedgerTransactionExecutionUnits w systemstart (LedgerEpochInfo epochInfo) pp utxo tx =
  alonzoEraOnwardsConstraints w
    $ fromLedgerScriptExUnitsMap w
    $ L.evalTxExUnitsWithLogs pp tx utxo epochInfo systemstart
 where
  sbe :: ShelleyBasedEra era
  sbe = convert w

  fromLedgerScriptExUnitsMap
    :: Alonzo.AlonzoEraScript (ShelleyLedgerEra era)
    => AlonzoEraOnwards era
    -> Map
         (L.PlutusPurpose L.AsIx (ShelleyLedgerEra era))
         (Either (L.TransactionScriptFailure (ShelleyLedgerEra era)) (EvalTxExecutionUnitsLog, Alonzo.ExUnits))
    -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
  fromLedgerScriptExUnitsMap aOnwards exmap =
    fromList
      [ ( toScriptIndex aOnwards rdmrptr
        , bimap (fromAlonzoScriptExecutionError aOnwards) (second fromAlonzoExUnits) exunitsOrFailure
        )
      | (rdmrptr, exunitsOrFailure) <- toList exmap
      ]

  fromAlonzoScriptExecutionError
    :: Alonzo.AlonzoEraScript (ShelleyLedgerEra era)
    => AlonzoEraOnwards era
    -> L.TransactionScriptFailure (ShelleyLedgerEra era)
    -> ScriptExecutionError
  fromAlonzoScriptExecutionError aOnwards =
    shelleyBasedEraConstraints sbe $ \case
      L.UnknownTxIn txin -> ScriptErrorMissingTxIn txin'
       where
        txin' = fromShelleyTxIn txin
      L.InvalidTxIn txin -> ScriptErrorTxInWithoutDatum txin'
       where
        txin' = fromShelleyTxIn txin
      L.MissingDatum dh -> ScriptErrorWrongDatum (ScriptDataHash dh)
      L.ValidationFailure execUnits evalErr logs scriptWithContext ->
        ScriptErrorEvaluationFailed $ DebugPlutusFailure evalErr scriptWithContext execUnits logs
      L.IncompatibleBudget _ -> ScriptErrorExecutionUnitsOverflow
      L.RedeemerPointsToUnknownScriptHash rdmrPtr ->
        ScriptErrorRedeemerPointsToUnknownScriptHash $ toScriptIndex aOnwards rdmrPtr
      -- This should not occur while using cardano-cli because we zip together
      -- the Plutus script and the use site (txin, certificate etc). Therefore
      -- the redeemer pointer will always point to a Plutus script.
      L.MissingScript indexOfScriptWitnessedItem resolveable ->
        let scriptWitnessedItemIndex = toScriptIndex aOnwards indexOfScriptWitnessedItem
         in ScriptErrorMissingScript scriptWitnessedItemIndex
              $ ResolvablePointers sbe
              $ Map.map extractScriptBytesAndLanguage resolveable
      L.NoCostModelInLedgerState l -> ScriptErrorMissingCostModel l
      L.ContextError e ->
        alonzoEraOnwardsConstraints aOnwards $
          ScriptErrorTranslationError e

extractScriptBytesAndLanguage
  :: Alonzo.AlonzoEraScript (ShelleyLedgerEra era)
  => ( L.PlutusPurpose L.AsItem (ShelleyLedgerEra era)
     , Maybe (Alonzo.PlutusScript (ShelleyLedgerEra era))
     , L.ScriptHash
     )
  -> ( L.PlutusPurpose L.AsItem (ShelleyLedgerEra era)
     , Maybe (PlutusScriptBytes, Plutus.Language)
     , Ledger.ScriptHash
     )
extractScriptBytesAndLanguage (purpose, mbScript, scriptHash) =
  (purpose, fmap extractPlutusScriptAndLanguage mbScript, scriptHash)

extractPlutusScriptAndLanguage
  :: Alonzo.AlonzoEraScript (ShelleyLedgerEra era)
  => Alonzo.PlutusScript (ShelleyLedgerEra era)
  -> (PlutusScriptBytes, Plutus.Language)
extractPlutusScriptAndLanguage p =
  let bin = byteArrayToShortByteString . Plutus.unPlutusBinary $ Alonzo.plutusScriptBinary p
      l = Alonzo.plutusScriptLanguage p
   in (bin, l)

-- ----------------------------------------------------------------------------
-- Transaction balance
--

-- | Compute the total balance of the proposed transaction. Ultimately, a valid
-- transaction must be fully balanced, which means that it has a total value
-- of zero.
--
-- Finding the (non-zero) balance of a partially constructed transaction is
-- useful for adjusting a transaction to be fully balanced.
evaluateTransactionBalance
  :: forall era
   . ()
  => ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> Set PoolId
  -> Map StakeCredential L.Coin
  -> UTxO era
  -> TxBody era
  -> TxOutValue era
evaluateTransactionBalance sbe pp poolids stakeDelegDeposits utxo (ShelleyTxBody _ txbody _ _ _ _) =
  shelleyBasedEraConstraints sbe
    $ TxOutValueShelleyBased sbe
    $ L.evalBalanceTxBody
      pp
      lookupDelegDeposit
      isRegPool
      (toLedgerUTxO sbe utxo)
      txbody
 where
  isRegPool :: Ledger.KeyHash Ledger.StakePool -> Bool
  isRegPool kh = StakePoolKeyHash kh `Set.member` poolids

  lookupDelegDeposit
    :: Ledger.Credential Ledger.Staking -> Maybe L.Coin
  lookupDelegDeposit stakeCred =
    Map.lookup (fromShelleyStakeCredential stakeCred) stakeDelegDeposits

-- | IDs of the registered pools, whose re-registration needs no new deposit.
registeredPoolIds
  :: L.PState era
  -- ^ Current pool state.
  -> Set PoolId
registeredPoolIds = Set.map StakePoolKeyHash . Map.keysSet . L.psStakePools

-- ----------------------------------------------------------------------------
-- Automated transaction building
--

-- | The possible errors that can arise from 'makeTransactionBodyAutoBalance'.
data TxBodyErrorAutoBalance era
  = -- | The same errors that can arise from 'makeTransactionBody'.
    TxBodyError TxBodyError
  | -- | One or more scripts failed to execute correctly.
    TxBodyScriptExecutionError [(ScriptWitnessIndex, ScriptExecutionError)]
  | -- | One or more scripts were expected to fail validation, but none did.
    TxBodyScriptBadScriptValidity
  | -- | There is not enough ada and non-ada to cover both the outputs and the fees.
    -- The transaction should be changed to provide more input assets, or
    -- otherwise adjusted to need less (e.g. outputs, script etc).
    TxBodyErrorBalanceNegative L.Coin L.MultiAsset
  | -- | There is enough ada to cover both the outputs and the fees, but the
    -- resulting change is too small: it is under the minimum value for
    -- new UTXO entries. The transaction should be changed to provide more
    -- input ada.
    TxBodyErrorAdaBalanceTooSmall
      TxOutInAnyEra
      -- ^ Offending TxOut
      L.Coin
      -- ^ Minimum UTxO
      L.Coin
      -- ^ Tx balance
  | -- | The minimum spendable UTxO threshold has not been met.
    TxBodyErrorMinUTxONotMet
      TxOutInAnyEra
      -- ^ Offending TxOut
      L.Coin
      -- ^ Minimum UTXO
  | TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap
      ScriptWitnessIndex
      (Map ScriptWitnessIndex ExecutionUnits)
  | -- | The transaction's collateral was rejected: the collateral fields
    -- could not be computed (the ledger would reject a transaction built
    -- with them), or collateral was provided for a transaction that does
    -- not run Plutus scripts and so does not need it.
    TxBodyErrorCollateral CollateralError
  deriving Show

instance Error (TxBodyErrorAutoBalance era) where
  prettyError = \case
    TxBodyError err ->
      prettyError err
    TxBodyScriptExecutionError failures ->
      mconcat
        [ "The following scripts have execution failures:\n"
        , vsep
            [ mconcat
                [ "the script for " <> pretty (renderScriptWitnessIndex index)
                , " failed with: " <> "\n" <> prettyError failure
                ]
            | (index, failure) <- failures
            ]
        ]
    TxBodyScriptBadScriptValidity ->
      "One or more of the scripts were expected to fail validation, but none did."
    TxBodyErrorBalanceNegative lovelace assets ->
      mconcat $
        [ "The transaction does not balance in its use of assets. The net balance "
        , "of the transaction is negative: "
        ]
          <> punctuate ", " ([pretty lovelace] <> [pretty assets | assets /= mempty])
          <> [ ". The usual solution is to provide more inputs, or inputs with more assets."
             ]
    TxBodyErrorAdaBalanceTooSmall changeOutput minUTxO balance ->
      mconcat
        [ "The transaction does balance in its use of ada, however the net "
        , "balance does not meet the minimum UTxO threshold. \n"
        , "Balance: " <> pretty balance <> "\n"
        , "Offending output (change output): " <> pretty (prettyRenderTxOut changeOutput) <> "\n"
        , "Minimum UTxO threshold: " <> pretty minUTxO <> "\n"
        , "The usual solution is to provide more inputs, or inputs with more ada to "
        , "meet the minimum UTxO threshold"
        ]
    TxBodyErrorMinUTxONotMet txout minUTxO ->
      mconcat
        [ "Minimum UTxO threshold not met for tx output: " <> pretty (prettyRenderTxOut txout) <> "\n"
        , "Minimum required UTxO: " <> pretty minUTxO
        ]
    TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap sIndex eUnitsMap ->
      mconcat
        [ "ScriptWitnessIndex (redeemer pointer): " <> pshow sIndex <> " is missing from the execution "
        , "units (redeemer pointer) map: " <> pshow eUnitsMap
        ]
    TxBodyErrorCollateral collateralError ->
      prettyError collateralError

handleExUnitsErrors
  :: ScriptValidity
  -- ^ Mark script as expected to pass or fail validation
  -> Map ScriptWitnessIndex ScriptExecutionError
  -> Map ScriptWitnessIndex ExecutionUnits
  -> Either (TxBodyErrorAutoBalance era) (Map ScriptWitnessIndex ExecutionUnits)
handleExUnitsErrors ScriptValid failuresMap exUnitsMap =
  if null failures
    then Right exUnitsMap
    else Left (TxBodyScriptExecutionError failures)
 where
  failures :: [(ScriptWitnessIndex, ScriptExecutionError)]
  failures = toList failuresMap
handleExUnitsErrors ScriptInvalid failuresMap exUnitsMap
  | null failuresMap = Left TxBodyScriptBadScriptValidity
  | otherwise = Right $ Map.map (\_ -> ExecutionUnits 0 0) failuresMap <> exUnitsMap

{-# DEPRECATED BalancedTxBody "Use 'Cardano.Api.Experimental' transaction balancing instead." #-}

data BalancedTxBody era
  = BalancedTxBody
      (TxBodyContent BuildTx era)
      (TxBody era)
      (TxOut CtxTx era)
      -- ^ Transaction balance (change output)
      L.Coin
      -- ^ Estimated transaction fee
  deriving Show

newtype RequiredShelleyKeyWitnesses
  = RequiredShelleyKeyWitnesses {unRequiredShelleyKeyWitnesses :: Int}
  deriving Show

newtype RequiredByronKeyWitnesses
  = RequiredByronKeyWitnesses {unRequiredByronKeyWitnesses :: Int}
  deriving Show

newtype TotalReferenceScriptsSize
  = TotalReferenceScriptsSize {unTotalReferenceScriptsSize :: Int}
  deriving Show

data FeeEstimationMode era
  = -- | Accurate fee calculation.
    CalculateWithSpendableUTxO
      (UTxO era)
      -- ^ Spendable UTxO
      SystemStart
      LedgerEpochInfo
      (Maybe Word)
      -- ^ Override number of key witnesses
  | -- | Less accurate fee estimation.
    EstimateWithoutSpendableUTxO
      Coin
      -- ^ Total potential collateral amount, assuming the collateral
      --   inputs contain no native tokens
      Value
      -- ^ Total value of UTxOs being spent
      (Map ScriptWitnessIndex ExecutionUnits)
      -- ^ Plutus script execution units
      RequiredShelleyKeyWitnesses
      -- ^ The number of key witnesses to be added to the transaction.
      RequiredByronKeyWitnesses
      -- ^ The number of Byron key witnesses to be added to the transaction.
      TotalReferenceScriptsSize
      -- ^ The total size in bytes of reference scripts

-- | This is similar to 'makeTransactionBody' but with greater automation to
-- calculate suitable values for several things.
--
-- In particular:
--
-- * It calculates the correct script 'ExecutionUnits' (ignoring the provided
--   values, which can thus be zero).
--
-- * It calculates the transaction fees based on the script 'ExecutionUnits',
--   the current 'ProtocolParameters', and an estimate of the number of
--   key witnesses (i.e. signatures). There is an override for the number of
--   key witnesses.
--
-- * It accepts a change address, calculates the balance of the transaction
--   and puts the excess change into the change output.
--
-- * It also checks that the balance is positive and the change is above the
--   minimum threshold.
--
-- To do this, it requires more information than 'makeTransactionBody', all of
-- which can be queried from a local node.
makeTransactionBodyAutoBalance
  :: forall era
   . ()
  => HasCallStack
  => ShelleyBasedEra era
  -> SystemStart
  -> LedgerEpochInfo
  -> LedgerProtocolParameters era
  -> L.PState (ShelleyLedgerEra era)
  -- ^ Current and pending parameters for pools registered or updated by the transaction.
  -- Owners of a Dijkstra BLS-only update are not charged. If they sign anyway, count them in the
  -- key witness override, which replaces cardano-api's estimate and adds to the ledger's count.
  -> Map StakeCredential L.Coin
  -- ^ The map of all deposits for stake credentials that are being
  --   unregistered in this transaction
  -> UTxO era
  -- ^ The transaction inputs (including reference and collateral ones), not the entire 'UTxO'.
  -> TxBodyContent BuildTx era
  -> AddressInEra era
  -- ^ Change address
  -> Maybe Word
  -- ^ Override key witnesses
  -> Either (TxBodyErrorAutoBalance era) (BalancedTxBody era)
makeTransactionBodyAutoBalance
  sbe
  systemstart
  history
  lpp@(LedgerProtocolParameters pp)
  poolState
  stakeDelegDeposits
  utxo
  txbodycontent
  changeaddr
  mnkeys =
    shelleyBasedEraConstraints sbe $ do
      -- The ledger requires collateral only for transactions that run Plutus
      -- scripts, so collateral inputs on a transaction without them are an
      -- error: the ledger would ignore them, but they would cost fees and
      -- require the collateral UTxOs to stay unspent. A transaction that
      -- should become invalid when some UTxO is spent can use a reference
      -- input for that purpose.
      first TxBodyErrorCollateral $
        checkCollateralOnlyWithPlutusScripts sbe txbodycontent
      -- Our strategy is to:
      -- 1. evaluate all the scripts to get the exec units, update with ex units
      -- 2. figure out the overall min fees
      -- 3. update tx with fees
      -- 4. balance the transaction and update tx change output

      txbodyForChange <- first TxBodyError $ createTransactionBody sbe txbodycontent
      let poolIds = registeredPoolIds poolState
          initialChangeTxOutValue =
            evaluateTransactionBalance sbe pp poolIds stakeDelegDeposits utxo txbodyForChange
          initialChangeTxOut =
            TxOut
              changeaddr
              initialChangeTxOutValue
              TxOutDatumNone
              ReferenceScriptNone

      -- Initial change is only used for execution units evaluation, so we don't require minimum UTXO requirement
      -- to be satisfied at this point
      _ <- checkNonNegative sbe pp initialChangeTxOut

      -- Tx body used only for evaluating execution units. Because txout exact
      -- values do not matter much here, we are using an initial change value,
      -- which is slightly overestimated, because it does not include fee or
      -- scripts execution costs.
      txbody <-
        first TxBodyError
          $ createTransactionBody
            sbe
          $ txbodycontent
            & modTxOuts
              (<> [initialChangeTxOut])
      let exUnitsMapWithLogs =
            evaluateTransactionExecutionUnits
              era
              systemstart
              history
              lpp
              utxo
              txbody

      let exUnitsMap = Map.map (fmap snd) exUnitsMapWithLogs

      exUnitsMap' <-
        case Map.mapEither id exUnitsMap of
          (failures, exUnitsMap') ->
            handleExUnitsErrors
              (txScriptValidityToScriptValidity (txScriptValidity txbodycontent))
              failures
              exUnitsMap'

      txbodycontent1 <- substituteExecutionUnits exUnitsMap' txbodycontent

      -- Make a txbody that we will use for calculating the fees. For the purpose
      -- of fees we just need to make a txbody of the right size in bytes. We
      -- do not need the right values for the fee. We use "big enough" value
      -- for the fee and set so that the CBOR encoding size of the tx will be
      -- big enough to cover the size of the final output and fee. Yes this
      -- means this current code will only work for final fee of less than
      -- around 4000 ada (2^32-1 lovelace).
      let maxLovelaceFee = L.Coin (2 ^ (32 :: Integer) - 1)
      -- Make a txbody that we will use for calculating the fees.
      let (dummyCollRet, dummyTotColl) = maybeDummyTotalCollAndCollReturnOutput sbe txbodycontent changeaddr
      txbody1 <-
        first TxBodyError $ -- TODO: impossible to fail now
          createTransactionBody
            sbe
            txbodycontent1
              { txFee = TxFeeExplicit sbe maxLovelaceFee
              , txOuts =
                  txOuts txbodycontent
                    <> [initialChangeTxOut]
              , txReturnCollateral = dummyCollRet
              , txTotalCollateral = dummyTotColl
              }
      -- NB: This has the potential to over estimate the fees because estimateTransactionKeyWitnessCount
      -- makes the conservative assumption that all inputs are from distinct
      -- addresses.
      -- 'calcMinFeeTx' already counts certificate signers (the ledger's 'getWitsVKeyNeeded'), so
      -- drop certificates from this estimate, which is added on top, or they are paid twice.
      -- 'max', not a sum: the estimate already counts some native script signatures.
      let ShelleyTx _ ledgerTx1 = makeSignedTransaction' era [] txbody1
          nkeys =
            fromMaybe
              ( max
                  (estimateTransactionKeyWitnessCount (setTxCertificates TxCertificatesNone txbodycontent1))
                  (nativeScriptKeyWitnessCount sbe (toLedgerUTxO sbe utxo) ledgerTx1)
              )
              mnkeys
          fee = calculateMinTxFee sbe pp utxo poolState txbody1 nkeys
      (retColl, reqCol) <-
        forEraInEon
          (convert sbe)
          (pure (TxReturnCollateralNone, TxTotalCollateralNone))
          ( \w -> babbageEraOnwardsConstraints w $ do
              let totalPotentialCollateral =
                    mconcat
                      [ txOutValue
                      | TxInsCollateral _ collInputs <- pure $ txInsCollateral txbodycontent
                      , collTxIn <- collInputs
                      , Just (TxOut _ (TxOutValueShelleyBased _ txOutValue) _ _) <- pure $ Map.lookup collTxIn (unUTxO utxo)
                      ]
              first TxBodyErrorCollateral $
                calcReturnAndTotalCollateral
                  w
                  fee
                  pp
                  (txInsCollateral txbodycontent)
                  (txReturnCollateral txbodycontent)
                  (txTotalCollateral txbodycontent)
                  changeaddr
                  totalPotentialCollateral
          )

      -- Make a txbody for calculating the balance. For this the size of the tx
      -- does not matter, instead it's just the values of the fee and outputs.
      -- Here we do not want to start with any change output, since that's what
      -- we need to calculate.
      txbody2 <-
        first TxBodyError $ -- TODO: impossible to fail now
          createTransactionBody
            sbe
            txbodycontent1
              { txFee = TxFeeExplicit sbe fee
              , txReturnCollateral = retColl
              , txTotalCollateral = reqCol
              }
      let balance = evaluateTransactionBalance sbe pp poolIds stakeDelegDeposits utxo txbody2
          balanceTxOut = TxOut changeaddr balance TxOutDatumNone ReferenceScriptNone
      first (uncurry TxBodyErrorMinUTxONotMet)
        . mapM_ (checkMinUTxOValue sbe pp)
        $ txOuts txbodycontent1

      -- check if change meets txout criteria, and include if non-zero
      finalTxOuts <- checkAndIncludeChange sbe pp balanceTxOut (txOuts txbodycontent1)

      -- TODO: we could add the extra fee for the CBOR encoding of the change,
      -- now that we know the magnitude of the change: i.e. 1-8 bytes extra.
      -- The txbody with the final fee and change output. This should work
      -- provided that the fee and change are less than 2^32-1, and so will
      -- fit within the encoding size we picked above when calculating the fee.
      -- Yes this could be an over-estimate by a few bytes if the fee or change
      -- would fit within 2^16-1. That's a possible optimisation.
      let finalTxBodyContent =
            txbodycontent1
              { txFee = TxFeeExplicit sbe fee
              , txOuts = finalTxOuts
              , txReturnCollateral = retColl
              , txTotalCollateral = reqCol
              }
      txbody3 <-
        first TxBodyError $ -- TODO: impossible to fail now. We need to implement a function
        -- that simply creates a transaction body because we have already
        -- validated the transaction body earlier within makeTransactionBodyAutoBalance
          createTransactionBody sbe finalTxBodyContent
      return
        ( BalancedTxBody
            finalTxBodyContent
            txbody3
            balanceTxOut
            fee
        )
   where
    era :: CardanoEra era
    era = toCardanoEra sbe

-- | In the event of spending the exact amount of lovelace and non-ada assets in
-- the specified input(s), this function excludes the change
-- output. Note that this does not save any fees because by default
-- the fee calculation includes a change address for simplicity and
-- we make no attempt to recalculate the tx fee without a change address.
checkAndIncludeChange
  :: ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxOut CtxTx era
  -> [TxOut CtxTx era]
  -> Either (TxBodyErrorAutoBalance era) [TxOut CtxTx era]
checkAndIncludeChange sbe pp change@(TxOut _ changeValue _ _) rest = do
  isChangeEmpty <- checkNonNegative sbe pp change
  if isChangeEmpty == Empty
    then pure rest
    else do
      let coin = txOutValueToLovelace changeValue
      first ((coin &) . uncurry TxBodyErrorAdaBalanceTooSmall) $
        checkMinUTxOValue sbe pp change
      -- We append change at the end so a client can predict the indexes of the outputs.
      pure $ rest <> [change]

checkMinUTxOValue
  :: ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxOut CtxTx era
  -> Either (TxOutInAnyEra, Coin) ()
  -- ^ @Left (offending txout, minimum required utxo)@ or @Right ()@ when txout is ok
checkMinUTxOValue sbe bpp txout@(TxOut _ v _ _) = do
  let minUTxO = calculateMinimumUTxO sbe bpp txout
  if txOutValueToLovelace v >= minUTxO
    then Right ()
    else Left (txOutInAnyEra (toCardanoEra sbe) txout, minUTxO)

data IsEmpty = Empty | NonEmpty
  deriving (Eq, Show)

checkNonNegative
  :: ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxOut CtxTx era
  -> Either (TxBodyErrorAutoBalance era) IsEmpty
  -- ^ result of check if txout is empty
checkNonNegative sbe bpparams txout@(TxOut _ balance _ _) = do
  let outValue@(L.MaryValue coin multiAsset) = toMaryValue $ txOutValueToValue balance
      isPositiveValue = L.pointwise (>) outValue mempty
  if
    | L.isZero outValue -> pure Empty -- empty TxOut - ok, it's removed at the end
    -- Negative asset quantities must be rejected before calculateMinimumUTxO compacts the value.
    | not (L.pointwise (>=) (L.MaryValue (L.Coin 0) multiAsset) mempty) ->
        Left $ TxBodyErrorBalanceNegative coin multiAsset
    | L.isZero coin ->
        -- no ADA, just non-ADA assets: positive lovelace is required in such case
        Left $
          TxBodyErrorAdaBalanceTooSmall
            (TxOutInAnyEra (toCardanoEra sbe) txout)
            (calculateMinimumUTxO sbe bpparams txout)
            coin
    | not isPositiveValue -> Left $ TxBodyErrorBalanceNegative coin multiAsset
    | otherwise -> pure NonEmpty

-- | Whether the transaction contains any Plutus script witness. The ledger
-- requires collateral only for transactions that run Plutus scripts.
hasPlutusScriptWitnesses :: ShelleyBasedEra era -> TxBodyContent BuildTx era -> Bool
hasPlutusScriptWitnesses sbe txbodycontent =
  not $
    null
      [ ()
      | (_, AnyScriptWitness PlutusScriptWitness{}) <-
          collectTxBodyScriptWitnesses sbe txbodycontent
      ]

-- | Fail with 'CollateralWithoutPlutusScripts' when the transaction has
-- collateral inputs but no Plutus script witnesses.
checkCollateralOnlyWithPlutusScripts
  :: ShelleyBasedEra era -> TxBodyContent BuildTx era -> Either CollateralError ()
checkCollateralOnlyWithPlutusScripts sbe txbodycontent =
  case txInsCollateral txbodycontent of
    TxInsCollateral _ (_ : _)
      | not (hasPlutusScriptWitnesses sbe txbodycontent) ->
          Left CollateralWithoutPlutusScripts
    _ -> Right ()

-- | Why the balancing functions rejected the transaction's collateral:
-- the collateral fields could not be computed (the ledger would reject a
-- transaction built with them), required collateral inputs are missing,
-- or collateral was provided for a transaction that does not need it.
data CollateralError
  = -- | The ada in the collateral inputs does not cover the required
    -- collateral (the transaction fee multiplied by the collateral
    -- percentage, divided by 100).
    InsufficientCollateral
      L.Coin
      -- ^ Ada available in the collateral inputs
      L.Coin
      -- ^ Required collateral
  | -- | The ada in the return collateral output is below the output's
    -- minimum UTxO value. The output is either computed from the collateral
    -- inputs (the ada left over after covering the required collateral) or
    -- provided explicitly by the user.
    ReturnCollateralBelowMinimumUTxO
      L.Coin
      -- ^ Ada in the return collateral output
      L.Coin
      -- ^ Minimum UTxO value of the return collateral output
  | -- | The transaction has collateral inputs but no Plutus scripts. The
    -- ledger requires collateral only for transactions that run Plutus
    -- scripts and ignores it otherwise: the collateral inputs would only
    -- cost fees and require the collateral UTxOs to stay unspent.
    CollateralWithoutPlutusScripts
  | -- | The transaction or one of its sub-transactions runs Plutus scripts,
    -- but the top-level transaction has no collateral inputs.
    MissingCollateralInputs
      [ScriptWitnessIndex]
      -- ^ Plutus script witness indices in the top-level transaction.
      (Map TxId [ScriptWitnessIndex])
      -- ^ Plutus script witness indices in each sub-transaction, keyed by its ID.
  deriving (Eq, Show)

instance Error CollateralError where
  prettyError = \case
    InsufficientCollateral available required ->
      mconcat
        [ "The ada in the collateral inputs does not cover the required collateral.\n"
        , "Ada in collateral inputs: " <> pretty available <> "\n"
        , "Required collateral: "
            <> pretty required
            <> " (the transaction fee multiplied by the collateralPercentage protocol parameter, divided by 100).\n"
        , "The usual solution is to provide collateral inputs with more ada."
        ]
    ReturnCollateralBelowMinimumUTxO returnAda minUTxO ->
      mconcat
        [ "The return collateral output does not meet the minimum UTxO value.\n"
        , "Ada left for the return collateral output: " <> pretty returnAda <> "\n"
        , "Minimum required UTxO: " <> pretty minUTxO <> "\n"
        , "The usual solution is to provide collateral inputs with more ada, "
        , "or to increase the ada in the explicitly provided return collateral output."
        ]
    MissingCollateralInputs topLevel subTransactions ->
      mconcat
        [ "The transaction runs Plutus scripts but has no collateral inputs.\n"
        , "Script witnesses requiring collateral:\n"
        , mconcat
            [ "  Top-level transaction: " <> pretty (renderScriptWitnessIndex index) <> "\n"
            | index <- topLevel
            ]
        , mconcat
            [ "  Sub-transaction " <> pretty txId <> ": " <> pretty (renderScriptWitnessIndex index) <> "\n"
            | (txId, indices) <- Map.toAscList subTransactions
            , index <- indices
            ]
        , "Add collateral inputs to the top-level transaction."
        ]
    CollateralWithoutPlutusScripts ->
      mconcat
        [ "The transaction has collateral inputs, but no Plutus scripts.\n"
        , "The ledger requires collateral only for transactions that run Plutus scripts "
        , "and ignores it otherwise: the collateral inputs would only cost fees "
        , "and require the collateral UTxOs to stay unspent.\n"
        , "The usual solution is to remove the collateral inputs from the transaction. "
        , "A transaction that should become invalid when some UTxO is spent "
        , "can use a reference input for that purpose."
        ]

-- | Compute the return and total collateral fields of the transaction.
-- Both fields are returned as 'TxReturnCollateralNone' and
-- 'TxTotalCollateralNone' if and only if the transaction uses no collateral
-- inputs. A user-provided return collateral output is checked against its
-- minimum UTxO value; user-provided fields are otherwise passed through
-- unvalidated.
--
-- This function does not check whether the transaction actually needs
-- collateral: the ledger requires it only for transactions that run Plutus
-- scripts, and the balancing functions check that before calling this one.
--
-- Calculation taken from validateInsufficientCollateral:
-- https://github.com/input-output-hk/cardano-ledger/blob/389b266d6226dedf3d2aec7af640b3ca4984c5ea/eras/alonzo/impl/src/Cardano/Ledger/Alonzo/Rules/Utxo.hs#L335
-- TODO: Bug Jared to expose a function from the ledger that returns total and
-- return collateral.
calcReturnAndTotalCollateral
  :: ()
  => Ledger.AlonzoEraPParams (ShelleyLedgerEra era)
  => BabbageEraOnwards era
  -> L.Coin
  -- ^ Fee
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxInsCollateral era
  -- ^ From the initial TxBodyContent
  -> TxReturnCollateral CtxTx era
  -- ^ From the initial TxBodyContent
  -> TxTotalCollateral era
  -- ^ From the initial TxBodyContent
  -> AddressInEra era
  -- ^ Change address
  -> L.Value (ShelleyLedgerEra era)
  -- ^ Total available collateral (can include non-ada)
  -> Either CollateralError (TxReturnCollateral CtxTx era, TxTotalCollateral era)
calcReturnAndTotalCollateral _ _ _ TxInsCollateralNone _ _ _ _ = Right (TxReturnCollateralNone, TxTotalCollateralNone)
calcReturnAndTotalCollateral w fee pp' TxInsCollateral{} txReturnCollateral txTotalCollateral cAddr totalAvailableCollateral = babbageEraOnwardsConstraints w $ do
  let sbe = convert w
      colPerc = pp' ^. Ledger.ppCollateralPercentageL
      -- We must first figure out how much lovelace we have committed
      -- as collateral and we must determine if we have enough lovelace at our
      -- collateral tx inputs to cover the tx
      totalCollateralLovelace = totalAvailableCollateral ^. A.adaAssetL sbe
      requiredCollateral@(L.Coin reqAmt) = fromIntegral colPerc * fee
      requiredCollateralAda = L.rationalToCoinViaCeiling $ reqAmt % 100
      totalCollateral = TxTotalCollateral w requiredCollateralAda
      -- Why * 100? requiredCollateral is the product of the collateral percentage and the tx fee
      -- We choose to multiply 100 rather than divide by 100 to make the calculation
      -- easier to manage. At the end of the calculation we then use % 100 to perform our division
      -- and round the returnCollateral down which has the effect of potentially slightly
      -- overestimating the required collateral.
      L.Coin returnCollateralAmount = totalCollateralLovelace * 100 - requiredCollateral
      returnCollateralAda = L.rationalToCoinViaFloor $ returnCollateralAmount % 100
      returnAdaCollateral = A.mkAdaValue sbe returnCollateralAda
      -- non-ada collateral is not used, so just return it as is in the return collateral output
      nonAdaCollateral = L.modifyCoin (const mempty) totalAvailableCollateral
      returnCollateral = returnAdaCollateral <> nonAdaCollateral
  case (txReturnCollateral, txTotalCollateral) of
    (rc@(TxReturnCollateral _ rcTxOut@(TxOut _ rcValue _ _)), tc) -> do
      -- The provided return collateral output is included in the transaction
      -- verbatim, so it must meet its own minimum UTxO value.
      let minReturnUTxO = calculateMinimumUTxO sbe pp' rcTxOut
          rcAda = txOutValueToLovelace rcValue
      if rcAda < minReturnUTxO
        then Left $ ReturnCollateralBelowMinimumUTxO rcAda minReturnUTxO
        else Right (rc, tc)
    (TxReturnCollateralNone, tc@TxTotalCollateral{}) ->
      Right (TxReturnCollateralNone, tc)
    (TxReturnCollateralNone, TxTotalCollateralNone)
      | returnCollateralAmount < 0 ->
          Left $ InsufficientCollateral totalCollateralLovelace requiredCollateralAda
      | otherwise -> do
          let returnCollateralTxOut =
                TxOut
                  cAddr
                  (TxOutValueShelleyBased sbe returnCollateral)
                  TxOutDatumNone
                  ReferenceScriptNone
              minReturnUTxO = calculateMinimumUTxO sbe pp' returnCollateralTxOut
          if
            | returnCollateralAda >= minReturnUTxO ->
                Right (TxReturnCollateral w returnCollateralTxOut, totalCollateral)
            | L.isZero nonAdaCollateral ->
                -- The ada left over is too small for a return collateral output, so
                -- use all of the collateral inputs as total collateral instead. The
                -- extra ada is only lost if a Plutus script fails on chain.
                Right (TxReturnCollateralNone, TxTotalCollateral w totalCollateralLovelace)
            | otherwise ->
                Left $ ReturnCollateralBelowMinimumUTxO returnCollateralAda minReturnUTxO

-- | Calculate the partial change - this does not include certificates' deposits
calculatePartialChangeValue
  :: ShelleyBasedEra era
  -> Value
  -> TxBodyContent build era
  -> Value
calculatePartialChangeValue sbe incoming txbodycontent = do
  let outgoing = newUtxoValue
      mintedValue = txMintValueToValue $ txMintValue txbodycontent
  mconcat [incoming, mintedValue, negateValue outgoing]
 where
  newUtxoValue =
    mconcat [fromLedgerValue sbe v | (TxOut _ (TxOutValueShelleyBased _ v) _ _) <- txOuts txbodycontent]

-- | Build a single-entry UTxO for the first input holding the declared available value at the
-- change address, so the balance can be evaluated without the real UTxO set.
createFakeUTxO
  :: ShelleyBasedEra era
  -> AddressInEra era
  -- ^ The change address, used as the address of the fake entry.
  -> TxBodyContent BuildTx era
  -- ^ The transaction body content.
  -> Value
  -- ^ The value available at the inputs, as declared by the caller.
  -> UTxO era
createFakeUTxO sbe changeAddress txbodycontent availableValue = do
  let fakeTxOutValue =
        forShelleyBasedEraInEon
          sbe
          (lovelaceToTxOutValue sbe $ selectLovelace availableValue)
          ( \w ->
              maryEraOnwardsConstraints w $
                TxOutValueShelleyBased sbe (toLedgerValue w availableValue)
          )
      fakeTxOut =
        TxOut
          changeAddress
          fakeTxOutValue
          TxOutDatumNone
          ReferenceScriptNone
  UTxO $ Map.fromList [(txin, fakeTxOut) | (txin, _) <- take 1 $ txIns txbodycontent]

-- Essentially we check for the existence of collateral inputs. If they exist we
-- create a fictitious collateral return output. Why? Because we need to put dummy values
-- to get a fee estimate (i.e we overestimate the fee). The required collateral depends
-- on the tx fee as per the Alonzo spec.
maybeDummyTotalCollAndCollReturnOutput
  :: ShelleyBasedEra era
  -> TxBodyContent BuildTx era
  -> AddressInEra era
  -> (TxReturnCollateral CtxTx era, TxTotalCollateral era)
maybeDummyTotalCollAndCollReturnOutput sbe TxBodyContent{txInsCollateral, txReturnCollateral, txTotalCollateral} cAddr =
  case txInsCollateral of
    TxInsCollateralNone -> (TxReturnCollateralNone, TxTotalCollateralNone)
    TxInsCollateral{} ->
      forShelleyBasedEraInEon
        sbe
        (TxReturnCollateralNone, TxTotalCollateralNone)
        ( \w ->
            let dummyRetCol =
                  TxReturnCollateral
                    w
                    ( TxOut
                        cAddr
                        (lovelaceToTxOutValue sbe $ L.Coin (2 ^ (64 :: Integer)) - 1)
                        TxOutDatumNone
                        ReferenceScriptNone
                    )
                dummyTotCol = TxTotalCollateral w (L.Coin (2 ^ (32 :: Integer) - 1))
             in case (txReturnCollateral, txTotalCollateral) of
                  (rc@TxReturnCollateral{}, tc@TxTotalCollateral{}) -> (rc, tc)
                  (rc@TxReturnCollateral{}, TxTotalCollateralNone) -> (rc, dummyTotCol)
                  (TxReturnCollateralNone, tc@TxTotalCollateral{}) -> (dummyRetCol, tc)
                  (TxReturnCollateralNone, TxTotalCollateralNone) -> (dummyRetCol, dummyTotCol)
        )

substituteExecutionUnits
  :: forall era
   . Map ScriptWitnessIndex ExecutionUnits
  -> TxBodyContent BuildTx era
  -> Either (TxBodyErrorAutoBalance era) (TxBodyContent BuildTx era)
substituteExecutionUnits
  exUnitsMap
  txbodycontent@( TxBodyContent
                    txIns
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    _
                    txWithdrawals
                    txCertificates
                    _
                    txMintValue
                    _
                    txProposalProcedures
                    txVotingProcedures
                    _
                    _
                  ) = do
    mappedTxIns <- mapScriptWitnessesTxIns txIns
    mappedWithdrawals <- mapScriptWitnessesWithdrawals txWithdrawals
    mappedMintedVals <- mapScriptWitnessesMinting txMintValue
    mappedTxCertificates <- mapScriptWitnessesCertificates txCertificates
    mappedVotes <- mapScriptWitnessesVotes txVotingProcedures
    mappedProposals <- mapScriptWitnessesProposals txProposalProcedures

    Right $
      txbodycontent
        & setTxIns mappedTxIns
        & setTxMintValue mappedMintedVals
        & setTxCertificates mappedTxCertificates
        & setTxWithdrawals mappedWithdrawals
        & setTxVotingProcedures mappedVotes
        & setTxProposalProcedures mappedProposals
   where
    substituteExecUnits
      :: ScriptWitnessIndex
      -> ScriptWitness witctx era
      -> Either (TxBodyErrorAutoBalance era) (ScriptWitness witctx era)
    substituteExecUnits _ wit@SimpleScriptWitness{} = Right wit
    substituteExecUnits idx (PlutusScriptWitness langInEra version script datum redeemer _) =
      case Map.lookup idx exUnitsMap of
        Nothing ->
          Left $ TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap idx exUnitsMap
        Just exunits ->
          Right $
            PlutusScriptWitness
              langInEra
              version
              script
              datum
              redeemer
              exunits

    adjustScriptWitness
      :: (ScriptWitness witctx era -> Either (TxBodyErrorAutoBalance era) (ScriptWitness witctx era))
      -> Witness witctx era
      -> Either (TxBodyErrorAutoBalance era) (Witness witctx era)
    adjustScriptWitness _ (KeyWitness ctx) = Right $ KeyWitness ctx
    adjustScriptWitness g (ScriptWitness ctx witness') = ScriptWitness ctx <$> g witness'

    mapScriptWitnessesTxIns
      :: [(TxIn, BuildTxWith BuildTx (Witness WitCtxTxIn era))]
      -> Either (TxBodyErrorAutoBalance era) [(TxIn, BuildTxWith BuildTx (Witness WitCtxTxIn era))]
    mapScriptWitnessesTxIns txins =
      let mappedScriptWitnesses
            :: [ ( TxIn
                 , Either (TxBodyErrorAutoBalance era) (BuildTxWith BuildTx (Witness WitCtxTxIn era))
                 )
               ]
          mappedScriptWitnesses =
            [ (txin, BuildTxWith <$> wit')
            | (ix, txin, wit) <- indexTxIns txins
            , let wit' = adjustScriptWitness (substituteExecUnits ix) wit
            ]
       in traverse
            (\(txIn, eWitness) -> (txIn,) <$> eWitness)
            mappedScriptWitnesses

    mapScriptWitnessesWithdrawals
      :: TxWithdrawals BuildTx era
      -> Either (TxBodyErrorAutoBalance era) (TxWithdrawals BuildTx era)
    mapScriptWitnessesWithdrawals TxWithdrawalsNone = Right TxWithdrawalsNone
    mapScriptWitnessesWithdrawals txWithdrawals'@(TxWithdrawals supported _) =
      let mappedWithdrawals
            :: [ ( StakeAddress
                 , L.Coin
                 , Either (TxBodyErrorAutoBalance era) (BuildTxWith BuildTx (Witness WitCtxStake era))
                 )
               ]
          mappedWithdrawals =
            [ (addr, withdrawal, BuildTxWith <$> mappedWitness)
            | (ix, addr, withdrawal, wit) <- indexTxWithdrawals txWithdrawals'
            , let mappedWitness = adjustScriptWitness (substituteExecUnits ix) wit
            ]
       in TxWithdrawals supported
            <$> traverse
              (\(sAddr, ll, eWitness) -> (sAddr,ll,) <$> eWitness)
              mappedWithdrawals

    mapScriptWitnessesCertificates
      :: TxCertificates BuildTx era
      -> Either (TxBodyErrorAutoBalance era) (TxCertificates BuildTx era)
    mapScriptWitnessesCertificates TxCertificatesNone = Right TxCertificatesNone
    mapScriptWitnessesCertificates txCertificates'@(TxCertificates supported _) = do
      let mappedScriptWitnesses
            :: [ ( Exp.Certificate (ShelleyLedgerEra era)
                 , Either
                     (TxBodyErrorAutoBalance era)
                     ( BuildTxWith
                         BuildTx
                         ( Maybe
                             ( StakeCredential
                             , Witness WitCtxStake era
                             )
                         )
                     )
                 )
               ]
          mappedScriptWitnesses =
            [ case mWit of
                Nothing -> (cert, Right $ BuildTxWith Nothing)
                Just (stakeCred, witness) ->
                  (cert, BuildTxWith . Just . (stakeCred,) <$> adjustScriptWitness (substituteExecUnits ix) witness)
            | (ix, cert, mWit) <- indexTxCertificates txCertificates'
            ]
      TxCertificates supported . fromList <$> traverseScriptWitnesses mappedScriptWitnesses

    mapScriptWitnessesVotes
      :: Maybe (Featured ConwayEraOnwards era (TxVotingProcedures build era))
      -> Either
           (TxBodyErrorAutoBalance era)
           (Maybe (Featured ConwayEraOnwards era (TxVotingProcedures build era)))
    mapScriptWitnessesVotes Nothing = return Nothing
    mapScriptWitnessesVotes (Just (Featured _ TxVotingProceduresNone)) = return Nothing
    mapScriptWitnessesVotes (Just (Featured _ (TxVotingProcedures _ ViewTx))) = return Nothing
    mapScriptWitnessesVotes (Just (Featured era txVotingProcedures'@(TxVotingProcedures vProcedures (BuildTxWith _)))) = do
      let eSubstitutedExecutionUnits =
            [ (vote, updatedWitness)
            | (ix, vote, witness) <- indexTxVotingProcedures txVotingProcedures'
            , let updatedWitness = substituteExecUnits ix witness
            ]

      substitutedExecutionUnits <- traverseScriptWitnesses eSubstitutedExecutionUnits

      return $
        Just
          (Featured era (TxVotingProcedures vProcedures (BuildTxWith $ fromList substitutedExecutionUnits)))

    mapScriptWitnessesProposals
      :: Maybe (Featured ConwayEraOnwards era (TxProposalProcedures BuildTx era))
      -> Either
           (TxBodyErrorAutoBalance era)
           (Maybe (Featured ConwayEraOnwards era (TxProposalProcedures BuildTx era)))
    mapScriptWitnessesProposals Nothing = return Nothing
    mapScriptWitnessesProposals (Just (Featured era proposals)) = do
      substitutedExecutionUnits <-
        traverse
          (bitraverse pure $ traverse $ uncurry substituteExecUnits)
          $ indexWitnessedTxProposalProcedures proposals
      pure
        $ Just
        $ Featured era
        $ obtainCommonConstraints (convert era)
        $ mkTxProposalProcedures substitutedExecutionUnits

    mapScriptWitnessesMinting
      :: TxMintValue BuildTx era
      -> Either (TxBodyErrorAutoBalance era) (TxMintValue BuildTx era)
    mapScriptWitnessesMinting TxMintNone = Right TxMintNone
    mapScriptWitnessesMinting txMintValue'@(TxMintValue w _) = do
      let mappedScriptWitnesses =
            [ (policyId, (assets,) <$> substitutedWitness)
            | (ix, policyId, assets, BuildTxWith witness) <- indexTxMintValue txMintValue'
            , let substitutedWitness = BuildTxWith <$> substituteExecUnits ix witness
            ]
          -- merge map values, wit1 == wit2 will always hold
          mergeValues (assets1, wit1) (assets2, _wit2) = (assets1 <> assets2, wit1)
      final <- Map.fromListWith mergeValues <$> traverseScriptWitnesses mappedScriptWitnesses
      pure $ TxMintValue w final

traverseScriptWitnesses
  :: [(a, Either (TxBodyErrorAutoBalance era) b)]
  -> Either (TxBodyErrorAutoBalance era) [(a, b)]
traverseScriptWitnesses =
  traverse (\(item, eRes) -> eRes >>= (\res -> Right (item, res)))

calculateMinimumUTxO
  :: HasCallStack
  => ShelleyBasedEra era
  -> Ledger.PParams (ShelleyLedgerEra era)
  -> TxOut CtxTx era
  -> L.Coin
calculateMinimumUTxO sbe pp txout =
  shelleyBasedEraConstraints sbe $
    let txOutWithMinCoin = L.setMinCoinTxOut pp (toShelleyTxOutAny sbe txout)
     in txOutWithMinCoin ^. L.coinTxOutL
