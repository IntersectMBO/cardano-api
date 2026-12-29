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

module Cardano.Api.Experimental.Tx.Internal.Fee
  ( FeeCalculationError (..)
  , TxBodyErrorAutoBalance (..)
  , ScriptFailureSource (..)
  , TxFeeEstimationError (..)
  , calculateMinimumUTxO
  , calcMinFeeRecursive
  , collectTxBodyScriptWitnesses
  , estimateBalancedTxBody
  , estimateTransactionKeyWitnessCount
  , evaluateTransaction
  , TxEvaluationResult (..)
  , evaluateTransactionExecutionUnits
  , evaluateTransactionFee
  , indexWitnessedTxProposalProcedures
  , makeTransactionBodyAutoBalance
  , substituteExecutionUnits
  -- Internal
  , toUnsigned
  )
where

import Cardano.Api.Address
import Cardano.Api.Certificate.Internal
import Cardano.Api.Era.Internal.Eon.Convert
import Cardano.Api.Error
import Cardano.Api.Experimental.AnyScriptWitness
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Era
import Cardano.Api.Experimental.Simple.Script
import Cardano.Api.Experimental.Tx.Internal.AnyWitness
import Cardano.Api.Experimental.Tx.Internal.BodyContent
import Cardano.Api.Experimental.Tx.Internal.Certificate qualified as Exp
import Cardano.Api.Experimental.Tx.Internal.Guard
import Cardano.Api.Experimental.Tx.Internal.TxScriptWitnessRequirements
  ( TxScriptWitnessRequirements (..)
  )
import Cardano.Api.Experimental.Tx.Internal.Type (UnsignedTx (..), getAllTxInputs)
import Cardano.Api.Key.Internal qualified as Api
import Cardano.Api.Ledger.Internal.Reexport qualified as L
import Cardano.Api.Monad.Error ((?!))
import Cardano.Api.Plutus.Internal
import Cardano.Api.Plutus.Internal.Script (fromAlonzoExUnits, toAlonzoExUnits)
import Cardano.Api.Plutus.Internal.Script qualified as Old
import Cardano.Api.Plutus.Internal.ScriptData
import Cardano.Api.Pretty
import Cardano.Api.ProtocolParameters
import Cardano.Api.Query.Internal.Type.QueryInMode
import Cardano.Api.Tx.Internal.Body
  ( ScriptWitnessIndex (..)
  , fromScriptWitnessIndex
  , indexCertificatesWith
  , renderScriptWitnessIndex
  , toScriptIndex
  )
import Cardano.Api.Tx.Internal.Fee
  ( CollateralError (..)
  , EvalTxExecutionUnitsLog
  , ResolvablePointers (..)
  , ScriptExecutionError (..)
  , extractScriptBytesAndLanguage
  )
import Cardano.Api.Tx.Internal.Sign
import Cardano.Api.Tx.Internal.TxIn
import Cardano.Api.Value.Internal

import Cardano.Ledger.Alonzo.Core qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.Context qualified as L
  ( CollectError (NoWitness)
  , LedgerLevelTxInfo (..)
  , LedgerTxInfo (..)
  , mkSupportedPlutusRunnable
  , mkTxInfoResult
  , toScriptHashByPurpose
  )
import Cardano.Ledger.Alonzo.Plutus.TxInfo (mkPlutusWithContext)
import Cardano.Ledger.Alonzo.Scripts (lookupPlutusScript, plutusScriptLanguage, toAsItem, toAsIx)
import Cardano.Ledger.Alonzo.Tx qualified as L (getTotalExUnits)
import Cardano.Ledger.Alonzo.UTxO (resolveNeededPlutusScriptsWithPurpose)
import Cardano.Ledger.Alonzo.UTxO qualified as L
  ( plutusScriptsWithContextStAnnTx
  , scriptsNeededStAnnTx
  , scriptsProvidedStAnnTx
  )
import Cardano.Ledger.Api qualified as L
import Cardano.Ledger.Coin qualified as L
import Cardano.Ledger.Conway.Governance qualified as L
import Cardano.Ledger.Core qualified as L (txStAnnTxG)
import Cardano.Ledger.Credential as Ledger (Credential, credKeyHashWitness)
import Cardano.Ledger.Dijkstra ()
import Cardano.Ledger.Dijkstra.Tx qualified as Dijkstra
import Cardano.Ledger.Dijkstra.TxBody qualified as Dijkstra
import Cardano.Ledger.Dijkstra.UTxO qualified as L
  ( getDijkstraScriptsNeeded
  , getDijkstraScriptsProvided
  , plutusLegacyModeStAnnTxG
  , subTransactionsStAnnTx
  )
import Cardano.Ledger.Keys (asWitness)
import Cardano.Ledger.Plutus.CostModels (costModelsValid)
import Cardano.Ledger.Plutus.Evaluate qualified as Plutus
import Cardano.Ledger.Plutus.TxInfo (exBudgetToExUnits)
import Cardano.Ledger.Shelley.API.Mempool qualified as L (mkStAnnTx)
import Cardano.Ledger.State qualified as L (ScriptsProvided (..))
import Cardano.Ledger.Val qualified as L
import PlutusLedgerApi.Common qualified as PlutusApi

import Control.Monad
import Control.Monad.Except (throwError)
import Data.Bifunctor
import Data.Default.Class (def)
import Data.Function (on, (&))
import Data.List (sortBy)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Ordered ()
import Data.Map.Ordered.Strict qualified as OMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.OSet.Strict qualified as OSet
import Data.Ord (Down (Down), comparing)
import Data.Ratio
import Data.Sequence.Strict qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Exts (IsList (..))
import GHC.Stack
import Lens.Micro ((%~), (.~), (^.))
import Prettyprinter (punctuate)

-- | The transaction containing a failing script.
data ScriptFailureSource
  = TopLevelTransaction
  | SubTransaction TxId
  deriving (Eq, Show)

data TxBodyErrorAutoBalance era
  = -- | There is not enough ada and non-ada to cover both the outputs and the fees.
    -- The transaction should be changed to provide more input assets, or
    -- otherwise adjusted to need less (e.g. outputs, script etc).
    TxBodyErrorBalanceNegative L.Coin L.MultiAsset
  | -- | There is enough ada to cover both the outputs and the fees, but the
    -- resulting change is too small: it is under the minimum value for
    -- new UTXO entries. The transaction should be changed to provide more
    -- input ada.
    TxBodyErrorAdaBalanceTooSmall
      (TxOut era)
      -- ^ Offending TxOut
      L.Coin
      -- ^ Minimum UTxO
      L.Coin
      -- ^ Tx balance
  | -- | The minimum spendable UTxO threshold has not been met.
    TxBodyErrorMinUTxONotMet
      (TxOut era)
      -- ^ Offending TxOut
      L.Coin
      -- ^ Minimum UTXO
  | TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap
      ScriptWitnessIndex
      (Map ScriptWitnessIndex ExecutionUnits)
  | -- | One or more scripts failed to execute correctly.
    TxBodyScriptExecutionError [(ScriptWitnessIndex, ScriptExecutionError)]
  | -- | One or more scripts were expected to fail validation, but none did.
    TxBodyScriptBadScriptValidity
  | BalanceIsNegative
      L.Coin
      -- ^ Negative balance
      (UnsignedTx era)
      -- ^ The transaction body
  | NotEnoughAdaInUTxO
      L.MaryValue
      -- ^ Total UTxO value
      L.Coin
      -- ^ Total deposits
      L.MaryValue
      -- ^ Balance
  | -- | The transaction's collateral was rejected: the collateral fields
    -- could not be computed (the ledger would reject a transaction built
    -- with them), or collateral was provided for a transaction that does
    -- not run Plutus scripts and so does not need it.
    TxBodyErrorCollateral CollateralError
  | TxBodyErrorMissingInputs (Set TxIn)
  | TxBodyErrorDuplicateSpendingInputs (Set TxIn)
  | -- | The top-level transaction has no spending inputs.
    TxBodyErrorEmptyTopLevelInputs
  | -- | These signed sub-transactions have no spending inputs.
    TxBodyErrorEmptySubTransactionInputs (NonEmpty TxId)
  | -- | Combined execution budget exceeds the protocol limit.
    TxBodyErrorExecutionUnitsTooBig
      ExecutionUnits
      -- ^ Used by the top-level transaction and its sub-transactions.
      ExecutionUnits
      -- ^ Maximum allowed.
  | -- | Ledger could not build the script contexts.
    TxBodyErrorScriptContexts
      (NonEmpty (L.CollectError L.DijkstraEra))
  | -- | Scripts failed although the transaction is marked ScriptValid.
    TxBodyErrorScriptFailures
      (NonEmpty (ScriptFailureSource, ScriptExecutionError))
  | -- | Legacy Plutus requires the top-level transaction to balance independently.
    TxBodyErrorLegacyTopLevelBalance
      L.MaryValue
      -- ^ Remaining balance; negative amounts are shortfalls.
  | TxBodyErrorMakeUnsignedTx MakeUnsignedTxError

deriving instance Show (TxBodyErrorAutoBalance era)

instance Error (TxBodyErrorAutoBalance era) where
  prettyError = \case
    TxBodyErrorMissingInputs inputs -> "Missing inputs for the top-level transaction or its sub-transactions: " <> pshow inputs
    TxBodyErrorDuplicateSpendingInputs inputs ->
      "Inputs spent by more than one of the top-level transaction and its sub-transactions: "
        <> pshow inputs
    TxBodyErrorEmptyTopLevelInputs -> "The top-level transaction must have at least one spending input."
    TxBodyErrorEmptySubTransactionInputs subTxIds ->
      "Each sub-transaction must have at least one spending input. Sub-transactions without spending inputs: "
        <> pshow subTxIds
    TxBodyErrorExecutionUnitsTooBig used maximumAllowed ->
      vsep
        [ "The top-level transaction and its sub-transactions exceed the maximum transaction execution budget."
        , "Used: " <> pshow used
        , "Maximum: " <> pshow maximumAllowed
        ]
    TxBodyErrorScriptContexts errors ->
      vsep $
        "Could not build script contexts for the top-level transaction or its sub-transactions:"
          : map pshow (toList errors)
    TxBodyErrorScriptFailures failures ->
      vsep
        [ vsep
            [ case source of
                TopLevelTransaction -> "Top-level transaction"
                SubTransaction subTxId -> "Sub-transaction " <> pretty subTxId
            , case failure of
                ScriptErrorEvaluationFailed details ->
                  vsep
                    [ "Script hash: " <> pshow (Plutus.pwcScriptHash $ dpfScriptWithContext details)
                    , pretty $ dpfEvaluationError details
                    ]
                _ -> prettyError failure
            ]
        | (source, failure) <- toList failures
        ]
    TxBodyErrorLegacyTopLevelBalance balance ->
      vsep
        [ "Legacy Plutus requires the top-level transaction to balance independently of its sub-transactions."
        , "Remaining balance: " <> pshow balance
        ]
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
        , "Offending output (change output): " <> pretty (show changeOutput) <> "\n"
        , "Minimum UTxO threshold: " <> pretty minUTxO <> "\n"
        , "The usual solution is to provide more inputs, or inputs with more ada to "
        , "meet the minimum UTxO threshold."
        ]
    TxBodyErrorMinUTxONotMet txout minUTxO ->
      mconcat
        [ "Minimum UTxO threshold not met for tx output: " <> pretty (show txout) <> "\n"
        , "Minimum required UTxO: " <> pretty minUTxO
        ]
    TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap sIndex eUnitsMap ->
      mconcat
        [ "ScriptWitnessIndex (redeemer pointer): " <> pshow sIndex <> " is missing from the execution "
        , "units (redeemer pointer) map: " <> pshow eUnitsMap
        ]
    BalanceIsNegative negBalance txbody ->
      mconcat
        [ "The transaction balance is negative: "
        , pretty negBalance
        , "\nTransaction body: "
        , pshow txbody
        ]
    NotEnoughAdaInUTxO totalUTxOValue totalDeposits balance ->
      mconcat
        [ "The total ada in the provided UTxO(s) is not enough to cover the deposits required by the "
        , "transaction.\nTotal UTxO value: "
        , pshow totalUTxOValue
        , "\nTotal deposits: "
        , pretty totalDeposits
        , "\nBalance (UTxO value - deposits): "
        , pshow balance
        ]
    TxBodyErrorCollateral collateralError ->
      prettyError collateralError
    TxBodyErrorMakeUnsignedTx err ->
      prettyError err

-- | Use when you do not have access to the UTxOs you intend to spend
estimateBalancedTxBody
  :: HasCallStack
  => Era era
  -> TxBodyContent (LedgerEra era)
  -> L.PParams (LedgerEra era)
  -> Set PoolId
  -- ^ The set of registered stake pools, being
  --   unregistered in this transaction.
  -> Map StakeCredential L.Coin
  -- ^ A map of all deposits for stake credentials that are being
  --   unregistered in this transaction.
  -> Map (Ledger.PlutusPurpose Ledger.AsIx (LedgerEra era)) ExecutionUnits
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
  -> L.Value (LedgerEra era)
  -- ^ Total value of the UTxOs being spent, including native assets.
  -> Either (TxFeeEstimationError era) (TxBodyContent (LedgerEra era))
estimateBalancedTxBody
  w
  txbodycontent
  pparams
  poolids
  stakeDelegDeposits
  exUnitsMap =
    obtainCommonConstraints w $
      estimateBalancedTxBody'
        txbodycontent
        pparams
        poolids
        stakeDelegDeposits
        (Map.mapKeys (toScriptIndex (convert w)) exUnitsMap)

data TxFeeEstimationError era
  = TxFeeEstimationScriptExecutionError (TxBodyErrorAutoBalance (LedgerEra era))
  | TxFeeEstimationBalanceError (TxBodyErrorAutoBalance (LedgerEra era))
  | TxFeeEstimationMakeUnsignedTxError MakeUnsignedTxError
  deriving Show

instance Error (TxFeeEstimationError era) where
  prettyError = \case
    TxFeeEstimationScriptExecutionError e -> prettyError e
    TxFeeEstimationBalanceError e -> prettyError e
    TxFeeEstimationMakeUnsignedTxError e -> prettyError e

-- | Use when you do not have access to the UTxOs you intend to spend
estimateBalancedTxBody'
  :: forall era
   . HasCallStack
  => IsEra era
  => TxBodyContent (LedgerEra era)
  -> L.PParams (LedgerEra era)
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
  -> L.MaryValue
  -- ^ Total value of the UTxOs being spent, including native assets.
  -> Either (TxFeeEstimationError era) (TxBodyContent (LedgerEra era))
estimateBalancedTxBody'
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
  totalUTxOValue = obtainCommonConstraints (useEra @era) $ do
    -- Plutus scripts require collateral; transactions without them must omit it.
    -- To make a transaction fail once a UTxO is spent, add that UTxO as a reference input.
    first (TxFeeEstimationBalanceError . TxBodyErrorCollateral) $
      checkCollateralInputs txbodycontent

    -- Step 1. Substitute those execution units into the tx

    txbodycontent1 <-
      first TxFeeEstimationScriptExecutionError $
        substituteExecutionUnits exUnitsMap txbodycontent

    -- Step 2. We need to calculate the current balance of the tx. The user
    -- must at least provide the total value of the UTxOs they intend to spend
    -- for us to calulate the balance. NB: We must:
    --  1. Subtract certificate and proposal deposits
    -- from the total available Ada value!
    -- Page 24 Shelley ledger spec
    let certificates :: [L.TxCert (LedgerEra era)] =
          [ cert
          | (Exp.Certificate cert, _) <- toList . unTxCertificates $ txCertificates txbodycontent1
          ]

        proposalProcedures :: OSet.OSet (L.ProposalProcedure (LedgerEra era))
        proposalProcedures =
          convProposalProcedures $ txProposalProcedures txbodycontent1

        totalDeposits :: L.Coin
        totalDeposits =
          -- Because we do not have access to the ledger state and to reduce the complexity of this function's
          -- type signature, we assume the user is trying to register a stake pool that has not been
          -- registered before and has not included duplicate stake pool registration certificates.
          let assumeStakePoolHasNotBeenRegistered = const False
           in sum
                [ L.getTotalDepositsTxCerts pparams assumeStakePoolHasNotBeenRegistered certificates
                , mconcat
                    $ map (^. L.pProcDepositL)
                    $ toList proposalProcedures
                ]
        availableUTxOValue :: L.MaryValue
        availableUTxOValue = totalUTxOValue L.<-> L.inject totalDeposits

    when (L.coin availableUTxOValue < 0)
      $ Left
      $ TxFeeEstimationBalanceError
      $ NotEnoughAdaInUTxO
        totalUTxOValue
        totalDeposits
        availableUTxOValue
    let
      partialChange =
        calculatePartialChangeValue availableUTxOValue txbodycontent1

    -- Check the asset balance before building the change output: the ledger compacts
    -- outputs eagerly and errors on negative quantities.
    let L.MaryValue partialCoin partialMultiAsset = partialChange
    unless (L.pointwise (>=) (L.MaryValue (L.Coin 0) partialMultiAsset) mempty)
      $ Left . TxFeeEstimationBalanceError
      $ TxBodyErrorBalanceNegative partialCoin partialMultiAsset

    let
      maxLovelaceChange = L.Coin (2 ^ (64 :: Integer)) - 1
      changeWithMaxLovelace = L.modifyCoin (const maxLovelaceChange) partialChange
      changeTxOut :: L.TxOut (LedgerEra era)
      changeTxOut =
        L.mkBasicTxOut (toShelleyAddr changeaddr) changeWithMaxLovelace

    let (mDummyReturnCollateral, mDummyTotalCollateral) = maybeDummyTotalCollAndCollReturnOutput txbodycontent changeaddr

    -- Step 3. Create a tx body with out max lovelace fee. This is strictly for
    -- calculating our fee with evaluateTransactionFee.
    let maxLovelaceFee = L.Coin (2 ^ (32 :: Integer) - 1)
    txbody1ForFeeEstimateOnly <-
      first TxFeeEstimationMakeUnsignedTxError $
        makeUnsignedTx
          useEra
          txbodycontent1
            { txFee = maxLovelaceFee
            , txOuts =
                TxOut changeTxOut
                  : txOuts txbodycontent
            , txReturnCollateral = mDummyReturnCollateral
            , txTotalCollateral = mDummyTotalCollateral
            }
    let fee =
          evaluateTransactionFee
            pparams
            txbody1ForFeeEstimateOnly
            (fromIntegral intendedKeyWits)
            (fromIntegral byronwits)
            sizeOfAllReferenceScripts

    -- Step 4. We use the fee to calculate the required collateral
    (maybeReturnTxCollateral, maybeTotalTxCollateral) <-
      first (TxFeeEstimationBalanceError . TxBodyErrorCollateral) $
        calcReturnAndTotalCollateral
          fee
          pparams
          (txInsCollateral txbodycontent)
          (txReturnCollateral txbodycontent)
          (txTotalCollateral txbodycontent)
          changeaddr
          (L.inject totalPotentialCollateral)

    -- Step 5. Now we can calculate the balance of the tx. What matter here are:
    --  1. The original outputs
    --  2. Tx fee
    --  3. Return and total collateral
    txbody2 <-
      first TxFeeEstimationMakeUnsignedTxError $
        makeUnsignedTx
          useEra
          txbodycontent1
            { txFee = fee
            , txReturnCollateral = maybeReturnTxCollateral
            , txTotalCollateral = maybeTotalTxCollateral
            }

    let fakeUTxO =
          createFakeUTxO (toShelleyAddr changeaddr) txbodycontent1 availableUTxOValue
        balance :: Ledger.Value (LedgerEra era) =
          evaluateTransactionBalance pparams poolids stakeDelegDeposits fakeUTxO txbody2

        coinBalance :: L.Coin
        coinBalance = L.coin balance

        balanceTxOut :: TxOut (LedgerEra era)
        balanceTxOut =
          TxOut (L.mkBasicTxOut (toShelleyAddr changeaddr) balance)
    when (coinBalance < 0)
      $ Left
      $ TxFeeEstimationBalanceError
      $ BalanceIsNegative coinBalance txbody2

    -- Step 6. Check all txouts have the min required UTxO value
    -- TOOD: Fix me. You need a new error type to accomodate your new types
    first (TxFeeEstimationBalanceError . uncurry TxBodyErrorMinUTxONotMet)
      . mapM_ (checkMinUTxOValue pparams)
      $ txOuts txbodycontent1

    -- check if the balance is positive or negative
    -- in one case we can produce change, in the other the inputs are insufficient
    finalTxOuts <-
      first TxFeeEstimationBalanceError $
        checkAndIncludeChange pparams balanceTxOut (txOuts txbodycontent1)

    -- Step 7.

    -- Create the txbody with the final fee and change output. This should work
    -- provided that the fee and change are less than 2^32-1, and so will
    -- fit within the encoding size we picked above when calculating the fee.
    -- Yes this could be an over-estimate by a few bytes if the fee or change
    -- would fit within 2^16-1. That's a possible optimisation.
    let finalTxBodyContent =
          txbodycontent1
            { txFee = fee
            , txOuts = finalTxOuts
            , txReturnCollateral = maybeReturnTxCollateral
            , txTotalCollateral = maybeTotalTxCollateral
            }

    return finalTxBodyContent

data IsEmpty = Empty | NonEmpty
  deriving (Eq, Show)

checkNonNegative
  :: forall era
   . IsEra era
  => Ledger.PParams (LedgerEra era)
  -> TxOut (LedgerEra era)
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) IsEmpty
  -- ^ result of check if txout is empty
checkNonNegative bpparams txout@(TxOut balance) = do
  let outValue@(L.MaryValue coin multiAsset) = balance ^. obtainCommonConstraints (useEra @era) L.valueTxOutL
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
            txout
            (calculateMinimumUTxO bpparams txout)
            coin
    | not isPositiveValue -> Left $ TxBodyErrorBalanceNegative coin multiAsset
    | otherwise -> pure NonEmpty

-- | In the event of spending the exact amount of lovelace and non-ada assets in
-- the specified input(s), this function excludes the change
-- output. Note that this does not save any fees because by default
-- the fee calculation includes a change address for simplicity and
-- we make no attempt to recalculate the tx fee without a change address.
checkAndIncludeChange
  :: forall era
   . IsEra era
  => Ledger.PParams (LedgerEra era)
  -> TxOut (LedgerEra era)
  -> [TxOut (LedgerEra era)]
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) [TxOut (LedgerEra era)]
checkAndIncludeChange pp change@(TxOut changeOutput) rest = do
  isChangeEmpty <- checkNonNegative pp change
  case isChangeEmpty of
    Empty -> pure rest
    NonEmpty -> do
      let coin = changeOutput ^. L.coinTxOutL
      first ((coin &) . uncurry TxBodyErrorAdaBalanceTooSmall) $
        checkMinUTxOValue pp change
      -- We append change at the end so a client can predict the indexes of the outputs.
      pure $ rest <> [change]

checkMinUTxOValue
  :: Ledger.PParams (LedgerEra era)
  -> TxOut (LedgerEra era)
  -> Either (TxOut (LedgerEra era), Coin) ()
  -- ^ @Left (offending txout, minimum required utxo)@ or @Right ()@ when txout is ok
checkMinUTxOValue bpp txout@(TxOut out) = do
  let minUTxO = calculateMinimumUTxO bpp txout
  if out ^. L.coinTxOutL >= minUTxO
    then Right ()
    else Left (txout, minUTxO)

calculateMinimumUTxO
  :: HasCallStack
  => Ledger.PParams (LedgerEra era)
  -> TxOut (LedgerEra era)
  -> L.Coin
calculateMinimumUTxO pp (TxOut txout) =
  let txOutWithMinCoin = L.setMinCoinTxOut pp txout
   in txOutWithMinCoin ^. L.coinTxOutL

-- | Result of evaluating a signed transaction against the current ledger state.
data TxEvaluationResult era = Show (L.Value era) => TxEvaluationResult
  { txEvalFee :: L.Coin
  -- ^ Computed minimum fee for the transaction
  , txEvalExecutionUnits
      :: Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
  -- ^ Per-redeemer execution units or script errors
  , txEvalBalance :: L.Value era
  -- ^ Remaining balance (consumed - produced); mempty when balanced
  }

deriving instance Show (TxEvaluationResult era)

-- | Evaluate top-level scripts, compute the minimum fee, and check the aggregate balance.
-- The fee includes signed sub-transaction budgets and reference scripts at every level.
evaluateTransaction
  :: forall era
   . IsEra era
  => SystemStart
  -- ^ Start time of the blockchain
  -> LedgerEpochInfo
  -- ^ Epoch info for slot/time conversions
  -> L.PParams (LedgerEra era)
  -- ^ Protocol parameters
  -> Set PoolId
  -- ^ Registered stake pools
  -> Map StakeCredential L.Coin
  -- ^ Stake delegation deposits
  -> L.UTxO (LedgerEra era)
  -- ^ UTxO set for the transaction inputs
  -> L.Tx L.TopTx (LedgerEra era)
  -- ^ Signed transaction to evaluate
  -> TxEvaluationResult (LedgerEra era)
evaluateTransaction systemStart epochInfo protocolParams poolIds stakeDelegDeposits utxo tx =
  obtainCommonConstraints (useEra @era) $ do
    let txEvalExecutionUnits =
          evaluateTransactionExecutionUnits systemStart epochInfo protocolParams utxo tx
        evaluatedExUnitsMap =
          Map.fromList
            [ (purpose, toAlonzoExUnits units)
            | (scriptWitnessIndex, Right (_, units)) <- Map.toList txEvalExecutionUnits
            , Just purpose <- [fromScriptWitnessIndex (convert $ useEra @era) scriptWitnessIndex]
            ]
        txWithEvaluatedExUnits =
          tx
            & L.witsTxL
              . L.rdmrsTxWitsL
              %~ \redeemers ->
                L.Redeemers
                  . Map.mapWithKey
                    ( \purpose (datum, oldExUnits) ->
                        (datum, Map.findWithDefault oldExUnits purpose evaluatedExUnitsMap)
                    )
                  $ L.unRedeemers redeemers
        txEvalFee =
          L.setMinFeeTxUtxo protocolParams txWithEvaluatedExUnits utxo
            ^. L.bodyTxL
              . L.feeTxBodyL
        txEvalBalance =
          L.evalBalanceTxBody
            protocolParams
            lookupDelegDeposit
            isRegPool
            utxo
            $ txWithEvaluatedExUnits ^. L.bodyTxL
    TxEvaluationResult{txEvalFee, txEvalExecutionUnits, txEvalBalance}
 where
  isRegPool :: Ledger.KeyHash Ledger.StakePool -> Bool
  isRegPool keyHash = Api.StakePoolKeyHash keyHash `Set.member` poolIds

  lookupDelegDeposit
    :: Ledger.Credential Ledger.Staking -> Maybe L.Coin
  lookupDelegDeposit stakeCred =
    Map.lookup (fromShelleyStakeCredential stakeCred) stakeDelegDeposits

-- | Compute the total balance of the proposed transaction. Ultimately, a valid
-- transaction must be fully balanced, which means that it has a total value
-- of zero.
--
-- Finding the (non-zero) balance of a partially constructed transaction is
-- useful for adjusting a transaction to be fully balanced.
evaluateTransactionBalance
  :: forall era
   . IsEra era
  => Ledger.PParams (LedgerEra era)
  -> Set PoolId
  -> Map StakeCredential L.Coin
  -> L.UTxO (LedgerEra era)
  -> UnsignedTx (LedgerEra era)
  -> L.Value (LedgerEra era)
evaluateTransactionBalance pp poolids stakeDelegDeposits utxo (UnsignedTx unsignedTx) =
  let txbody = unsignedTx ^. L.bodyTxL
   in obtainCommonConstraints (useEra @era) $
        L.evalBalanceTxBody
          pp
          lookupDelegDeposit
          isRegPool
          utxo
          txbody
 where
  isRegPool :: Ledger.KeyHash Ledger.StakePool -> Bool
  isRegPool kh = Api.StakePoolKeyHash kh `Set.member` poolids

  lookupDelegDeposit
    :: Ledger.Credential Ledger.Staking -> Maybe L.Coin
  lookupDelegDeposit stakeCred =
    Map.lookup (fromShelleyStakeCredential stakeCred) stakeDelegDeposits

-- | Build a single-entry UTxO for the first input holding the declared available value at the
-- change address, so the balance can be evaluated without the real UTxO set.
createFakeUTxO
  :: L.EraTxOut era
  => L.Addr
  -- ^ The change address, used as the address of the fake entry.
  -> TxBodyContent era
  -- ^ The transaction body content.
  -> L.Value era
  -- ^ The value available at the inputs, as declared by the caller.
  -> L.UTxO era
createFakeUTxO changeAddress txbodycontent availableValue = do
  let fakeTxOut = L.mkBasicTxOut changeAddress availableValue
  L.UTxO $ Map.fromList [(toShelleyTxIn txin, fakeTxOut) | (txin, _) <- take 1 $ txIns txbodycontent]

-- | Whether the transaction contains any Plutus script witness. The ledger
-- requires collateral only for transactions that run Plutus scripts.
hasPlutusScriptWitnesses
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> Bool
hasPlutusScriptWitnesses txbodycontent =
  not (null $ plutusScriptWitnessIndices txbodycontent)
    || hasSubTransactionRedeemers txbodycontent

-- | Plutus witness indices in the top-level transaction, excluding native scripts.
plutusScriptWitnessIndices
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> [ScriptWitnessIndex]
plutusScriptWitnessIndices txbodycontent =
  obtainCommonConstraints (useEra @era) $ do
    let TxScriptWitnessRequirements _ _ _ redeemers =
          collectTxBodyScriptWitnessRequirements txbodycontent
    map (toScriptIndex $ convert $ useEra @era) $ Map.keys $ L.unRedeemers redeemers

-- | Whether any sub-transaction contains Plutus redeemers.
hasSubTransactionRedeemers
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> Bool
hasSubTransactionRedeemers txbodycontent =
  obtainCommonConstraints (useEra @era) $
    any
      (not . Map.null . L.unRedeemers . (^. L.witsTxL . L.rdmrsTxWitsL))
      (txSubTransactions txbodycontent)

-- | Locate each sub-transaction's Plutus witnesses by its ID and redeemer indices.
subTransactionScriptWitnessIndices
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> Map TxId [ScriptWitnessIndex]
subTransactionScriptWitnessIndices txbodycontent =
  obtainCommonConstraints (useEra @era) $
    Map.fromList
      [ (fromShelleyTxId $ L.txIdTx subTx, map (toScriptIndex $ convert $ useEra @era) $ Map.keys redeemers)
      | subTx <- toList $ txSubTransactions txbodycontent
      , let redeemers = L.unRedeemers $ subTx ^. L.witsTxL . L.rdmrsTxWitsL
      , not $ Map.null redeemers
      ]

-- | Require spending inputs in every transaction; collateral and reference inputs do not count.
checkNonEmptySpendingInputs
  :: forall era
   . IsEra era
  => UnsignedTx (LedgerEra era)
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) ()
checkNonEmptySpendingInputs (UnsignedTx tx) =
  obtainCommonConstraints (useEra @era) $ do
    when (Set.null $ tx ^. L.bodyTxL . L.inputsTxBodyL) $
      Left TxBodyErrorEmptyTopLevelInputs
    case useEra @era of
      ConwayEra -> pure ()
      DijkstraEra ->
        case NonEmpty.nonEmpty
          [ fromShelleyTxId $ L.txIdTx subTx
          | subTx <- toList (tx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL)
          , Set.null (subTx ^. L.bodyTxL . L.inputsTxBodyL)
          ] of
          Nothing -> pure ()
          Just subTxIds -> Left $ TxBodyErrorEmptySubTransactionInputs subTxIds

-- | Inputs spent by both the top-level transaction and a sub-transaction, or by
-- more than one sub-transaction. Reference and collateral inputs are excluded
-- because they are not consumed during successful execution; shared reference
-- inputs are allowed.
getDuplicateSpendingInputs
  :: forall era
   . IsEra era
  => UnsignedTx (LedgerEra era)
  -> Set TxIn
getDuplicateSpendingInputs (UnsignedTx tx) =
  obtainCommonConstraints (useEra @era) $
    let topLevelInputs = tx ^. L.bodyTxL . L.inputsTxBodyL
        subTransactionInputs :: [Set L.TxIn]
        subTransactionInputs = case useEra @era of
          ConwayEra -> []
          DijkstraEra ->
            map (^. L.bodyTxL . L.inputsTxBodyL) $
              toList (tx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL)
        findDuplicateInputs (seen, duplicates) inputs =
          (seen <> inputs, duplicates <> Set.intersection seen inputs)
     in Set.map fromShelleyTxIn
          $ snd
          $ List.foldl' findDuplicateInputs (topLevelInputs, mempty) subTransactionInputs

-- | Require collateral inputs exactly when the transaction or a sub-transaction
-- contains Plutus script witnesses.
checkCollateralInputs
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> Either CollateralError ()
checkCollateralInputs txbodycontent =
  case (hasPlutusScriptWitnesses txbodycontent, null $ txInsCollateral txbodycontent) of
    (True, True) ->
      Left $
        MissingCollateralInputs
          (plutusScriptWitnessIndices txbodycontent)
          (subTransactionScriptWitnessIndices txbodycontent)
    (False, False) -> Left CollateralWithoutPlutusScripts
    _ -> Right ()

-- Calculation taken from validateInsufficientCollateral:
-- https://github.com/input-output-hk/cardano-ledger/blob/389b266d6226dedf3d2aec7af640b3ca4984c5ea/eras/alonzo/impl/src/Cardano/Ledger/Alonzo/Rules/Utxo.hs#L335

-- | Compute the return and total collateral fields of the transaction.
-- Both fields are returned as 'Nothing' if and only if the transaction uses
-- no collateral inputs. A user-provided return collateral output is checked
-- against its minimum UTxO value; user-provided fields are otherwise passed
-- through unvalidated.
--
-- This function does not check whether the transaction actually needs
-- collateral: the ledger requires it only for transactions that run Plutus
-- scripts, and the balancing functions check that before calling this one.
--
-- TODO: Bug Jared to expose a function from the ledger that returns total and
-- return collateral.
calcReturnAndTotalCollateral
  :: forall era
   . Ledger.AlonzoEraPParams (LedgerEra era)
  => IsEra era
  => L.Coin
  -- ^ Fee
  -> Ledger.PParams (LedgerEra era)
  -> [TxIn]
  -- ^ Collateral inputs the initial TxBodyContent
  -> Maybe (TxReturnCollateral (LedgerEra era))
  -- ^ From the initial TxBodyContent
  -> Maybe TxTotalCollateral
  -- ^ From the initial TxBodyContent
  -> AddressInEra era
  -- ^ Change address
  -> L.MaryValue
  -- ^ Total available collateral (can include non-ada)
  -> Either CollateralError (Maybe (TxReturnCollateral (LedgerEra era)), Maybe TxTotalCollateral)
calcReturnAndTotalCollateral _ _ [] _ _ _ _ = Right (Nothing, Nothing)
calcReturnAndTotalCollateral fee pp' _ mTxReturnCollateral mTxTotalCollateral cAddr totalAvailableCollateral = do
  let colPerc = pp' ^. Ledger.ppCollateralPercentageL
      -- We must first figure out how much lovelace we have committed
      -- as collateral and we must determine if we have enough lovelace at our
      -- collateral tx inputs to cover the tx
      totalCollateralLovelace = obtainCommonConstraints (useEra @era) $ L.coin totalAvailableCollateral
      requiredCollateral@(L.Coin reqAmt) = fromIntegral colPerc * fee
      totalCollateral =
        L.rationalToCoinViaCeiling $
          reqAmt % 100
      -- Why * 100? requiredCollateral is the product of the collateral percentage and the tx fee
      -- We choose to multiply 100 rather than divide by 100 to make the calculation
      -- easier to manage. At the end of the calculation we then use % 100 to perform our division
      -- and round the returnCollateral down which has the effect of potentially slightly
      -- overestimating the required collateral.
      L.Coin returnCollateralAmount = totalCollateralLovelace * 100 - requiredCollateral
      returnCollateralAda = L.rationalToCoinViaFloor $ returnCollateralAmount % 100
      returnAdaCollateral :: L.MaryValue = L.inject returnCollateralAda
      -- non-ada collateral is not used, so just return it as is in the return collateral output
      nonAdaCollateral = L.modifyCoin (const mempty) totalAvailableCollateral
      returnCollateral = returnAdaCollateral <> nonAdaCollateral
  case (mTxReturnCollateral, mTxTotalCollateral) of
    (r@(Just (TxReturnCollateral rcTxOut)), t) -> obtainCommonConstraints (useEra @era) $ do
      -- The provided return collateral output is included in the transaction
      -- verbatim, so it must meet its own minimum UTxO value.
      let minReturnUTxO = calculateMinimumUTxO pp' (TxOut rcTxOut)
          rcAda = rcTxOut ^. L.coinTxOutL
      if rcAda < minReturnUTxO
        then Left $ ReturnCollateralBelowMinimumUTxO rcAda minReturnUTxO
        else Right (r, t)
    (Nothing, t@Just{}) -> Right (Nothing, t)
    (Nothing, Nothing)
      | returnCollateralAmount < 0 ->
          Left $ InsufficientCollateral totalCollateralLovelace totalCollateral
      | otherwise -> obtainCommonConstraints (useEra @era) $ do
          let returnCollateralTxOut = L.mkBasicTxOut (toShelleyAddr cAddr) returnCollateral
              minReturnUTxO = calculateMinimumUTxO pp' (TxOut returnCollateralTxOut)
          if
            | returnCollateralAda >= minReturnUTxO ->
                Right
                  ( Just $ TxReturnCollateral returnCollateralTxOut
                  , Just $ TxTotalCollateral totalCollateral
                  )
            | L.isZero nonAdaCollateral ->
                -- The ada left over is too small for a return collateral output, so
                -- use all of the collateral inputs as total collateral instead. The
                -- extra ada is only lost if a Plutus script fails on chain.
                Right (Nothing, Just $ TxTotalCollateral totalCollateralLovelace)
            | otherwise ->
                Left $ ReturnCollateralBelowMinimumUTxO returnCollateralAda minReturnUTxO

-- | Transaction fees can be computed for a proposed transaction based on the
-- expected number of key witnesses (i.e. signatures).
--
-- When possible, use 'calculateMinTxFee', as it provides a more accurate
-- estimate:
evaluateTransactionFee
  :: Ledger.PParams (LedgerEra era)
  -> UnsignedTx (LedgerEra era)
  -> Word
  -- ^ The number of Shelley key witnesses
  -> Word
  -- ^ The number of Byron key witnesses
  -> Int
  -- ^ Reference script size in bytes
  -> L.Coin
evaluateTransactionFee pp (UnsignedTx tx) keywitcount byronwitcount refScriptsSize =
  L.estimateMinFeeTx pp tx (fromIntegral keywitcount) (fromIntegral byronwitcount) refScriptsSize

data FeeCalculationError
  = -- | Updating an existing change output resulted in negative ADA.
    NotEnoughAdaForChangeOutput Coin
  | -- | Creating a new change output would require negative ADA.
    NotEnoughAdaForNewOutput Coin
  | NonAdaAssetsUnbalanced L.MultiAsset
  | -- | @MinUTxONotMet actual required@: an output does not meet the minimum UTxO requirement.
    MinUTxONotMet L.Coin L.Coin
  | FeeCalculationDidNotConverge
  deriving (Show, Eq)

instance Error FeeCalculationError where
  prettyError (NotEnoughAdaForChangeOutput balance) =
    mconcat
      [ "Not enough ADA when updating existing change output. Balance: "
      , pretty balance
      , "\nThis means that the transaction does not have enough ada to cover the fees. The usual solution is to provide more inputs, or inputs with more ada."
      ]
  prettyError (NotEnoughAdaForNewOutput balance) =
    mconcat
      [ "Not enough ADA when creating new change output. Balance: "
      , pretty balance
      , "\nThis means that the transaction does not have enough ada to cover the fees. The usual solution is to provide more inputs, or inputs with more ada."
      ]
  prettyError (NonAdaAssetsUnbalanced multiAsset) =
    mconcat
      [ "Non-ADA assets are unbalanced: "
      , pshow multiAsset
      , "\nThe transaction inputs and minted values do not match the outputs for one or more native tokens."
      ]
  prettyError (MinUTxONotMet actual required) =
    mconcat
      [ "An output does not meet the minimum UTxO requirement."
      , "\nActual ADA in output: " <> pretty actual
      , "\nMinimum required: " <> pretty required
      , "\nThe usual solution is to provide more ADA inputs to cover the minimum UTxO for outputs carrying native tokens."
      ]
  prettyError FeeCalculationDidNotConverge =
    "Fee calculation did not converge after the maximum number of iterations."

-- | Recursively calculate the minimum fee for a transaction and balance it.
--
-- Starting from the provided transaction, this function iteratively adjusts
-- the fee field and output values until the transaction is fully balanced
-- (i.e. @inputs + mint + withdrawals + refunds = outputs + fee + deposits@
-- for all value components: ADA and every native token).
--
-- Before entering the iterative loop the multi-asset balance is checked.
-- Because fee adjustments only affect ADA, a negative multi-asset balance
-- is unrecoverable and the function returns 'NonAdaAssetsUnbalanced'
-- immediately.
--
-- On each iteration the balance is computed via 'evaluateTransactionBalance'
-- and the minimum fee via @calcMinFeeTx@. The function then proceeds based
-- on the following cases, evaluated in order:
--
-- * __Case 1 – Fee converged, balance is zero__: The transaction is fully
--   balanced. Before returning, all top-level outputs are checked against the minimum
--   UTxO requirement ('MinUTxONotMet'). Note: a 'MinUTxONotMet' error at
--   this point typically means that Case 2 distributed surplus multi-assets
--   to an output on a prior iteration but there was not enough ADA surplus
--   to satisfy the increased @coinPerUTxOByte@ requirement for that output.
--   The remedy is to provide additional ADA inputs.
--
-- * __Case 2 – Fee converged, non-zero balance__: There is surplus or
--   deficit ADA, excess multi-assets (e.g. from minting), or both. A new
--   change output is created at the provided change address with the
--   balance and appended to the end of the existing outputs; if a change
--   output already exists it is updated in place. If the resulting change
--   output would have negative ADA, the transaction is unrecoverable and
--   'NotEnoughAdaForChangeOutput' or 'NotEnoughAdaForNewOutput' is returned. Otherwise the function recurses, because
--   the changed output may alter the transaction size and therefore the
--   required fee, and must also satisfy the minimum UTxO
--   (@coinPerUTxOByte@) constraint.
--
-- * __Case 3 – Fee has not converged__: The fee field is set to the newly
--   computed minimum fee and the function recurses.
--
-- The fee has converged when it lies between the minimum fee and the minimum
-- fee plus @4 * txFeePerByte@; a fee outside that range is reset to the
-- minimum (Case 3). The slack stops the minimum fee from alternating when the
-- change output crosses a CBOR integer width boundary (for example 2^32
-- lovelace).
--
-- Reference-script fees include the top-level transaction and its signed
-- sub-transactions. Only the top-level fee and change outputs are adjusted.
--
-- A maximum iteration limit (currently 50) guards against non-termination.
-- If the limit is reached, 'FeeCalculationDidNotConverge' is returned.
calcMinFeeRecursive
  :: forall era
   . HasCallStack
  => IsEra era
  => L.Addr
  -- ^ Change address. Any surplus value (ADA and/or native tokens) is
  -- sent to a new output at this address, appended at the end of the
  -- existing outputs.
  -> UnsignedTx (LedgerEra era)
  -> L.UTxO (LedgerEra era)
  -> L.PParams (LedgerEra era)
  -> Set PoolId
  -- ^ The set of registered stake pools. Pool registrations for pools
  -- already in this set are treated as re-registrations (no deposit
  -- required on the produced side).
  -> Map StakeCredential L.Coin
  -- ^ Deposits for stake credentials being deregistered in this
  -- transaction. These are counted as refunds on the consumed side.
  -> Int
  -- ^ Number of extra key hashes for native scripts
  -> Either FeeCalculationError (UnsignedTx (LedgerEra era))
calcMinFeeRecursive changeAddr unsignedTx utxo pparams poolids stakeDelegDeposits nExtraWitnesses
  -- If multi-assets are non-negative initially, they stay non-negative across
  -- iterations (only ADA and fee change), so check once upfront.
  | multiAssetIsNegative =
      Left $ NonAdaAssetsUnbalanced multiAssets
  | otherwise =
      go maxIterations unsignedTx
 where
  initialBalance = evaluateTransactionBalance pparams poolids stakeDelegDeposits utxo unsignedTx
  multiAssets =
    obtainCommonConstraints (useEra @era) $
      let L.MaryValue _ ma = initialBalance
       in ma
  -- Check whether any native token quantity is negative.
  -- ADA is zeroed out so it doesn't influence the check.
  multiAssetIsNegative =
    obtainCommonConstraints (useEra @era) $
      not (L.pointwise (>=) (L.MaryValue (L.Coin 0) multiAssets) mempty)
  maxIterations :: Int
  maxIterations = 50
  feePerByte :: L.Coin
  feePerByte =
    obtainCommonConstraints (useEra @era)
      $ L.fromCompact . L.unCoinPerByte
      $ pparams ^. L.ppTxFeePerByteL
  -- The change coin's CBOR encoding shrinks by at most 4 bytes (9 to 5 at 2^32).
  feeTolerance :: L.Coin
  feeTolerance = 4 * feePerByte

  go
    :: Int
    -> UnsignedTx (LedgerEra era)
    -> Either FeeCalculationError (UnsignedTx (LedgerEra era))
  go 0 _ = Left FeeCalculationDidNotConverge
  go n unSignTx@(UnsignedTx ledgerTx)
    | isFeeAccepted && L.isZero txBalanceValue = do
        -- Case 1
        let outs = toList $ ledgerTx ^. L.bodyTxL . L.outputsTxBodyL
        mapM_ (checkOutputMinUTxO pparams) outs
        return unSignTx
    | isFeeAccepted = do
        -- Case 2
        balancedOuts <- balanceTxOuts @era changeAddr txBalanceValue unSignTx
        let updatedTx = UnsignedTx (ledgerTx & L.bodyTxL . L.outputsTxBodyL .~ balancedOuts)
        go (n - 1) updatedTx
    | otherwise =
        -- Case 3
        let newTx = UnsignedTx (ledgerTx & L.bodyTxL . L.feeTxBodyL .~ minFee)
         in go (n - 1) newTx
   where
    minFee = obtainCommonConstraints (useEra @era) $ L.calcMinFeeTx utxo pparams def ledgerTx nExtraWitnesses
    txBodyFee = ledgerTx ^. L.bodyTxL . L.feeTxBodyL
    isFeeAccepted = txBodyFee >= minFee && txBodyFee <= minFee + feeTolerance
    txBalanceValue =
      evaluateTransactionBalance pparams poolids stakeDelegDeposits utxo unSignTx

checkOutputMinUTxO
  :: forall era
   . IsEra era
  => Ledger.PParams (LedgerEra era)
  -> L.TxOut (LedgerEra era)
  -> Either FeeCalculationError ()
checkOutputMinUTxO pp out =
  obtainCommonConstraints (useEra @era) $
    let txout = TxOut out
     in case checkMinUTxOValue pp txout of
          Right () -> Right ()
          Left (TxOut offending, minRequired) ->
            Left $ MinUTxONotMet (offending ^. L.coinTxOutL) minRequired

balanceTxOuts
  :: forall era
   . HasCallStack
  => IsEra era
  => L.Addr
  -> L.Value (LedgerEra era)
  -> UnsignedTx (LedgerEra era)
  -> Either FeeCalculationError (Seq.StrictSeq (L.TxOut (LedgerEra era)))
balanceTxOuts changeAddr txBalance (UnsignedTx tx) =
  obtainCommonConstraints (useEra @era) $
    let outs = tx ^. L.bodyTxL . L.outputsTxBodyL
     in case outs of
          rest Seq.:|> lastOut
            | lastOut ^. L.addrTxOutL == changeAddr ->
                -- Update existing change output in place.
                -- We compute the new value before writing it into the TxOut,
                -- because the ledger's TxOut setter throws an exception on
                -- negative values.
                let newValue = (lastOut ^. L.valueTxOutL) <> txBalance
                    changeCoin = L.coin newValue
                 in if changeCoin < 0
                      then Left $ NotEnoughAdaForChangeOutput changeCoin
                      else Right $ rest Seq.:|> (lastOut & L.valueTxOutL .~ newValue)
          _ ->
            -- Append a new change output
            let changeCoin = L.coin txBalance
             in if changeCoin < 0
                  then Left $ NotEnoughAdaForNewOutput changeCoin
                  else Right $ outs Seq.:|> L.mkBasicTxOut changeAddr txBalance

-- Essentially we check for the existence of collateral inputs. If they exist we
-- create a fictitious collateral return output. Why? Because we need to put dummy values
-- to get a fee estimate (i.e we overestimate the fee). The required collateral depends
-- on the tx fee as per the Alonzo spec.
maybeDummyTotalCollAndCollReturnOutput
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> AddressInEra era
  -> (Maybe (TxReturnCollateral (LedgerEra era)), Maybe TxTotalCollateral)
maybeDummyTotalCollAndCollReturnOutput TxBodyContent{txInsCollateral, txReturnCollateral, txTotalCollateral} cAddr =
  if null txInsCollateral
    then (Nothing, Nothing)
    else
      let dummyRetCol =
            TxReturnCollateral
              $ obtainCommonConstraints (useEra @era)
              $ L.mkBasicTxOut (toShelleyAddr cAddr) (L.inject $ L.Coin (2 ^ (64 :: Integer)) - 1)

          dummyTotCol = TxTotalCollateral $ L.Coin (2 ^ (32 :: Integer) - 1)
       in case (txReturnCollateral, txTotalCollateral) of
            (r@Just{}, t@Just{}) -> (r, t)
            (Just retCol, Nothing) -> (Just retCol, Just dummyTotCol)
            (Nothing, Just col) -> (Just dummyRetCol, Just col)
            (Nothing, Nothing) -> (Just dummyRetCol, Just dummyTotCol)

-- | Calculate the partial change - this does not include certificates' deposits
calculatePartialChangeValue
  :: forall era
   . IsEra era
  => L.MaryValue
  -> TxBodyContent (LedgerEra era)
  -> L.MaryValue
calculatePartialChangeValue incoming txbodycontent = do
  let outgoing = newUtxoValue
      mintedValue =
        mconcat
          [ toMaryValue $ policyAssetsToValue pid pAssets
          | (pid, (pAssets, _)) <- Map.toList . unTxMintValue $ txMintValue txbodycontent
          ]
  incoming L.<+> mintedValue L.<+> L.invert outgoing
 where
  newUtxoValue =
    mconcat
      [out ^. obtainCommonConstraints (useEra @era) L.valueTxOutL | (TxOut out) <- txOuts txbodycontent]

substituteExecutionUnits
  :: forall era
   . IsEra era
  => Map ScriptWitnessIndex ExecutionUnits
  -> TxBodyContent (LedgerEra era)
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (TxBodyContent (LedgerEra era))
substituteExecutionUnits
  exUnitsMap
  txbodycontent@TxBodyContent
    { txIns
    , txWithdrawals
    , txCertificates
    , txMintValue
    , txProposalProcedures
    , txVotingProcedures
    } = do
    mappedTxIns <- mapScriptWitnessesTxIns txIns
    mappedWithdrawals <- mapScriptWitnessesWithdrawals txWithdrawals
    mappedMintedVals <- mapScriptWitnessesMinting txMintValue
    mappedTxCertificates <- mapScriptWitnessesCertificates txCertificates
    mappedVotes <- mapScriptWitnessesVotes txVotingProcedures
    mappedProposals <- mapScriptWitnessesProposals txProposalProcedures
    -- Extra required signers are appended after explicit guards and have no
    -- script budgets, so the explicit collection retains its ledger indices.
    mappedGuards <- traverseTxGuardsExecutionUnits substituteGuardUnits (txGuards txbodycontent)

    Right $
      txbodycontent
        & setTxIns mappedTxIns
        & setTxCertificates mappedTxCertificates
        & setTxWithdrawals mappedWithdrawals
        & setTxMintValue mappedMintedVals
        & setTxVotingProcedures mappedVotes
        & setTxProposalProcedures mappedProposals
        & setTxGuards mappedGuards
   where
    substituteGuardUnits index _ = do
      let idx = ScriptWitnessIndexGuarding index
      maybe (Left $ TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap idx exUnitsMap) Right $
        Map.lookup idx exUnitsMap

    substituteExecUnitsTxMint
      :: ScriptWitnessIndex
      -> AnyScriptWitness (LedgerEra era)
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (AnyScriptWitness (LedgerEra era))
    substituteExecUnitsTxMint _ w@AnyScriptWitnessSimple{} = Right w
    substituteExecUnitsTxMint idx (AnyScriptWitnessPlutus psw) =
      AnyScriptWitnessPlutus <$> updateExecUnitsPlutusScriptWitness idx exUnitsMap psw

    substituteExecUnits
      :: ScriptWitnessIndex
      -> AnyWitness (LedgerEra era)
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (AnyWitness (LedgerEra era))
    substituteExecUnits _ w@AnyKeyWitnessPlaceholder = Right w
    substituteExecUnits _ w@AnySimpleScriptWitness{} = Right w
    substituteExecUnits idx (AnyPlutusScriptWitness psw) =
      AnyPlutusScriptWitness <$> updateExecUnitsPlutusScriptWitness idx exUnitsMap psw

    mapScriptWitnessesTxIns
      :: [(TxIn, AnyWitness (LedgerEra era))]
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) [(TxIn, AnyWitness (LedgerEra era))]
    mapScriptWitnessesTxIns txins =
      let mappedScriptWitnesses
            :: [ ( TxIn
                 , Either (TxBodyErrorAutoBalance (LedgerEra era)) (AnyWitness (LedgerEra era))
                 )
               ]
          mappedScriptWitnesses =
            [ (txin, wit')
            | (ix, txin, wit) <- indexTxIns txins
            , let wit' = substituteExecUnits ix wit
            ]
       in traverse
            (\(txIn, eWitness) -> (txIn,) <$> eWitness)
            mappedScriptWitnesses

    mapScriptWitnessesWithdrawals
      :: TxWithdrawals (LedgerEra era)
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (TxWithdrawals (LedgerEra era))
    mapScriptWitnessesWithdrawals txWithdrawals'@(TxWithdrawals _) =
      let mappedWithdrawals
            :: [ ( StakeAddress
                 , L.Coin
                 , Either (TxBodyErrorAutoBalance (LedgerEra era)) (AnyWitness (LedgerEra era))
                 )
               ]
          mappedWithdrawals =
            [ (addr, withdrawal, mappedWitness)
            | (ix, addr, withdrawal, wit) <- indexTxWithdrawals txWithdrawals'
            , let mappedWitness = substituteExecUnits ix wit
            ]
       in TxWithdrawals
            <$> traverse
              (\(sAddr, ll, eWitness) -> (sAddr,ll,) <$> eWitness)
              mappedWithdrawals

    mapScriptWitnessesCertificates
      :: TxCertificates (LedgerEra era)
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (TxCertificates (LedgerEra era))
    mapScriptWitnessesCertificates txCerts@(TxCertificates _) = do
      let mappedScriptWitnesses
            :: [ ( Exp.Certificate (LedgerEra era)
                 , Either
                     (TxBodyErrorAutoBalance (LedgerEra era))
                     (Maybe (AnyWitness (LedgerEra era)))
                 )
               ]
          mappedScriptWitnesses =
            [ case mWit of
                Nothing -> (cert, Right Nothing)
                Just wit ->
                  (cert, Just <$> substituteExecUnits ix wit)
            | (ix, cert, mWit) <- indexTxCertificates txCerts
            ]
      TxCertificates . fromList <$> traverseScriptWitnesses mappedScriptWitnesses

    mapScriptWitnessesMinting
      :: TxMintValue (LedgerEra era)
      -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (TxMintValue (LedgerEra era))
    mapScriptWitnessesMinting txMintValue' = do
      let mappedScriptWitnesses
            :: [ ( PolicyId
                 , Either (TxBodyErrorAutoBalance (LedgerEra era)) (PolicyAssets, AnyScriptWitness (LedgerEra era))
                 )
               ]
          mappedScriptWitnesses =
            [ (policyId, (assets,) <$> substitutedWitness)
            | (ix, policyId, assets, wit) <- indexTxMintValue txMintValue'
            , let substitutedWitness = substituteExecUnitsTxMint ix wit
            ]
          -- merge map values, wit1 == wit2 will always hold
          mergeValues (assets1, wit1) (assets2, _wit2) = (assets1 <> assets2, wit1)
      final <- Map.fromListWith mergeValues <$> traverseScriptWitnesses mappedScriptWitnesses
      pure $ TxMintValue final

    mapScriptWitnessesVotes
      :: Maybe (TxVotingProcedures (LedgerEra era))
      -> Either
           (TxBodyErrorAutoBalance (LedgerEra era))
           (TxVotingProcedures (LedgerEra era))
    mapScriptWitnessesVotes Nothing = return $ TxVotingProcedures (L.VotingProcedures mempty) mempty
    mapScriptWitnessesVotes (Just v@(TxVotingProcedures vProcedures _)) = do
      let eSubstitutedExecutionUnits =
            [ (vote, updatedWitness)
            | (ix, vote, wit) <- indexTxVotingProcedures v
            , let updatedWitness = substituteExecUnits ix wit
            ]

      substitutedExecutionUnits <- traverseScriptWitnesses eSubstitutedExecutionUnits

      return
        (TxVotingProcedures vProcedures (fromList substitutedExecutionUnits))

    mapScriptWitnessesProposals
      :: Maybe (TxProposalProcedures (LedgerEra era))
      -> Either
           (TxBodyErrorAutoBalance (LedgerEra era))
           (TxProposalProcedures (LedgerEra era))
    mapScriptWitnessesProposals Nothing = return $ TxProposalProcedures OMap.empty
    mapScriptWitnessesProposals (Just proposals) = do
      let indexed = indexWitnessedTxProposalProcedures proposals
          eSubstitutedExecutionUnits =
            [ (p, updatedWit)
            | (p, (i, wit)) <- indexed
            , let updatedWit = substituteExecUnits i wit
            ]
      substitutedExecutionUnits <- traverseScriptWitnesses eSubstitutedExecutionUnits
      pure $
        mkTxProposalProcedures substitutedExecutionUnits

updateExecUnitsPlutusScriptWitness
  :: ScriptWitnessIndex
  -> Map ScriptWitnessIndex ExecutionUnits
  -> AnyPlutusScriptWitness lang purpose era
  -> Either (TxBodyErrorAutoBalance era) (AnyPlutusScriptWitness lang purpose era)
updateExecUnitsPlutusScriptWitness idx exUnitsMap psw =
  case Map.lookup idx exUnitsMap of
    Nothing ->
      Left $ TxBodyErrorScriptWitnessIndexMissingFromExecUnitsMap idx exUnitsMap
    Just exunits ->
      Right $
        updatePlutusScriptWitnessExecutionUnits exunits psw

collectTxBodyScriptWitnesses
  :: forall era
   . IsEra era
  => TxBodyContent (LedgerEra era)
  -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
collectTxBodyScriptWitnesses
  body@TxBodyContent
    { txIns
    , txWithdrawals
    , txCertificates
    , txMintValue
    , txVotingProcedures
    , txProposalProcedures
    } =
    concat
      [ scriptWitnessesTxIns txIns
      , scriptWitnessesWithdrawals txWithdrawals
      , scriptWitnessesCertificates txCertificates
      , scriptWitnessesMinting txMintValue
      , maybe [] scriptWitnessesVoting txVotingProcedures
      , maybe [] scriptWitnessesProposing txProposalProcedures
      , scriptWitnessesGuarding (bodyGuardEntries body)
      ]
   where
    scriptWitnessesTxIns
      :: [(TxIn, AnyWitness (LedgerEra era))]
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesTxIns txIns' =
      List.nub
        [ (ix, wit)
        | (ix, _, Just wit@AnyScriptWitnessPlutus{}) <- fmap toAnyScriptWitness <$> indexTxIns txIns'
        ]

    scriptWitnessesWithdrawals
      :: TxWithdrawals (LedgerEra era)
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesWithdrawals txw =
      List.nub
        [ (ix, wit)
        | (ix, _, _, Just wit@AnyScriptWitnessPlutus{}) <- fmap toAnyScriptWitness <$> indexTxWithdrawals txw
        ]
    -- Unlike the other categories, this intentionally collects simple script
    -- witnesses as well as Plutus ones, so that a script-witnessed certificate
    -- is never reported as unwitnessed.
    scriptWitnessesCertificates
      :: TxCertificates (LedgerEra era)
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesCertificates txc =
      List.nub
        [ (ix, wit)
        | (ix, _, Just anyWit) <- indexTxCertificates txc
        , Just wit <- [toAnyScriptWitness anyWit]
        ]

    scriptWitnessesMinting
      :: TxMintValue (LedgerEra era)
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesMinting txMintValue' =
      List.nub
        [ (ix, wit)
        | (ix, _, _, wit@AnyScriptWitnessPlutus{}) <-
            indexTxMintValue txMintValue'
        ]

    scriptWitnessesVoting
      :: TxVotingProcedures (LedgerEra era)
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesVoting txv =
      List.nub
        [ (ix, wit)
        | (ix, _, Just wit@AnyScriptWitnessPlutus{}) <-
            fmap toAnyScriptWitness <$> indexTxVotingProcedures txv
        ]

    scriptWitnessesProposing
      :: TxProposalProcedures (LedgerEra era)
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesProposing txp =
      List.nub
        [ (ix, wit)
        | (_, (ix, Just wit@AnyScriptWitnessPlutus{})) <-
            (fmap . fmap) toAnyScriptWitness <$> indexWitnessedTxProposalProcedures txp
        ]

    scriptWitnessesGuarding
      :: [(L.Credential L.Guard, Maybe (ScriptGuardWitness (LedgerEra era)))]
      -> [(ScriptWitnessIndex, Exp.AnyScriptWitness (LedgerEra era))]
    scriptWitnessesGuarding guards =
      [ (ScriptWitnessIndexGuarding index, witness)
      | (index, (_, Just guardWitness)) <- zip [0 ..] guards
      , Just witness <- [toAnyScriptWitness (scriptGuardWitnessToAnyWitness guardWitness)]
      ]

toAnyScriptWitness :: AnyWitness era -> Maybe (Exp.AnyScriptWitness era)
toAnyScriptWitness AnyKeyWitnessPlaceholder = Nothing
toAnyScriptWitness (AnySimpleScriptWitness ssw) = Just $ AnyScriptWitnessSimple ssw
toAnyScriptWitness (AnyPlutusScriptWitness psw) = Just $ AnyScriptWitnessPlutus psw

traverseScriptWitnesses
  :: [(a, Either (TxBodyErrorAutoBalance (LedgerEra era)) b)]
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) [(a, b)]
traverseScriptWitnesses =
  traverse (\(item, eRes) -> eRes >>= (\res -> Right (item, res)))

-- | Index transaction inputs ordered by TxIn
-- Please note that the result can contain also 'KeyWitness'es.
-- See section 4.1 of https://github.com/intersectmbo/cardano-ledger/releases/latest/download/alonzo-ledger.pdf
indexTxIns
  :: [(TxIn, AnyWitness (LedgerEra era))]
  -> [(ScriptWitnessIndex, TxIn, AnyWitness (LedgerEra era))]
indexTxIns txins =
  [ (ScriptWitnessIndexTxIn ix, txIn, witness)
  | (ix, (txIn, witness)) <- zip [0 ..] $ orderTxIns txins
  ]
 where
  -- This relies on the TxId Ord instance being consistent with the
  -- Ledger.TxId Ord instance via the toShelleyTxId conversion
  -- This is checked by prop_ord_distributive_TxId
  orderTxIns :: [(TxIn, v)] -> [(TxIn, v)]
  orderTxIns = sortBy (compare `on` fst)

-- | Index the withdrawals with witnesses in the order of stake addresses.
-- See section 4.1 of https://github.com/intersectmbo/cardano-ledger/releases/latest/download/alonzo-ledger.pdf
indexTxWithdrawals
  :: TxWithdrawals era
  -> [(ScriptWitnessIndex, StakeAddress, L.Coin, AnyWitness era)]
indexTxWithdrawals (TxWithdrawals withdrawals) =
  [ (ScriptWitnessIndexWithdrawal ix, addr, coin, witness)
  | (ix, (addr, coin, witness)) <- zip [0 ..] (orderStakeAddrs withdrawals)
  ]
 where
  -- This relies on the StakeAddress Ord instance being consistent with the
  -- Shelley.RewardAcnt Ord instance via the toShelleyStakeAddr conversion
  -- This is checked by prop_ord_distributive_StakeAddress
  orderStakeAddrs :: [(StakeAddress, x, v)] -> [(StakeAddress, x, v)]
  orderStakeAddrs = sortBy (compare `on` (\(k, _, _) -> k))

-- | Index certificates by the order they appear in the transaction, including
-- both witnessed and unwitnessed certs. See 'indexCertificatesWith' for which
-- certificate types are unwitnessed.
--
-- See section 4.1 of https://github.com/intersectmbo/cardano-ledger/releases/latest/download/alonzo-ledger.pdf
indexTxCertificates
  :: TxCertificates (LedgerEra era)
  -> [ ( ScriptWitnessIndex
       , Exp.Certificate (LedgerEra era)
       , Maybe (AnyWitness (LedgerEra era))
       )
     ]
indexTxCertificates (TxCertificates certsWits) =
  indexCertificatesWith $ toList certsWits

-- | Index the assets with witnesses in the order of policy ids.
-- See section 4.1 of https://github.com/intersectmbo/cardano-ledger/releases/latest/download/alonzo-ledger.pdf
indexTxMintValue
  :: TxMintValue era
  -> [ ( ScriptWitnessIndex
       , PolicyId
       , PolicyAssets
       , AnyScriptWitness era
       )
     ]
indexTxMintValue (TxMintValue policiesWithAssets) =
  [ (ScriptWitnessIndexMint ix, policyId, assets, witness)
  | (ix, (policyId, (assets, witness))) <- zip [0 ..] $ toList policiesWithAssets
  ]

-- | Index voting procedures by the order of the votes ('Ord').
indexTxVotingProcedures
  :: TxVotingProcedures era
  -> [ ( ScriptWitnessIndex
       , L.Voter
       , AnyWitness era
       )
     ]
indexTxVotingProcedures (TxVotingProcedures vProcedures sWitMap) =
  [ (ScriptWitnessIndexVoting $ fromIntegral index, vote, scriptWitness)
  | let allVoteMap = L.unVotingProcedures vProcedures
  , (vote, scriptWitness) <- toList sWitMap
  , index <- maybeToList $ Map.lookupIndex vote allVoteMap
  ]

-- | Index proposal procedures by their order ('Ord').
indexWitnessedTxProposalProcedures
  :: forall era
   . IsEra era
  => TxProposalProcedures (LedgerEra era)
  -> [ ( L.ProposalProcedure (LedgerEra era)
       , (ScriptWitnessIndex, AnyWitness (LedgerEra era))
       )
     ]
indexWitnessedTxProposalProcedures (TxProposalProcedures proposals) = do
  let allProposalsList = zip [0 ..] $ obtainCommonConstraints (useEra @era) $ toList proposals
  [ (proposal, (ScriptWitnessIndexProposing ix, anyWitness))
    | (ix, (proposal, anyWitness)) <- allProposalsList
    ]

toUnsigned :: forall era. Era era -> L.Tx L.TopTx (LedgerEra era) -> UnsignedTx (LedgerEra era)
toUnsigned e tx =
  obtainCommonConstraints e $
    UnsignedTx tx

-- | Compute the 'ExecutionUnits' required for each top-level redeemer.
--
-- In Dijkstra, the top-level script contexts include the sub-transactions, so
-- top-level guards can inspect their contents. Results are indexed within the
-- top-level transaction; sub-transaction budgets are not returned or modified.
evaluateTransactionExecutionUnits
  :: forall era
   . IsEra era
  => SystemStart
  -> LedgerEpochInfo
  -> L.PParams (LedgerEra era)
  -> L.UTxO (LedgerEra era)
  -> L.Tx L.TopTx (LedgerEra era)
  -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
evaluateTransactionExecutionUnits systemstart epochInfo pp utxo tx =
  obtainCommonConstraints (useEra @era) $
    case useEra @era of
      ConwayEra ->
        fromLedgerScriptExUnitsMap $
          L.evalTxExUnitsWithLogs pp tx utxo ledgerEpochInfo systemstart
      DijkstraEra
        | not (null $ tx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL) ->
            evaluateDijkstraTransactionExecutionUnits systemstart epochInfo pp utxo tx
        | otherwise ->
            fromLedgerScriptExUnitsMap $
              L.evalTxExUnitsWithLogs pp tx utxo ledgerEpochInfo systemstart
 where
  LedgerEpochInfo ledgerEpochInfo = epochInfo

  fromLedgerScriptExUnitsMap
    :: L.AlonzoEraScript (LedgerEra era)
    => Map
         (L.PlutusPurpose L.AsIx (LedgerEra era))
         (Either (L.TransactionScriptFailure (LedgerEra era)) (EvalTxExecutionUnitsLog, L.ExUnits))
    -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
  fromLedgerScriptExUnitsMap exmap =
    fromList
      [ ( obtainCommonConstraints (useEra @era) $ toScriptIndex (convert useEra) rdmrptr
        , bimap fromAlonzoScriptExecutionError (second fromAlonzoExUnits) exunitsOrFailure
        )
      | (rdmrptr, exunitsOrFailure) <- toList exmap
      ]

  fromAlonzoScriptExecutionError
    :: L.AlonzoEraScript (LedgerEra era)
    => L.TransactionScriptFailure (LedgerEra era)
    -> ScriptExecutionError
  fromAlonzoScriptExecutionError =
    \case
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
        ScriptErrorRedeemerPointsToUnknownScriptHash
          $ obtainCommonConstraints (useEra @era)
          $ toScriptIndex (convert useEra) rdmrPtr
      -- This should not occur while using cardano-cli because we zip together
      -- the Plutus script and the use site (txin, certificate etc). Therefore
      -- the redeemer pointer will always point to a Plutus script.
      L.MissingScript indexOfScriptWitnessedItem resolveable ->
        let scriptWitnessedItemIndex = obtainCommonConstraints (useEra @era) $ toScriptIndex (convert useEra) indexOfScriptWitnessedItem
         in ScriptErrorMissingScript
              scriptWitnessedItemIndex
              $ obtainCommonConstraints (useEra @era)
              $ ResolvablePointers (convert useEra)
              $ Map.map extractScriptBytesAndLanguage resolveable
      L.NoCostModelInLedgerState l -> ScriptErrorMissingCostModel l
      L.ContextError e ->
        obtainCommonConstraints (useEra @era) $ ScriptErrorTranslationError e

-- | Evaluate top-level redeemers with the sub-transaction information required
-- by Dijkstra guards. The ledger evaluator currently supplies an empty map of
-- sub-transaction TxInfoResults; use mkStAnnTx to prepare those results from the
-- transaction, UTxO, protocol parameters and time information instead.
--
-- Construct each top-level script context separately so a missing script, cost
-- model or translation failure is reported for its own redeemer. Iterating the
-- redeemer map also preserves errors for pointers that do not identify a script.
evaluateDijkstraTransactionExecutionUnits
  :: SystemStart
  -> LedgerEpochInfo
  -> L.PParams L.DijkstraEra
  -> L.UTxO L.DijkstraEra
  -> L.Tx L.TopTx L.DijkstraEra
  -> Map ScriptWitnessIndex (Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits))
evaluateDijkstraTransactionExecutionUnits systemstart (LedgerEpochInfo epochInfo) pp utxo tx =
  fromList
    [ ( toScriptIndex (convert DijkstraEra) pointer
      , makeContext pointer redeemer >>= evaluatePlutusScriptExecutionUnits maxBudget
      )
    | (pointer, (redeemer, _)) <- Map.toList $ L.unRedeemers (tx ^. L.witsTxL . L.rdmrsTxWitsL)
    ]
 where
  -- Allow each script to run up to the protocol limit while measuring its actual
  -- execution cost, rather than using its current declared budget.
  maxBudget = pp ^. L.ppMaxTxExUnitsL
  -- Annotate the transaction and its sub-transactions using the supplied ledger
  -- data. The empty cache starts script resolution without previously cached scripts.
  txWithScriptContexts = L.mkStAnnTx @L.DijkstraEra epochInfo systemstart pp utxo mempty tx
  -- Use those annotations to assemble the shared top-level transaction information,
  -- including the sub-transaction TxInfoResults that Dijkstra guards can inspect.
  ledgerTxInfo = makeDijkstraLedgerTxInfo systemstart (LedgerEpochInfo epochInfo) pp utxo txWithScriptContexts
  -- Partially apply the context builder so every redeemer shares the script lookups
  -- and transaction information. The loop above supplies each pointer and redeemer,
  -- then evaluates its script if context construction succeeds; otherwise it records
  -- the context error at that redeemer's index.
  makeContext = makeDijkstraRedeemerContext pp txWithScriptContexts ledgerTxInfo

-- | Construct a top-level redeemer's context, reporting script resolution, cost
-- model and translation failures for that redeemer. Partial application shares
-- the script lookups and transaction information across all redeemers.
makeDijkstraRedeemerContext
  :: L.PParams L.DijkstraEra
  -> Dijkstra.DijkstraStAnnTx L.TopTx L.DijkstraEra
  -> L.LedgerTxInfo L.TopTx L.DijkstraEra
  -> L.PlutusPurpose L.AsIx L.DijkstraEra
  -- ^ Redeemer pointer: the script purpose and its index in the top-level transaction.
  -> L.Data L.DijkstraEra
  -- ^ Redeemer data supplied to the script identified by the pointer.
  -> Either ScriptExecutionError Plutus.PlutusWithContext
makeDijkstraRedeemerContext pp txWithScriptContexts ledgerTxInfo pointer redeemer = do
  -- Step 1: Find what this redeemer is for (spending, guarding, etc.). Convert
  -- its pointer to an API index for errors, and reject pointers with no purpose.
  let index = toScriptIndex (convert DijkstraEra) pointer
  (purpose, maybeScript, _) <-
    Map.lookup pointer scriptsByPointer ?! ScriptErrorRedeemerPointsToUnknownScriptHash index
  -- Step 2: Require the script for that purpose. A known purpose can still have
  -- a missing script; include the available pointer information in that error.
  script <- maybeScript ?! ScriptErrorMissingScript index resolvablePointers
  -- Step 3: Read the script's Plutus language and prepare it to run under the
  -- transaction's protocol version.
  let language = plutusScriptLanguage script
      runnable = L.mkSupportedPlutusRunnable (L.pvMajor $ pp ^. L.ppProtocolVersionL) script
  -- Step 4: Find a valid cost model for that language, or report its absence.
  costModel <-
    Map.lookup language costModels ?! ScriptErrorMissingCostModel language
  -- Step 5: Build the script's arguments and context from its purpose, redeemer
  -- and transaction information. Convert translation errors to API errors.
  -- Return the prepared context; the caller evaluates the script afterward.
  first (ScriptErrorTranslationError @DijkstraEra) $
    mkPlutusWithContext runnable purpose ledgerTxInfo txInfoResult redeemer maxBudget costModel
 where
  -- Shared evaluation settings and transaction information used in steps 3-5.
  maxBudget = pp ^. L.ppMaxTxExUnitsL
  costModels = costModelsValid $ pp ^. L.ppCostModelsL
  txInfoResult = L.mkTxInfoResult ledgerTxInfo
  -- Available scripts and the purposes requiring them, taken from the annotation.
  L.ScriptsProvided scriptsProvided = L.scriptsProvidedStAnnTx @L.DijkstraEra txWithScriptContexts
  L.AlonzoScriptsNeeded scriptsNeeded = L.scriptsNeededStAnnTx @L.DijkstraEra txWithScriptContexts
  -- Lookup for steps 1-2: redeemer pointer -> (purpose, optional script, script hash).
  -- Keep entries whose script is missing so step 2 can report them explicitly.
  scriptsByPointer =
    Map.fromList
      [ ( L.hoistPlutusPurpose toAsIx purpose
        , (purpose, lookupPlutusScript scriptHash scriptsProvided, scriptHash)
        )
      | (purpose, scriptHash) <- scriptsNeeded
      ]
  -- Diagnostic version of the same lookup, used only for a missing-script error.
  resolvablePointers =
    ResolvablePointers (convert DijkstraEra) $
      Map.map
        ( \(purpose, script, scriptHash) -> extractScriptBytesAndLanguage (L.hoistPlutusPurpose toAsItem purpose, script, scriptHash)
        )
        scriptsByPointer

-- | Prepare the information used to construct top-level Plutus script contexts.
-- Include each sub-transaction's TxInfoResult so Dijkstra guards can inspect it,
-- and resolve the scripts used by the top-level transaction for context translation.
makeDijkstraLedgerTxInfo
  :: SystemStart
  -> LedgerEpochInfo
  -> L.PParams L.DijkstraEra
  -> L.UTxO L.DijkstraEra
  -> Dijkstra.DijkstraStAnnTx L.TopTx L.DijkstraEra
  -> L.LedgerTxInfo L.TopTx L.DijkstraEra
makeDijkstraLedgerTxInfo systemstart (LedgerEpochInfo epochInfo) pp utxo txWithScriptContexts =
  L.LedgerTxInfo
    { L.ltiProtVer = protVer
    , L.ltiEpochInfo = epochInfo
    , L.ltiSystemStart = systemstart
    , L.ltiUTxO = utxo
    , L.ltiTx = Dijkstra.dsattTx txWithScriptContexts
    , L.ltiScriptsUsed = scriptsUsed
    , L.ltiScriptHashesUsed = L.toScriptHashByPurpose scriptsUsed
    , L.ltiLevelTxInfo =
        L.LedgerTopTxInfo $
          Map.fromList
            [ (L.txIdTx (Dijkstra.dsastTx subTx), Dijkstra.dsastTxInfoResult subTx)
            | subTx <- L.subTransactionsStAnnTx @L.DijkstraEra txWithScriptContexts
            ]
    }
 where
  protVer = pp ^. L.ppProtocolVersionL
  -- Start with an empty runnable-script cache; resolve scripts from the supplied
  -- witnesses and reference inputs. The returned cache is not needed here.
  (_, scriptsUsed) =
    resolveNeededPlutusScriptsWithPurpose
      protVer
      (L.scriptsProvidedStAnnTx @L.DijkstraEra txWithScriptContexts)
      (L.scriptsNeededStAnnTx @L.DijkstraEra txWithScriptContexts)
      mempty

-- | Estimate execution units for a script whose ledger context is already prepared.
-- The maximum transaction budget is only an execution limit: evaluation fails if
-- the script exhausts it. On success, return the units actually consumed, not the
-- maximum budget. Use this limit instead of the script's declared budget, which
-- may be zero during construction. Return evaluation logs alongside the measured
-- units, and retain the logs and context when reporting an evaluation failure.
evaluatePlutusScriptExecutionUnits
  :: L.ExUnits
  -- ^ Execution limit from the protocol parameters, not the estimated cost.
  -> Plutus.PlutusWithContext
  -> Either ScriptExecutionError (EvalTxExecutionUnitsLog, ExecutionUnits)
evaluatePlutusScriptExecutionUnits maxBudget context =
  let budgeted = context{Plutus.pwcExUnits = maxBudget}
      (logs, result) = Plutus.evaluatePlutusWithContext PlutusApi.Verbose budgeted
   in case result of
        Left err ->
          Left
            $ ScriptErrorEvaluationFailed
            $ DebugPlutusFailure err budgeted maxBudget logs
        Right budget ->
          case exBudgetToExUnits budget of
            Nothing -> Left ScriptErrorExecutionUnitsOverflow
            Just units -> Right (logs, fromAlonzoExUnits units)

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
  => IsEra era
  => SystemStart
  -> LedgerEpochInfo
  -> L.PParams (LedgerEra era)
  -> Set PoolId
  -- ^ The set of registered stake pools, being
  --   unregistered in this transaction.
  -> Map StakeCredential L.Coin
  -- ^ The map of all deposits for stake credentials that are being
  --   unregistered in this transaction
  -> L.UTxO (LedgerEra era)
  -- ^ The transaction inputs (including reference and collateral ones), not the entire 'UTxO'.
  -> TxBodyContent (LedgerEra era)
  -> AddressInEra era
  -- ^ Change address
  -> Maybe Word
  -- ^ Override key witnesses
  -> Either
       (TxBodyErrorAutoBalance (LedgerEra era))
       (UnsignedTx (LedgerEra era), TxBodyContent (LedgerEra era))
makeTransactionBodyAutoBalance
  systemstart
  history
  pp
  poolids
  stakeDelegDeposits
  utxo
  txbodycontent
  changeaddr
  mnkeys = do
    -- Plutus scripts require collateral; transactions without them must omit it.
    -- To make a transaction fail once a UTxO is spent, add that UTxO as a reference input.
    first TxBodyErrorCollateral $
      checkCollateralInputs txbodycontent
    -- Our strategy is to:
    -- 1. evaluate all the scripts to get the exec units, update with ex units
    -- 2. figure out the overall min fees
    -- 3. update tx with fees
    -- 4. balance the transaction and update tx change output

    txbodyForChange <-
      first TxBodyErrorMakeUnsignedTx $
        makeUnsignedTx
          useEra
          txbodycontent

    checkNonEmptySpendingInputs txbodyForChange
    let requiredInputs = getAllTxInputs txbodyForChange
        missingInputs = Set.fromList requiredInputs Set.\\ Set.map fromShelleyTxIn (Map.keysSet $ L.unUTxO utxo)
    unless (Set.null missingInputs) $ Left $ TxBodyErrorMissingInputs missingInputs
    let duplicateInputs = getDuplicateSpendingInputs txbodyForChange
    unless (Set.null duplicateInputs) $ Left $ TxBodyErrorDuplicateSpendingInputs duplicateInputs

    -- Check the balance before constructing the TxOut. L.mkBasicTxOut calls toCompact, which throws an irrecoverable
    -- error on negative Coin values, so checkNonNegative would never get to return Left for the negative case.
    initialChangeTxOutValue :: Ledger.Value (LedgerEra era) <- do
      let val = evaluateTransactionBalance pp poolids stakeDelegDeposits utxo txbodyForChange
          L.MaryValue initialCoin initialMultiAsset = obtainCommonConstraints (useEra @era) val
      val
        <$ unless
          (obtainCommonConstraints (useEra @era) $ L.pointwise (>=) val mempty)
          (throwError $ TxBodyErrorBalanceNegative initialCoin initialMultiAsset)

    let initialChangeTxOut :: TxOut (LedgerEra era) =
          obtainCommonConstraints (useEra @era) $
            TxOut (L.mkBasicTxOut (toShelleyAddr changeaddr) initialChangeTxOutValue)

    -- Initial change is only used for execution units evaluation, so we don't require minimum UTXO requirement
    -- to be satisfied at this point
    _ <- checkNonNegative pp initialChangeTxOut

    -- Tx body used only for evaluating execution units. Because txout exact
    -- values do not matter much here, we are using an initial change value,
    -- which is slightly overestimated, because it does not include fee or
    -- scripts execution costs.
    -- TODO: The txbody is made (leder tx) so this
    -- is where the execution units map is made
    UnsignedTx txbody <-
      first TxBodyErrorMakeUnsignedTx $
        makeUnsignedTx
          useEra
          ( txbodycontent
              & modTxOuts
                (<> [initialChangeTxOut])
          )
    -- A top-level V4 guard needs every sub-transaction's context. Report a
    -- missing script by hash before context translation can fail at the guard.
    () <- case useEra @era of
      ConwayEra -> pure ()
      DijkstraEra -> checkSubTransactionScripts utxo txbody

    let exUnitsMapWithLogs =
          evaluateTransactionExecutionUnits
            systemstart
            history
            pp
            utxo
            txbody

    let exUnitsMap = Map.map (fmap snd) exUnitsMapWithLogs

    exUnitsMap' <-
      case Map.mapEither id exUnitsMap of
        (failures, exUnitsMap')
          -- A ScriptInvalid transaction may fail only in a signed sub-transaction.
          -- Check all scripts after the top-level fee and change have been finalized.
          | txScriptValidity txbodycontent == ScriptInvalid
          , not (null $ txSubTransactions txbodycontent)
          , Map.null failures ->
              pure exUnitsMap'
          | otherwise ->
              handleExUnitsErrors
                (txScriptValidity txbodycontent)
                failures
                exUnitsMap'

    -- Update only the unsigned top-level transaction's budgets. Changing the
    -- execution units of a signed sub-transaction would change its script-integrity
    -- hash and invalidate its signatures. Check the existing sub-transaction
    -- budgets against the final transaction context below instead.
    txbodycontent1 <-
      substituteExecutionUnits exUnitsMap' txbodycontent

    -- Make a txbody that we will use for calculating the fees. For the purpose
    -- of fees we just need to make a txbody of the right size in bytes. We
    -- do not need the right values for the fee. We use "big enough" value
    -- for the fee and set so that the CBOR encoding size of the tx will be
    -- big enough to cover the size of the final output and fee. Yes this
    -- means this current code will only work for final fee of less than
    -- around 4000 ada (2^32-1 lovelace).
    let maxLovelaceFee = L.Coin (2 ^ (32 :: Integer) - 1)
    -- Make a txbody that we will use for calculating the fees.
    let (maybeDummyReturnTxCollateral, maybeDummyTotalTxCollateral) = maybeDummyTotalCollAndCollReturnOutput txbodycontent changeaddr
    txbody1 <-
      first TxBodyErrorMakeUnsignedTx $
        makeUnsignedTx
          useEra
          txbodycontent1
            { txFee = maxLovelaceFee
            , txReturnCollateral = maybeDummyReturnTxCollateral
            , txTotalCollateral = maybeDummyTotalTxCollateral
            , txOuts =
                txOuts txbodycontent
                  <> [initialChangeTxOut]
            }

    -- NB: This has the potential to over estimate the fees because estimateTransactionKeyWitnessCount
    -- makes the conservative assumption that all inputs are from distinct
    -- addresses.
    let nkeys =
          fromMaybe
            (estimateTransactionKeyWitnessCount txbodycontent1)
            mnkeys
        fee = calculateMinTxFee pp utxo txbody1 nkeys
        totalPotentialCollateral =
          mconcat
            [ (txOut ^. obtainCommonConstraints (useEra @era) L.valueTxOutL :: L.MaryValue)
            | let collInputs = txInsCollateral txbodycontent
            , collTxIn <- collInputs
            , Just txOut <- pure $ Map.lookup (toShelleyTxIn collTxIn) (L.unUTxO utxo)
            ]
    (maybeReturnTxCollateral, maybeTotalTxCollateral) <-
      either (throwError . TxBodyErrorCollateral) pure
        $ obtainCommonConstraints (useEra @era)
        $ calcReturnAndTotalCollateral
          fee
          pp
          (txInsCollateral txbodycontent)
          (txReturnCollateral txbodycontent)
          (txTotalCollateral txbodycontent)
          changeaddr
          totalPotentialCollateral

    -- Make a txbody for calculating the balance. For this the size of the tx
    -- does not matter, instead it's just the values of the fee and outputs.
    -- Here we do not want to start with any change output, since that's what
    -- we need to calculate.
    txbody2 <-
      first TxBodyErrorMakeUnsignedTx $
        makeUnsignedTx
          useEra
          txbodycontent1
            { txFee = fee
            , txReturnCollateral = maybeReturnTxCollateral
            , txTotalCollateral = maybeTotalTxCollateral
            }

    obtainCommonConstraints (useEra @era) $ do
      let balance :: L.MaryValue = evaluateTransactionBalance pp poolids stakeDelegDeposits utxo txbody2
          adaBalance = getAda (useEra @era) balance
      when (adaBalance < 0)
        $ Left
        $ BalanceIsNegative adaBalance txbodyForChange

      let
        -- The multiasset output of evaluateTransactionBalance will be negative when
        -- minting a multiasset. Therefore we must make the multiasset balance positive
        balanceTxOut :: TxOut (LedgerEra era) =
          obtainCommonConstraints (useEra @era) $
            TxOut (L.mkBasicTxOut (toShelleyAddr changeaddr) balance)
      first (uncurry TxBodyErrorMinUTxONotMet)
        . mapM_ (checkMinUTxOValue pp)
        $ txOuts txbodycontent1

      -- check if change meets txout criteria, and include if non-zero
      finalTxOuts <- checkAndIncludeChange pp balanceTxOut (txOuts txbodycontent1)

      -- TODO: we could add the extra fee for the CBOR encoding of the change,
      -- now that we know the magnitude of the change: i.e. 1-8 bytes extra.
      -- The txbody with the final fee and change output. This should work
      -- provided that the fee and change are less than 2^32-1, and so will
      -- fit within the encoding size we picked above when calculating the fee.
      -- Yes this could be an over-estimate by a few bytes if the fee or change
      -- would fit within 2^16-1. That's a possible optimisation.
      let finalTxBodyContent =
            txbodycontent1
              { txFee = fee
              , txOuts = finalTxOuts
              , txReturnCollateral = maybeReturnTxCollateral
              , txTotalCollateral = maybeTotalTxCollateral
              }
      txbody3 <-
        first TxBodyErrorMakeUnsignedTx $
          makeUnsignedTx
            useEra
            finalTxBodyContent
      -- GHC 9.6 needs the unit pattern to determine the result type.
      () <- case useEra @era of
        ConwayEra -> pure ()
        DijkstraEra ->
          validateDijkstraSubTransactions systemstart history pp poolids stakeDelegDeposits utxo txbody3
      return
        (txbody3, finalTxBodyContent)

-- | Check that the batch supplies every script required by a signed
-- sub-transaction, including native scripts, which have no redeemers.
checkSubTransactionScripts
  :: L.UTxO L.DijkstraEra
  -> L.Tx L.TopTx L.DijkstraEra
  -> Either (TxBodyErrorAutoBalance L.DijkstraEra) ()
checkSubTransactionScripts utxo tx =
  forM_ (NonEmpty.nonEmpty missingWitnesses) $ Left . TxBodyErrorScriptContexts
 where
  L.ScriptsProvided scriptsProvided = L.getDijkstraScriptsProvided utxo tx
  missingWitnesses =
    [ L.NoWitness scriptHash
    | subTx <- toList (tx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL)
    , let L.AlonzoScriptsNeeded scriptsNeeded = L.getDijkstraScriptsNeeded utxo (subTx ^. L.bodyTxL)
    , (_, scriptHash) <- scriptsNeeded
    , Map.notMember scriptHash scriptsProvided
    ]

-- | Check sub-transactions after the top-level fee and outputs have been finalized.
-- Enforce the combined execution-budget limit, the independent top-level balance
-- required by legacy Plutus, and minimum ADA for sub-transaction outputs. Rebuild
-- script contexts from the final transaction and check all scripts against
-- its script-validity flag. Keep signed sub-transaction budgets unchanged.
-- Does nothing when there are no sub-transactions.
validateDijkstraSubTransactions
  :: SystemStart
  -> LedgerEpochInfo
  -> L.PParams L.DijkstraEra
  -> Set PoolId
  -> Map StakeCredential L.Coin
  -> L.UTxO L.DijkstraEra
  -> UnsignedTx L.DijkstraEra
  -- ^ Balanced top-level transaction containing the signed sub-transactions.
  -> Either (TxBodyErrorAutoBalance L.DijkstraEra) ()
validateDijkstraSubTransactions systemstart (LedgerEpochInfo epochInfo) pp poolids stakeDelegDeposits utxo (UnsignedTx finalTx) =
  unless (null $ finalTx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL) $ do
    let txWithScriptContexts = L.mkStAnnTx @L.DijkstraEra epochInfo systemstart pp utxo mempty finalTx
        subTransactions = L.subTransactionsStAnnTx @L.DijkstraEra txWithScriptContexts
        totalUnits = L.getTotalExUnits finalTx
        maximumUnits = pp ^. L.ppMaxTxExUnitsL
        phase2Validity = finalTx ^. L.isPhase2ValidTxL
        -- Sub-transactions register pools before the top-level certificates run.
        -- Retiring a pool does not remove its registration until a later epoch.
        poolsAfterSubTransactions =
          poolids
            <> Set.fromList
              [ Api.StakePoolKeyHash (L.sppId poolParams)
              | subTx <- toList $ finalTx ^. L.bodyTxL . Dijkstra.subTransactionsTxBodyL
              , L.RegPoolTxCert poolParams <- toList $ subTx ^. L.bodyTxL . L.certsTxBodyL
              ]
    when
      ( L.exUnitsMem totalUnits > L.exUnitsMem maximumUnits
          || L.exUnitsSteps totalUnits > L.exUnitsSteps maximumUnits
      )
      $ Left
      $ TxBodyErrorExecutionUnitsTooBig
        (fromAlonzoExUnits totalUnits)
        (fromAlonzoExUnits maximumUnits)
    when
      (phase2Validity == L.Phase2Valid && txWithScriptContexts ^. L.plutusLegacyModeStAnnTxG @L.DijkstraEra)
      $ do
        let topLevelTx = UnsignedTx (finalTx & L.bodyTxL . Dijkstra.subTransactionsTxBodyL .~ mempty)
            topLevelBalance = evaluateTransactionBalance pp poolsAfterSubTransactions stakeDelegDeposits utxo topLevelTx
        unless (topLevelBalance == mempty)
          $ Left
          $ TxBodyErrorLegacyTopLevelBalance topLevelBalance
    forM_ subTransactions $ \subTx ->
      first (uncurry TxBodyErrorMinUTxONotMet)
        $ mapM_ (checkMinUTxOValue pp . TxOut)
        $ toList (subTx ^. L.txStAnnTxG @L.DijkstraEra . L.bodyTxL . L.outputsTxBodyL)
    -- Collect all contexts before evaluating scripts, regardless of the validity flag.
    let contextResults =
          (TopLevelTransaction, Dijkstra.dsattPlutusScriptsWithContext txWithScriptContexts)
            : [ ( SubTransaction $ fromShelleyTxId $ L.txIdTx (subTx ^. L.txStAnnTxG @L.DijkstraEra)
                , L.plutusScriptsWithContextStAnnTx @L.DijkstraEra subTx
                )
              | subTx <- subTransactions
              ]
    contexts <-
      first TxBodyErrorScriptContexts
        $ fmap concat
        $ traverse
          (\(source, result) -> fmap (map (\context -> (source, context))) result)
          contextResults
    let failures =
          [ (source, failure)
          | (source, context) <- contexts
          , Left failure <- [validateScript context]
          ]
    -- Before Dijkstra, authors could submit a flag declaring script failure.
    -- Dijkstra submission omits that flag; the node determines it.
    -- Transactions with failing scripts can still be included in blocks as
    -- Phase2Invalid and have collateral collected if other ledger checks pass.
    -- This checks agreement with that flag: Phase2Invalid requires a script
    -- failure, so the failure details are not returned in that case.
    -- Our builder currently takes the flag from txScriptValidity, but that
    -- caller-supplied value does not survive Dijkstra submission.
    case (phase2Validity, NonEmpty.nonEmpty failures) of
      (L.Phase2Valid, Nothing) -> pure ()
      (L.Phase2Valid, Just errors) -> Left $ TxBodyErrorScriptFailures errors
      (L.Phase2Invalid, Nothing) -> Left TxBodyScriptBadScriptValidity
      (L.Phase2Invalid, Just _) -> pure ()

-- | Validate with the declared budget, retaining the error, context and logs.
validateScript :: Plutus.PlutusWithContext -> Either ScriptExecutionError ()
validateScript context =
  let (logs, result) = Plutus.evaluatePlutusWithContext PlutusApi.Verbose context
   in case result of
        Left err ->
          Left
            $ ScriptErrorEvaluationFailed
            $ DebugPlutusFailure err context (Plutus.pwcExUnits context) logs
        Right _ -> Right ()

getAda :: Era era -> L.Value (LedgerEra era) -> L.Coin
getAda e val = case e of
  ConwayEra -> L.coin val
  DijkstraEra -> L.coin val

handleExUnitsErrors
  :: ScriptValidity
  -- ^ Mark script as expected to pass or fail validation
  -> Map ScriptWitnessIndex ScriptExecutionError
  -> Map ScriptWitnessIndex ExecutionUnits
  -> Either (TxBodyErrorAutoBalance (LedgerEra era)) (Map ScriptWitnessIndex ExecutionUnits)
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
--   missing from that set. Use 'calculateMinTxFee' with a 'L.UTxO' in hand for an exact
--   count.
--
-- * Charging one witness per proposal procedure, even though a proposal needs no key
--   witness of its own.
--
-- TODO: Consider implementing a more precise calculation that leverages the UTXO set
-- to determine which inputs correspond to distinct addresses. Additionally, the
-- estimate can be refined by distinguishing between Shelley and Byron-style witnesses.
estimateTransactionKeyWitnessCount :: forall era. IsEra era => TxBodyContent (LedgerEra era) -> Word
estimateTransactionKeyWitnessCount
  body@TxBodyContent
    { txIns
    , txInsCollateral
    , txExtraKeyWits
    , txWithdrawals
    , txCertificates
    , txProposalProcedures
    , txVotingProcedures
    } =
    fromIntegral $
      Set.size knowableKeyHashes
        + sum (map (estimateWitness . snd) txIns)
        + length txInsCollateral
        + sum
          [ estimateWitness (scriptGuardWitnessToAnyWitness witness)
          | (_, Just witness@NativeGuardWitness{}) <- bodyGuardEntries body
          ]
        + case txProposalProcedures of
          Just (TxProposalProcedures m) ->
            OMap.size m
          Nothing -> 0
   where
    -- The roles whose key hashes the body already pins down, unioned the way ledger's
    -- 'Cardano.Ledger.Conway.UTxO.getConwayWitsVKeyNeeded' unions them.
    knowableKeyHashes :: Set (L.KeyHash L.Witness)
    knowableKeyHashes =
      extraKeyHashes <> guardKeyHashes <> withdrawalKeyHashes <> certificateKeyHashes <> voteKeyHashes

    -- Dijkstra requires a VKey witness for every key-hash credential in the body guards.
    guardKeyHashes :: Set (L.KeyHash L.Witness)
    guardKeyHashes = Set.fromList $ mapMaybe credKeyHashWitness $ toList (bodyGuardCredentials body)

    extraKeyHashes :: Set (L.KeyHash L.Witness)
    extraKeyHashes = case txExtraKeyWits of
      TxExtraKeyWitnesses keyHashes ->
        Set.fromList [asWitness $ Api.unPaymentKeyHash keyHash | keyHash <- keyHashes]

    withdrawalKeyHashes :: Set (L.KeyHash L.Witness)
    withdrawalKeyHashes = case txWithdrawals of
      TxWithdrawals withdrawals ->
        Set.fromList $
          mapMaybe (\(StakeAddress _ credential, _, _) -> credKeyHashWitness credential) withdrawals

    -- The certificate itself decides who must sign, mirroring ledger's
    -- 'getVKeyWitnessTxCert': a pool registration certificate additionally
    -- requires every owner to sign, not just the operator.
    certificateKeyHashes :: Set (L.KeyHash L.Witness)
    certificateKeyHashes = case txCertificates of
      TxCertificates credWits ->
        obtainCommonConstraints (useEra @era) $
          let
            -- Every owner of a pool registration certificate must also sign.
            ownerKeyHashes :: L.TxCert (LedgerEra era) -> Set (L.KeyHash L.Witness)
            ownerKeyHashes certificate = case certificate of
              L.RegPoolTxCert poolParams -> Set.map asWitness (L.sppOwners poolParams)
              _ -> mempty
           in
            Set.unions
              [ maybe mempty Set.singleton (L.getVKeyWitnessTxCert certificate) <> ownerKeyHashes certificate
              | (Exp.Certificate certificate, _) <- toList credWits
              ]

    voteKeyHashes :: Set (L.KeyHash L.Witness)
    voteKeyHashes = case txVotingProcedures of
      Nothing -> mempty
      Just (TxVotingProcedures procedures _) ->
        Map.foldrWithKey'
          (\voter _ keyHashes -> maybe keyHashes (`Set.insert` keyHashes) (voterKeyHashWitness voter))
          mempty
          (L.unVotingProcedures procedures)

    estimateWitness :: AnyWitness (LedgerEra era) -> Int
    estimateWitness AnyKeyWitnessPlaceholder = 1
    estimateWitness (AnySimpleScriptWitness (SScript (SimpleScript simpleScript))) =
      maxWitnessesInSimpleScript $
        case useEra @era of
          ConwayEra -> Old.fromAllegraTimelock simpleScript
          DijkstraEra -> Old.fromDijkstraNativeScript simpleScript
    estimateWitness (AnySimpleScriptWitness (SReferenceScript _)) = 0
    estimateWitness AnyPlutusScriptWitness{} = 0
    -- This is a rough conservative estimate of the maximum number of witnesses
    -- needed for a simple script to be satisfied. It is conservative because it
    -- assumes that each key hash only appears once, and it assumes the worst
    -- scenario. A more accurate estimate for the maximum could be computed by
    -- keeping track of the possible combinations of key hashes that have
    -- potentially already been counted, but that would increase complexity a lot,
    -- and it would still be a conservative estimate.
    maxWitnessesInSimpleScript :: Old.SimpleScript -> Int
    maxWitnessesInSimpleScript (Old.RequireSignature _) = 1
    maxWitnessesInSimpleScript (Old.RequireTimeBefore _) = 0
    maxWitnessesInSimpleScript (Old.RequireTimeAfter _) = 0
    maxWitnessesInSimpleScript (Old.RequireAllOf simpleScripts) = sum $ map maxWitnessesInSimpleScript simpleScripts
    maxWitnessesInSimpleScript (Old.RequireAnyOf simpleScripts) = maximum $ map maxWitnessesInSimpleScript simpleScripts
    maxWitnessesInSimpleScript (Old.RequireMOf n simpleScripts) = sum $ take n $ sortBy (comparing Down) (map maxWitnessesInSimpleScript simpleScripts)
    -- Count the key witness directly identified by the guard credential.
    -- Any signer requirements inside a referenced script are not inferred here.
    maxWitnessesInSimpleScript (Old.RequireGuard cred) = maybe 0 (const 1) (credKeyHashWitness cred)

    -- Mirrors ledger's 'Cardano.Ledger.Conway.UTxO.voterWitnesses': a committee or
    -- DRep voter needs a VKey witness only when its credential is key-based.
    voterKeyHashWitness :: L.Voter -> Maybe (L.KeyHash L.Witness)
    voterKeyHashWitness (L.CommitteeVoter credential) = credKeyHashWitness credential
    voterKeyHashWitness (L.DRepVoter credential) = credKeyHashWitness credential
    voterKeyHashWitness (L.StakePoolVoter poolId) = Just (asWitness poolId)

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
   . IsEra era
  => Ledger.PParams (LedgerEra era)
  -> L.UTxO (LedgerEra era)
  -> UnsignedTx (LedgerEra era)
  -> Word
  -- ^ The number of Shelley key witnesses
  -> L.Coin
calculateMinTxFee pp utxo (UnsignedTx txbody) keywitcount =
  obtainCommonConstraints (useEra @era) $
    L.calcMinFeeTx utxo pp def txbody (fromIntegral keywitcount)
