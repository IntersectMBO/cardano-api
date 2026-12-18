{-# LANGUAGE GADTs #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Test.Cardano.Api.Transaction.Autobalance
  ( tests
  )
where

import Cardano.Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as L

import Cardano.Ledger.Alonzo.Core qualified as L
import Cardano.Ledger.State qualified as L (mkStakePoolState)
import Cardano.Slotting.EpochInfo qualified as CS
import Cardano.Slotting.Slot qualified as CS
import Cardano.Slotting.Time qualified as CS

import Control.Monad
import Data.Aeson (eitherDecodeStrict)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Default (def)
import Data.Function
import Data.Map.Strict qualified as M
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import GHC.Exts (IsList (..))
import Lens.Micro ((.~), (^.))

import Test.Gen.Cardano.Api.Experimental (genSignedSubTransaction)
import Test.Gen.Cardano.Api.Typed

import Test.Cardano.Api.Experimental.Fee.Common (dijkstraTestParams, testEpochInfo)
import Test.Cardano.Api.Orphans ()
import Test.Cardano.Api.Transaction.Fixtures

import Hedgehog (Property, forAll, (===))
import Hedgehog qualified as H
import Hedgehog.Extras qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestName, TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

prop_make_transaction_body_autobalance_invariants :: Property
prop_make_transaction_body_autobalance_invariants = H.property $ do
  let ceo = ConwayEraOnwardsConway
      sbe = convert ceo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.eval conwayPParams

  -- assume a value larger the one from protocol params to account for min utxo scaling with minted assets
  let minUtxo = 2_000_000

  -- generate utxos with random values
  utxos <- fmap (UTxO . fromList) . forAll $ do
    Gen.list (Range.constant 1 10) $ do
      txIn <- genTxIn
      addr <- genAddressInEra sbe
      utxoValue <- L.Coin <$> Gen.integral (Range.linear minUtxo 20_000_000)
      let mintValue = mempty -- TODO generate and check in invariants
          txOut =
            TxOut
              addr
              (TxOutValueShelleyBased sbe $ L.MaryValue utxoValue mintValue)
              TxOutDatumNone
              ReferenceScriptNone
      pure (txIn, txOut)

  let utxoSum =
        mconcat
          [ maryValue
          | (_, TxOut _ (TxOutValueShelleyBased _ maryValue) _ _) <- toList utxos
          ]
  H.noteShowPretty_ utxoSum

  -- split inputs into min utxo txouts
  let nTxOuts = L.unCoin (L.coin utxoSum) `div` minUtxo - 1 -- leave one out for change
  H.noteShow_ nTxOuts
  txOut <- forAll $ forM ([1 .. nTxOuts] :: [Integer]) $ \_ -> do
    addr <- genAddressInEra sbe
    let mintValue = mempty -- TODO generate and check in invariants
    pure $
      TxOut
        addr
        (TxOutValueShelleyBased sbe $ L.MaryValue (L.Coin minUtxo) mintValue)
        TxOutDatumNone
        ReferenceScriptNone

  changeAddress <- forAll $ genAddressInEra sbe

  -- use all UTXOs as inputs
  let txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos

  let content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxOuts txOut
          & setTxProtocolParams (pure $ pure pparams)

  (BalancedTxBody balancedContent _ change fee) <-
    H.leftFail . first prettyError $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        mempty
        utxos
        content
        changeAddress
        Nothing

  H.note_ "Check that fee is greater than 0"
  H.assertWith (L.unCoin fee) $ (<) 0

  H.noteShow_ fee
  H.noteShowPretty_ change
  H.noteShowPretty_ $ txOuts balancedContent

  let txOutSum =
        mconcat
          [ maryValue
          | TxOut _ (TxOutValueShelleyBased _ maryValue) _ _ <- txOuts balancedContent
          ]

  H.note_ "Check that all inputs are spent"
  utxoSum === (txOutSum <> inject fee)

prop_make_transaction_body_autobalance_no_change :: Property
prop_make_transaction_body_autobalance_no_change = H.propertyOnce $ do
  let ceo = ConwayEraOnwardsConway
      sbe = convert ceo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  let expectedFee = 170_077
      utxoValue = 5_000_000

  let address =
        AddressInEra
          (ShelleyAddressInEra sbe)
          ( ShelleyAddress
              L.Testnet
              (mkCredential "keyHash-ebe9de78a37f84cc819c0669791aa0474d4f0a764e54b9f90cfe2137")
              L.StakeRefNull
          )
  let utxos =
        UTxO
          [
            ( mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
            , TxOut
                address
                ( TxOutValueShelleyBased
                    sbe
                    (L.MaryValue utxoValue mempty)
                )
                TxOutDatumNone
                ReferenceScriptNone
            )
          ]

      txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos

      -- tx out fully spending the txin minus the fee
      txOut =
        [ TxOut
            address
            ( TxOutValueShelleyBased
                sbe
                (L.MaryValue (utxoValue - expectedFee) mempty)
            )
            TxOutDatumNone
            ReferenceScriptNone
        ]

  let content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxOuts txOut
          & setTxProtocolParams (pure $ pure pparams)

  (BalancedTxBody balancedContent _ (TxOut _ (TxOutValueShelleyBased _ change) _ _) fee) <-
    H.leftFail . first prettyError $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        mempty
        utxos
        content
        address
        Nothing

  H.noteShowPretty_ change
  H.noteShowPretty_ $ txOuts balancedContent

  expectedFee === fee

  -- check that the txins were fully spent before autobalancing
  H.assertWith change L.isZero

-- | Test that the fee is the same when spending minted asset manually or when autobalancing it
prop_make_transaction_body_autobalance_return_correct_fee_for_multi_asset :: Property
prop_make_transaction_body_autobalance_return_correct_fee_for_multi_asset = H.propertyOnce $ do
  let ceo = ConwayEraOnwardsConway
      beo = convert ceo
      meo = convert beo
      sbe = convert ceo
      aeo = convert beo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  (sh@(ScriptHash scriptHash), plutusWitness) <- loadPlutusWitness ceo
  let policyId' = PolicyId sh
  -- one UTXO with an asset - the same we're minting in the transaction
  let utxos = mkUtxos beo (Just scriptHash)
      txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos
      txInputsCollateral = TxInsCollateral aeo $ toList . M.keys . unUTxO $ utxos
  let address = mkScriptAddress sbe scriptHash

  assetName <- mkAssetName "eeee"
  let txMint =
        TxMintValue
          meo
          [(policyId', ([(assetName, 1)], BuildTxWith plutusWitness))]

  -- tx body content without an asset in TxOut
  let content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxInsCollateral txInputsCollateral
          & setTxOuts (mkTxOutput beo address (L.Coin 2_000_000) Nothing) -- include minted asset in txout manually
          & setTxMintValue txMint
          & setTxProtocolParams (pure $ pure pparams)

  -- tx body content with manually added asset to TxOut
  let contentWithTxoutAsset = content & setTxOuts (mkTxOutput beo address (L.Coin 2_000_000) (Just scriptHash))

  -- change txout only with ADA
  (BalancedTxBody balancedContentWithTxoutAsset _ _ feeWithTxoutAsset) <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        mempty
        utxos
        contentWithTxoutAsset
        address
        Nothing

  scriptWitReqsWithAsset <-
    H.evalEither $ collectTxBodyScriptWitnessRequirements aeo balancedContentWithTxoutAsset

  -- check if execution units have changed
  [ ExecutionUnits
      { executionSteps = 84_851_308
      , executionMemory = 325_610
      }
    ]
    === Exp.extractExecutionUnits scriptWitReqsWithAsset

  -- the correct amount with manual balancing of assets
  335_299 === feeWithTxoutAsset

  -- autobalanced body has assets and ADA in the change txout
  (BalancedTxBody balancedContent _ _ fee) <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        mempty
        utxos
        content
        address
        Nothing

  scriptWitReqsBalanced <-
    H.evalEither $ collectTxBodyScriptWitnessRequirements aeo balancedContent

  -- check if execution units have changed
  [ ExecutionUnits
      { executionSteps = 84_851_308
      , executionMemory = 325_610
      }
    ]
    === Exp.extractExecutionUnits scriptWitReqsBalanced

  H.noteShow_ feeWithTxoutAsset
  H.noteShow_ fee
  H.note_ "There are differences between fees for two autobalanced TxBodyContents. Diff:"
  H.diff balancedContentWithTxoutAsset (\_ _ -> feeWithTxoutAsset == fee) balancedContent
  feeWithTxoutAsset === fee

prop_make_transaction_body_autobalance_when_deregistering_certs :: Property
prop_make_transaction_body_autobalance_when_deregistering_certs = H.property $ do
  let ceo = ConwayEraOnwardsConway
      beo = convert ceo
      sbe = convert beo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.eval conwayPParams

  (ScriptHash scriptHash, _) <- loadPlutusWitness ceo

  let utxos = mkUtxos beo Nothing
      txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos
      txInputsTotalCoin = mconcat [txOutValueToLovelace value | TxOut _ value _ _ <- M.elems (unUTxO utxos)]
      address = mkScriptAddress sbe scriptHash
      deregDeposit = L.Coin 20_000_000
      txOutCoin = L.Coin 20_800_000
      mkStakeKeyFromHash hashStr = do
        (L.KeyHashObj kh) <-
          pure $ mkCredential hashStr
        pure . StakeCredentialByKey $ StakeKeyHash kh

  (expectedFee, stakeCred) <-
    forAll $
      Gen.choice
        -- A shared key needs one witness for both the input and the certificate.
        -- Counting the certificate key twice would add 4,444: 101 bytes x 44 lovelace per byte.
        [ (176_457,) <$> genStakeCredential
        , (172_013,) <$> mkStakeKeyFromHash "keyHash-ebe9de78a37f84cc819c0669791aa0474d4f0a764e54b9f90cfe2137"
        ]
  let certs =
        [
          ( Exp.Certificate
              (L.ConwayTxCertDeleg (L.ConwayUnRegCert (toShelleyStakeCredential stakeCred) (L.SJust deregDeposit)))
          , Nothing
          )
        ]

      content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxOuts (mkTxOutput beo address txOutCoin Nothing)
          & setTxProtocolParams (pure $ pure pparams)
          & setTxCertificates (mkTxCertificates sbe certs)

  -- autobalanced body has assets and ADA in the change txout
  (BalancedTxBody _ _ changeOut fee) <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        [(stakeCred, deregDeposit)]
        utxos
        content
        address
        Nothing

  let TxOut _ changeValue _ _ = changeOut
      changeCoin = txOutValueToLovelace changeValue

  H.note_ "Sanity check: inputs == outputs"
  mconcat [deregDeposit, txInputsTotalCoin] === mconcat [txOutCoin, fee, changeCoin]

  expectedFee === fee

-- Dijkstra pool updates: each case sends the test pool at cost 350 ada plus a new BLS key, and
-- only the pool's earlier parameters differ: active (if registered), pending, or set by a
-- sub-transaction. The owner signs only if the update changes more than the BLS key against the
-- latest of these: the last sub-transaction's, else the pending update, else the active ones.
data PoolUpdateCase = PoolUpdateCase
  { caseName :: TestName
  -- ^ Name of the test case.
  , activeCostAda :: Maybe Integer
  -- ^ Cost of the active pool parameters, or 'Nothing' if the pool is not registered yet.
  , pendingCostAda :: Maybe Integer
  -- ^ Cost of an update waiting for the next epoch, if any.
  , subTxCostsAda :: [Integer]
  -- ^ Costs set by signed sub-transactions, in order.
  , isOwnerSignatureExpected :: Bool
  -- ^ Whether the owner is expected to sign.
  }

poolUpdateCases :: [PoolUpdateCase]
poolUpdateCases =
  [ PoolUpdateCase "BLS-only change of the active parameters" (Just 350) Nothing [] False
  , PoolUpdateCase "the cost differs from the active parameters" (Just 400) Nothing [] True
  , PoolUpdateCase "BLS-only change of the pending update" (Just 400) (Just 350) [] False
  , PoolUpdateCase "the last sub-transaction changes the cost" (Just 350) Nothing [350, 400] True
  , PoolUpdateCase "the last sub-transaction restores the cost" (Just 350) Nothing [400, 350] False
  , PoolUpdateCase
      "BLS-only change of a pool that a sub-transaction registers"
      Nothing
      Nothing
      [350]
      False
  ]

-- | Turn the case into ledger values, then check the balancers.
prop_pool_update_witness_fees
  :: PoolUpdateCase
  -- ^ The case to check.
  -> Property
prop_pool_update_witness_fees testCase = H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  (poolParams, certificate) <- genPoolUpdate
  let
    -- What the ledger knows about the pool before the transaction.
    knownPoolState = mkKnownPoolState poolParams (activeCostAda testCase) (pendingCostAda testCase)
    -- Only an unregistered pool owes a deposit. The other cases hold less than the deposit,
    -- so that balancing fails if one is wrongly charged.
    isDepositDue = isNothing (activeCostAda testCase)
    fundsAda = if isDepositDue then 600 else 100
    expectedDeposit = if isDepositDue then poolDeposit else L.Coin 0
  -- The body is script-valid by default, so these sub-transaction updates apply before it.
  -- Sub-transaction @index@ spends funding output @index@.
  subTransactions <-
    forM (zip [1 ..] (subTxCostsAda testCase)) $ \(index, costAda) ->
      genPoolSubTx fundingTxId (TxIx index) $ poolParams costAda
  H.annotateShow knownPoolState
  -- The operator always signs.
  paidDeposit <-
    checkPoolUpdateFees fundingTxId fundsAda knownPoolState subTransactions certificate $
      if isOwnerSignatureExpected testCase then 2 else 1
  paidDeposit === expectedDeposit

-- | Balance a transaction that spends funding output 0 and carries the certificate.
-- Check that the fee pays for exactly the certificate signers plus the input key witnesses.
-- The old API is checked only without sub-transactions, which it cannot carry.
checkPoolUpdateFees
  :: TxId
  -- ^ Funding transaction. Output 0 funds the transaction, output @i@ funds sub-transaction @i@.
  -> Integer
  -- ^ Ada in each funding output.
  -> L.PState (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ What the ledger knows about the pool.
  -> [Exp.SignedSubTx]
  -- ^ Signed sub-transactions, applied in order before the transaction.
  -> Exp.Certificate (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ The pool update certificate of the transaction.
  -> Word
  -- ^ Certificate signers: 1 (operator) or 2 (operator and owner).
  -> H.PropertyT IO L.Coin
  -- ^ Deposit that the experimental balancer pays: inputs minus outputs and fee.
checkPoolUpdateFees fundingTxId fundsAda poolState subTransactions certificate certificateSigners = do
  when (null subTransactions) $ do
    BalancedTxBody _ body _ fee <-
      H.leftFail $
        makeTransactionBodyAutoBalance
          ShelleyBasedEraDijkstra
          testSystemStart
          testEpochInfo
          (LedgerProtocolParameters poolDepositParams)
          poolState
          mempty
          utxo
          oldApiBody
          address
          Nothing
    fee === evaluateTransactionFee ShelleyBasedEraDijkstra poolDepositParams body keyWitnesses 0 0
  (tx, balanced) <-
    H.leftFail $
      Exp.makeTransactionBodyAutoBalance
        testSystemStart
        testEpochInfo
        poolDepositParams
        poolState
        mempty
        (toLedgerUTxO ShelleyBasedEraDijkstra utxo)
        experimentalBody
        address
        Nothing
  Exp.txFee balanced === Exp.evaluateTransactionFee poolDepositParams tx keyWitnesses 0 0
  let Exp.UnsignedTx ledgerTx = tx
      outputsTotal =
        sum
          [ L.unCoin $ out ^. L.coinTxOutL
          | out <- toList $ ledgerTx ^. L.bodyTxL . L.outputsTxBodyL
          ]
      inputsTotal = fundsAda * 1_000_000 * fromIntegral fundingOutputs
  pure . L.Coin $ inputsTotal - outputsTotal - L.unCoin (Exp.txFee balanced)
 where
  keyWitnesses = certificateSigners + inputKeyWitnesses oldApiBaseBody

  oldApiBaseBody =
    defaultTxBodyContent ShelleyBasedEraDijkstra
      & setTxIns [(TxIn fundingTxId (TxIx 0), BuildTxWith $ KeyWitness KeyWitnessForSpending)]
      & setTxProtocolParams (pure $ pure $ LedgerProtocolParameters poolDepositParams)

  oldApiBody =
    oldApiBaseBody
      & setTxCertificates (mkTxCertificates ShelleyBasedEraDijkstra [(certificate, Nothing)])

  experimentalBody = poolUpdateBody fundingTxId certificate subTransactions

  -- One output for the transaction and one for each sub-transaction.
  fundingOutputs = 1 + length subTransactions

  utxo = fundingUTxO fundingTxId fundsAda fundingOutputs

  address = mkKeyHashAddress ShelleyBasedEraDijkstra

-- | 'Exp.calcMinFeeRecursive' must price the witnesses with the pool state it gets: a BLS-only
-- change of the pending update needs no owner signature, and no second deposit.
prop_pool_update_calc_min_fee_recursive :: Property
prop_pool_update_calc_min_fee_recursive = H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  (poolParams, certificate) <- genPoolUpdate
  checkCalcMinFeeRecursive
    fundingTxId
    1
    (mkKnownPoolState poolParams (Just 400) (Just 350))
    (poolUpdateBody fundingTxId certificate [])

-- | A phase-2 invalid transaction does not apply its sub-transactions, so its certificate only
-- changes the BLS key of the active parameters, and the owner does not sign.
prop_pool_update_calc_min_fee_recursive_script_invalid :: Property
prop_pool_update_calc_min_fee_recursive_script_invalid = H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  (poolParams, certificate) <- genPoolUpdate
  subTransaction <- genPoolSubTx fundingTxId (TxIx 1) $ poolParams 400
  checkCalcMinFeeRecursive
    fundingTxId
    2
    (mkKnownPoolState poolParams (Just 350) Nothing)
    $ poolUpdateBody fundingTxId certificate [subTransaction]
      & Exp.setTxScriptValidity ScriptInvalid

-- | Balance the body with 'Exp.calcMinFeeRecursive' and no extra key witnesses. Check that the
-- fee pays for the operator and the input key only, and that the change is all the rest.
checkCalcMinFeeRecursive
  :: TxId
  -- ^ Funding transaction.
  -> Int
  -- ^ Number of 100 ada funding outputs that the transaction and its sub-transactions spend.
  -> L.PState (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ What the ledger knows about the pool.
  -> Exp.TxBodyContent (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ Body to balance, with no outputs.
  -> H.PropertyT IO ()
checkCalcMinFeeRecursive fundingTxId fundingOutputs poolState body = do
  unsignedTx <- H.leftFail $ Exp.makeUnsignedTx Exp.DijkstraEra body
  Exp.UnsignedTx ledgerTx <-
    H.leftFail $
      Exp.calcMinFeeRecursive
        (toShelleyAddr $ mkKeyHashAddress ShelleyBasedEraDijkstra)
        unsignedTx
        (toLedgerUTxO ShelleyBasedEraDijkstra $ fundingUTxO fundingTxId 100 fundingOutputs)
        poolDepositParams
        poolState
        mempty
        0
  let L.Coin fee = ledgerTx ^. L.bodyTxL . L.feeTxBodyL
      -- The operator and the input key.
      L.Coin twoWitnessFee =
        Exp.evaluateTransactionFee poolDepositParams (Exp.UnsignedTx ledgerTx) 2 0 0
      -- The function accepts a fee up to 4 bytes above the minimum.
      slack =
        4 * L.unCoin (L.fromCompact . L.unCoinPerByte $ poolDepositParams ^. L.ppTxFeePerByteL)
  H.diff fee (>=) twoWitnessFee
  H.diff fee (<=) (twoWitnessFee + slack)
  -- Balancing ignores the script validity, and no deposit is due.
  map (^. L.coinTxOutL) (toList $ ledgerTx ^. L.bodyTxL . L.outputsTxBodyL)
    === [L.Coin $ fromIntegral fundingOutputs * 100_000_000 - fee]

-- | The shared Dijkstra parameters with a pool deposit, so that a wrong charge shows.
poolDepositParams :: L.PParams (Exp.LedgerEra Exp.DijkstraEra)
poolDepositParams = dijkstraTestParams & L.ppPoolDepositL .~ poolDeposit

poolDeposit :: L.Coin
poolDeposit = L.Coin 500_000_000

-- | A random test pool with one owner: its parameters with no BLS key at a given cost in ada,
-- and a certificate that sends them at cost 350 ada with a new BLS key.
genPoolUpdate
  :: H.PropertyT
       IO
       ( Integer -> L.StakePoolParams (Exp.LedgerEra Exp.DijkstraEra)
       , Exp.Certificate (Exp.LedgerEra Exp.DijkstraEra)
       )
genPoolUpdate = do
  poolId <- unStakePoolKeyHash <$> forAll (genVerificationKeyHash AsStakePoolKey)
  owner <- unStakeKeyHash <$> forAll (genVerificationKeyHash AsStakeKey)
  blsKey <- toLedgerBlsKey <$> forAll (genSigningKey AsBlsKey)
  let poolParams costAda =
        def
          { L.sppId = poolId
          , L.sppOwners = Set.singleton owner
          , L.sppCost = L.Coin (costAda * 1_000_000)
          }
  pure
    ( poolParams
    , Exp.makeStakePoolRegistrationCertificate (poolParams 350){L.sppBlsKey = L.SJust blsKey}
    )

-- | A signed sub-transaction that spends funding output @index@ and registers the pool.
genPoolSubTx
  :: TxId
  -- ^ Funding transaction.
  -> TxIx
  -- ^ Funding output to spend.
  -> L.StakePoolParams (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ Parameters to register.
  -> H.PropertyT IO Exp.SignedSubTx
genPoolSubTx fundingTxId index params = do
  let update = Exp.makeStakePoolRegistrationCertificate params
  forAll . genSignedSubTransaction $
    Exp.defaultSubTxBodyContent
      & Exp.setTxIns [(TxIn fundingTxId index, Exp.AnyKeyWitnessPlaceholder)]
      & Exp.setTxCertificates
        (Exp.mkTxCertificates Exp.DijkstraEra [(update, Exp.AnyKeyWitnessPlaceholder)])

-- | The pool state with the test pool at the given costs, if any.
mkKnownPoolState
  :: (Integer -> L.StakePoolParams (Exp.LedgerEra Exp.DijkstraEra))
  -- ^ Parameters of the test pool at a cost in ada.
  -> Maybe Integer
  -- ^ Cost of the active parameters.
  -> Maybe Integer
  -- ^ Cost of an update waiting for the next epoch.
  -> L.PState (Exp.LedgerEra Exp.DijkstraEra)
mkKnownPoolState poolParams activeCost pendingCost =
  def
    { L.psStakePools =
        maybe
          mempty
          ( M.singleton poolId
              . L.mkStakePoolState (CS.EpochNo 0) L.SNothing mempty mempty L.SNothing
              . poolParams
          )
          activeCost
    , L.psFutureStakePoolParams =
        maybe mempty (M.singleton poolId . poolParams) pendingCost
    }
 where
  poolId = L.sppId $ poolParams 0

-- | A transaction that spends funding output 0 and carries the certificate.
poolUpdateBody
  :: TxId
  -- ^ Funding transaction.
  -> Exp.Certificate (Exp.LedgerEra Exp.DijkstraEra)
  -- ^ The pool update certificate.
  -> [Exp.SignedSubTx]
  -- ^ Signed sub-transactions.
  -> Exp.TxBodyContent (Exp.LedgerEra Exp.DijkstraEra)
poolUpdateBody fundingTxId certificate subTransactions =
  Exp.defaultTxBodyContent
    & Exp.setTxIns [(TxIn fundingTxId (TxIx 0), Exp.AnyKeyWitnessPlaceholder)]
    & Exp.setTxProtocolParams poolDepositParams
    & Exp.setTxCertificates
      (Exp.mkTxCertificates Exp.DijkstraEra [(certificate, Exp.AnyKeyWitnessPlaceholder)])
    & Exp.setTxSignedSubTransactions subTransactions

-- | Equal outputs at the key-hash address, one for each index from 0.
fundingUTxO
  :: TxId
  -- ^ Funding transaction.
  -> Integer
  -- ^ Ada in each output.
  -> Int
  -- ^ Number of outputs.
  -> UTxO DijkstraEra
fundingUTxO fundingTxId fundsAda count =
  UTxO $
    fromList
      [ ( TxIn fundingTxId (TxIx index)
        , TxOut
            (mkKeyHashAddress ShelleyBasedEraDijkstra)
            (lovelaceToTxOutValue ShelleyBasedEraDijkstra $ L.Coin (fundsAda * 1_000_000))
            TxOutDatumNone
            ReferenceScriptNone
        )
      | index <- [0 .. fromIntegral count - 1]
      ]

-- | Key witnesses the balancers pay for the only input of a body. The ledger counts the
-- input key, and cardano-api's estimate is added on top, so the input is counted twice.
inputKeyWitnesses
  :: TxBodyContent BuildTx era
  -- ^ Body with one key-witnessed input and no certificates.
  -> Word
inputKeyWitnesses body = 1 + estimateTransactionKeyWitnessCount body

-- | Before Dijkstra, pool owners always sign, even when the registration changes nothing.
-- Both balancers must charge once for the operator and once for each owner.
prop_conway_pool_registration_witness_fees :: Property
prop_conway_pool_registration_witness_fees = H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  poolId <- unStakePoolKeyHash <$> forAll (genVerificationKeyHash AsStakePoolKey)
  firstOwner <- unStakeKeyHash <$> forAll (genVerificationKeyHash AsStakeKey)
  secondOwner <- unStakeKeyHash <$> forAll (genVerificationKeyHash AsStakeKey)
  let poolParams = def{L.sppId = poolId, L.sppOwners = [firstOwner, secondOwner]}
      -- With a pool deposit, so that a wrong charge shows.
      pparams = conwayPParams & L.ppPoolDepositL .~ L.Coin 500_000_000
      -- The pool is already registered, so no deposit is due.
      -- Its parameters do not change, yet the owners still sign.
      poolState =
        def
          { L.psStakePools =
              M.singleton poolId $
                L.mkStakePoolState (CS.EpochNo 0) L.SNothing mempty mempty L.SNothing poolParams
          }
      certificate = Exp.makeStakePoolRegistrationCertificate poolParams
      address = mkKeyHashAddress ShelleyBasedEraConway
      input = TxIn fundingTxId (TxIx 0)
      utxo =
        UTxO
          [
            ( input
            , TxOut
                address
                (lovelaceToTxOutValue ShelleyBasedEraConway 100_000_000)
                TxOutDatumNone
                ReferenceScriptNone
            )
          ]
      oldApiBaseBody =
        defaultTxBodyContent ShelleyBasedEraConway
          & setTxIns [(input, BuildTxWith $ KeyWitness KeyWitnessForSpending)]
          & setTxProtocolParams (pure $ pure $ LedgerProtocolParameters pparams)
      oldApiBody =
        oldApiBaseBody
          & setTxCertificates (mkTxCertificates ShelleyBasedEraConway [(certificate, Nothing)])
      experimentalBody =
        Exp.defaultTxBodyContent
          & Exp.setTxIns [(input, Exp.AnyKeyWitnessPlaceholder)]
          & Exp.setTxProtocolParams pparams
          & Exp.setTxCertificates
            (Exp.mkTxCertificates Exp.ConwayEra [(certificate, Exp.AnyKeyWitnessPlaceholder)])
      -- The operator and two owners, plus the input.
      keyWitnesses = 3 + inputKeyWitnesses oldApiBaseBody
  BalancedTxBody _ body _ fee <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        ShelleyBasedEraConway
        testSystemStart
        testEpochInfo
        (LedgerProtocolParameters pparams)
        poolState
        mempty
        utxo
        oldApiBody
        address
        Nothing
  fee === evaluateTransactionFee ShelleyBasedEraConway pparams body keyWitnesses 0 0
  (tx, balanced) <-
    H.leftFail $
      Exp.makeTransactionBodyAutoBalance
        testSystemStart
        testEpochInfo
        pparams
        poolState
        mempty
        (toLedgerUTxO ShelleyBasedEraConway utxo)
        experimentalBody
        address
        Nothing
  Exp.txFee balanced === Exp.evaluateTransactionFee pparams tx keyWitnesses 0 0

-- | The ledger cannot count native script signatures, so both balancers must add them.
-- The certificate is here because its key was once counted twice, which hid the missing signatures.
prop_native_mint_witness_fees
  :: Bool
  -- ^ Whether the policy is a reference script.
  -> Property
-- Shrinking makes the keys equal, which lowers the expected count.
prop_native_mint_witness_fees isReferenceScript = H.withShrinks 0 . H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  stakeCredential <- StakeCredentialByKey <$> forAll (genVerificationKeyHash AsStakeKey)
  policySigners <- forAll $ replicateM 2 $ genVerificationKeyHash AsPaymentKey
  assetName <- mkAssetName "eeee"
  let sbe = ShelleyBasedEraConway
      address = mkKeyHashAddress sbe
      input = TxIn fundingTxId (TxIx 0)
      scriptInput = TxIn fundingTxId (TxIx 1)
      deposit = L.Coin 2_000_000
      deposits = [(stakeCredential, deposit)]
      policy = RequireAllOf $ map RequireSignature policySigners
      policyId = PolicyId . hashScript $ SimpleScript policy
      assets = PolicyAssets [(assetName, 1)]
      certificate =
        Exp.Certificate
          . L.ConwayTxCertDeleg
          $ L.ConwayUnRegCert (toShelleyStakeCredential stakeCredential) (L.SJust deposit)
      output = TxOut address (lovelaceToTxOutValue sbe 100_000_000) TxOutDatumNone
      utxo =
        UTxO
          [ (input, output ReferenceScriptNone)
          ,
            ( scriptInput
            , output . ReferenceScript BabbageEraOnwardsConway . toScriptInAnyLang $ SimpleScript policy
            )
          ]
      oldApiBody =
        defaultTxBodyContent sbe
          & setTxIns [(input, BuildTxWith $ KeyWitness KeyWitnessForSpending)]
          & setTxInsReference
            (TxInsReference BabbageEraOnwardsConway [scriptInput | isReferenceScript] $ pure mempty)
          & setTxCertificates (mkTxCertificates sbe [(certificate, Nothing)])
          & setTxMintValue
            ( TxMintValue
                MaryEraOnwardsConway
                [
                  ( policyId
                  ,
                    ( assets
                    , BuildTxWith . SimpleScriptWitness SimpleScriptInConway $
                        if isReferenceScript then SReferenceScript scriptInput else SScript policy
                    )
                  )
                ]
            )
          & setTxProtocolParams (pure . pure $ LedgerProtocolParameters conwayPParams)
      experimentalBody =
        Exp.defaultTxBodyContent
          & Exp.setTxIns [(input, Exp.AnyKeyWitnessPlaceholder)]
          & Exp.setTxInsReference (Exp.TxInsReference [scriptInput | isReferenceScript] Set.empty)
          & Exp.setTxCertificates
            (Exp.mkTxCertificates Exp.ConwayEra [(certificate, Exp.AnyKeyWitnessPlaceholder)])
          & Exp.setTxMintValue
            ( Exp.TxMintValue
                [
                  ( policyId
                  ,
                    ( assets
                    , Exp.AnyScriptWitnessSimple $
                        if isReferenceScript
                          then Exp.SReferenceScript scriptInput
                          else Exp.SScript . Exp.SimpleScript $ toAllegraTimelock policy
                    )
                  )
                ]
            )
          & Exp.setTxProtocolParams conwayPParams
      -- The input, the stake credential and the two policy signers.
      keyWitnesses = 4
      referenceScriptSize
        | isReferenceScript = B.length . serialiseToCBOR $ SimpleScript policy
        | otherwise = 0
  BalancedTxBody _ body _ fee <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        testEpochInfo
        (LedgerProtocolParameters conwayPParams)
        def
        deposits
        utxo
        oldApiBody
        address
        Nothing
  (tx, balanced) <-
    H.leftFail $
      Exp.makeTransactionBodyAutoBalance
        testSystemStart
        testEpochInfo
        conwayPParams
        def
        deposits
        (toLedgerUTxO sbe utxo)
        experimentalBody
        address
        Nothing
  -- One assertion, so that a failure shows both balancers.
  (fee, Exp.txFee balanced)
    === ( evaluateTransactionFee sbe conwayPParams body keyWitnesses 0 referenceScriptSize
        , Exp.evaluateTransactionFee conwayPParams tx keyWitnesses 0 referenceScriptSize
        )

-- | Regression test for: https://github.com/IntersectMBO/cardano-cli/issues/1073
prop_ensure_gov_actions_are_preserved_by_autobalance :: Property
prop_ensure_gov_actions_are_preserved_by_autobalance = H.propertyOnce $ do
  let ceo = ConwayEraOnwardsConway
      sbe = convert ceo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  -- One UTXO with 2000 ADA
  let utxos = mkSimpleUTxOs sbe
      txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos
  address <- H.forAll (genAddressInEra sbe)

  anchorUrl <- H.evalEither $ eitherDecodeStrict "\"https://tinyurl.com/cardano-qa-anchor\""
  anchorDataHash <-
    H.evalEither $
      eitherDecodeStrict "\"f08cc9640136b1ae47428f646a9b5aadc0045fafb5529ca3ba1723784e6f0750\""
  let anchor =
        L.Anchor
          { L.anchorUrl = anchorUrl
          , L.anchorDataHash = anchorDataHash
          }
      proposalProcedure =
        L.ProposalProcedure
          { L.pProcDeposit = 100_000_000
          , L.pProcReturnAddr =
              L.AccountAddress
                { L.aaNetworkId = L.Testnet
                , L.aaId =
                    L.AccountId $ mkCredential "keyHash-0b1b872f7953bccfc4245f3282b3363f3d19e9e001a5c41e307363d7"
                }
          , L.pProcGovAction = L.InfoAction
          , L.pProcAnchor = anchor
          }

  let content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxProtocolParams (pure $ pure pparams)
          & setTxProposalProcedures
            ( pure $
                Featured
                  ConwayEraOnwardsConway
                  ( TxProposalProcedures
                      (fromList [(proposalProcedure, BuildTxWith Nothing)])
                  )
            )

  -- Autobalanced body should preserve the governance action
  (BalancedTxBody _ balancedTxBody _ _) <-
    H.leftFail $
      makeTransactionBodyAutoBalance
        sbe
        testSystemStart
        epochInfo
        pparams
        def
        mempty
        utxos
        content
        address
        Nothing

  let balancedContent = getTxBodyContent balancedTxBody
  Featured _ (TxProposalProcedures balancedProposalProcedureOMap) <-
    H.evalMaybe $ txProposalProcedures balancedContent
  let balancedProposalProcedureList = toList balancedProposalProcedureOMap
  balancedProposalProcedureList === [(proposalProcedure, ViewTx)]

-- | A zero-ADA balance with a negative token quantity is a balance error, not a ledger exception.
prop_make_transaction_body_auto_balance_fails_on_zero_ada_negative_assets :: Property
prop_make_transaction_body_auto_balance_fails_on_zero_ada_negative_assets = H.propertyOnce $ do
  let ceo = ConwayEraOnwardsConway
      beo = BabbageEraOnwardsConway
      meo = MaryEraOnwardsConway
      sbe = convert ceo

  let epochInfo = LedgerEpochInfo $ CS.fixedEpochInfo (CS.EpochSize 100) (CS.mkSlotLength 1000)

  pparams <-
    LedgerProtocolParameters
      <$> H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  -- a single UTxO holding exactly 4_000_000 lovelace and no tokens
  assetName <- mkAssetName "testtoken"
  let utxos = mkUtxos beo Nothing
      txInputs = map (,BuildTxWith (KeyWitness KeyWitnessForSpending)) . toList . M.keys . unUTxO $ utxos
      address = mkKeyHashAddress sbe
      testPolicyId = PolicyId . ScriptHash $ L.ScriptHash "1c14ee8e58fbcbd48dc7367c95a63fd1d937ba989820015db16ac7e5"
      assetId = AssetId testPolicyId assetName
      -- spends the entire 4_000_000 lovelace UTxO plus 3 tokens it does not hold,
      -- so the fee-free initial balance is exactly 0 ADA and -3 tokens
      outputValue = fromList [(AdaAssetId, 4_000_000), (assetId, 3)]
      txOut =
        [ TxOut
            address
            (TxOutValueShelleyBased sbe $ toLedgerValue meo outputValue)
            TxOutDatumNone
            ReferenceScriptNone
        ]

  let content =
        defaultTxBodyContent sbe
          & setTxIns txInputs
          & setTxOuts txOut
          & setTxProtocolParams (pure $ pure pparams)

  let result =
        makeTransactionBodyAutoBalance
          sbe
          testSystemStart
          epochInfo
          pparams
          def
          mempty
          utxos
          content
          address
          Nothing

  case result of
    Left err@(TxBodyErrorBalanceNegative _ _) -> do
      -- force the error fully: the pre-fix code embeds a thunk here that
      -- throws a ledger error only when evaluated, not when merely matched
      _ <- H.evalNF $ show err
      H.success
    Left err -> do
      _ <- H.evalNF $ show err
      H.failure
    Right _ ->
      H.annotate "Expected TxBodyErrorBalanceNegative but tx balanced successfully"
        >> H.failure

-- | Regression test for: https://github.com/IntersectMBO/cardano-cli/issues/1199
prop_estimate_balanced_tx_body_balances_without_outputs :: Property
prop_estimate_balanced_tx_body_balances_without_outputs = H.propertyOnce $ do
  let meo = MaryEraOnwardsConway
      sbe = convert meo

  ledgerPParams <-
    H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  let address = mkKeyHashAddress sbe
      fundingTxIn = mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      content =
        defaultTxBodyContent sbe
          & setTxIns [(fundingTxIn, BuildTxWith (KeyWitness KeyWitnessForSpending))]
          & setTxProtocolParams (pure $ pure (LedgerProtocolParameters ledgerPParams))

  (BalancedTxBody balancedContent _ _changeOut fee) <-
    H.leftFail $
      estimateBalancedTxBody
        meo
        content
        ledgerPParams
        mempty
        mempty
        mempty
        (L.Coin 0)
        1
        0
        0
        address
        (lovelaceToValue 150_000_000)

  H.note_ "Check that fee is greater than zero"
  H.assertWith fee (> L.Coin 0)

  case txOuts balancedContent of
    [TxOut outAddr outValue _ _] -> do
      H.note_ "Check that the output is at the change address"
      outAddr === address
      H.note_ "Check that the output's lovelace equals the declared value minus the fee"
      txOutValueToLovelace outValue === L.Coin 150_000_000 - fee
    outs -> do
      H.annotateShow outs
      H.annotate "Expected exactly one output"
      H.failure

-- | 'estimateBalancedTxBody' folds surplus native assets into the change output
-- alongside the surplus ada, rather than discarding them.
prop_estimate_balanced_tx_body_keeps_native_assets_in_change :: Property
prop_estimate_balanced_tx_body_keeps_native_assets_in_change = H.propertyOnce $ do
  let meo = MaryEraOnwardsConway
      sbe = convert meo

  ledgerPParams <-
    H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  assetName <- mkAssetName "testtoken"
  let address = mkKeyHashAddress sbe
      fundingTxIn = mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      testPolicyId = PolicyId . ScriptHash $ L.ScriptHash "1c14ee8e58fbcbd48dc7367c95a63fd1d937ba989820015db16ac7e5"
      assetId = AssetId testPolicyId assetName
      totalValue = fromList [(AdaAssetId, 150_000_000), (assetId, 10)]
      explicitValue = fromList [(AdaAssetId, 10_000_000), (assetId, 3)]
      explicitOut =
        TxOut
          address
          (TxOutValueShelleyBased sbe $ toLedgerValue meo explicitValue)
          TxOutDatumNone
          ReferenceScriptNone
      content =
        defaultTxBodyContent sbe
          & setTxIns [(fundingTxIn, BuildTxWith (KeyWitness KeyWitnessForSpending))]
          & setTxOuts [explicitOut]
          & setTxProtocolParams (pure $ pure (LedgerProtocolParameters ledgerPParams))

  (BalancedTxBody balancedContent _ _changeOut fee) <-
    H.leftFail $
      estimateBalancedTxBody
        meo
        content
        ledgerPParams
        mempty
        mempty
        mempty
        (L.Coin 0)
        1
        0
        0
        address
        totalValue

  H.note_ "Check that fee is greater than zero"
  H.assertWith fee (> L.Coin 0)

  case txOuts balancedContent of
    [_, TxOut outAddr outValue _ _] -> do
      H.note_ "Check that the second output is at the change address"
      outAddr === address
      H.note_ "Check that the change holds the surplus ada and the surplus tokens"
      let expectedValue =
            fromList
              [ (AdaAssetId, 150_000_000 - 10_000_000 - lovelaceToQuantity fee)
              , (assetId, 7)
              ]
      txOutValueToValue outValue === expectedValue
    outs -> do
      H.annotateShow outs
      H.annotate "Expected exactly two outputs"
      H.failure

-- | 'estimateBalancedTxBody' rejects a transaction whose outputs spend native
-- assets that are not present in the declared available value.
prop_estimate_balanced_tx_body_fails_on_undeclared_native_assets :: Property
prop_estimate_balanced_tx_body_fails_on_undeclared_native_assets = H.propertyOnce $ do
  let meo = MaryEraOnwardsConway
      sbe = convert meo

  ledgerPParams <-
    H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  assetName <- mkAssetName "testtoken"
  let address = mkKeyHashAddress sbe
      fundingTxIn = mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      testPolicyId = PolicyId . ScriptHash $ L.ScriptHash "1c14ee8e58fbcbd48dc7367c95a63fd1d937ba989820015db16ac7e5"
      assetId = AssetId testPolicyId assetName
      explicitValue = fromList [(AdaAssetId, 10_000_000), (assetId, 3)]
      explicitOut =
        TxOut
          address
          (TxOutValueShelleyBased sbe $ toLedgerValue meo explicitValue)
          TxOutDatumNone
          ReferenceScriptNone
      content =
        defaultTxBodyContent sbe
          & setTxIns [(fundingTxIn, BuildTxWith (KeyWitness KeyWitnessForSpending))]
          & setTxOuts [explicitOut]
          & setTxProtocolParams (pure $ pure (LedgerProtocolParameters ledgerPParams))

  case estimateBalancedTxBody
    meo
    content
    ledgerPParams
    mempty
    mempty
    mempty
    (L.Coin 0)
    1
    0
    0
    address
    (lovelaceToValue 150_000_000) of
    Left (TxFeeEstimationBalanceError (TxBodyErrorBalanceNegative _ _)) -> H.success
    Left err -> H.annotateShow err >> H.failure
    Right _ ->
      H.annotate "Expected TxBodyErrorBalanceNegative but tx balanced successfully"
        >> H.failure

-- | 'estimateBalancedTxBody' rejects a transaction whose certificate deposits exceed the declared available ada.
prop_estimate_balanced_tx_body_fails_when_deposits_exceed_declared_ada :: Property
prop_estimate_balanced_tx_body_fails_when_deposits_exceed_declared_ada = H.propertyOnce $ do
  let meo = MaryEraOnwardsConway
      sbe = convert meo

  ledgerPParams0 <-
    H.readJsonFileOk "test/cardano-api-test/files/input/protocol-parameters/conway.json"

  -- the fixture's own stakeAddressDeposit is 0, so force a realistic non-zero key
  -- deposit here to make the registration certificate actually cost ada
  let keyDeposit = L.Coin 2_000_000
      ledgerPParams = ledgerPParams0 & L.ppKeyDepositL .~ keyDeposit
      declaredAda = L.Coin (L.unCoin keyDeposit `div` 2)

  let address = mkKeyHashAddress sbe
      fundingTxIn = mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      stakeKeyHash = L.KeyHash "ebe9de78a37f84cc819c0669791aa0474d4f0a764e54b9f90cfe2137"
      stakeCred = StakeCredentialByKey $ StakeKeyHash stakeKeyHash
      certs =
        [
          ( Exp.Certificate
              (L.ConwayTxCertDeleg (L.ConwayRegCert (toShelleyStakeCredential stakeCred) (L.SJust keyDeposit)))
          , Nothing
          )
        ]
      content =
        defaultTxBodyContent sbe
          & setTxIns [(fundingTxIn, BuildTxWith (KeyWitness KeyWitnessForSpending))]
          & setTxCertificates (mkTxCertificates sbe certs)
          & setTxProtocolParams (pure $ pure (LedgerProtocolParameters ledgerPParams))

  case estimateBalancedTxBody
    meo
    content
    ledgerPParams
    mempty
    mempty
    mempty
    (L.Coin 0)
    1
    0
    0
    address
    (lovelaceToValue declaredAda) of
    Left err@(TxFeeEstimationBalanceError (TxBodyErrorBalanceNegative _ _)) -> do
      -- force the error fully: a mis-ordered guard could embed a thunk that only
      -- throws the ledger's "Illegal Value in TxOut" error when evaluated
      _ <- H.evalNF $ show err
      H.success
    Left err -> do
      _ <- H.evalNF $ show err
      H.failure
    Right _ ->
      H.annotate "Expected TxFeeEstimationBalanceError but tx balanced successfully"
        >> H.failure

-- * Utilities

mkSimpleUTxOs :: ShelleyBasedEra ConwayEra -> UTxO ConwayEra
mkSimpleUTxOs sbe =
  UTxO
    [
      ( mkTxIn "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53#0"
      , TxOut
          (mkKeyHashAddress sbe)
          ( lovelaceToTxOutValue
              sbe
              2_000_000_000
          )
          TxOutDatumNone
          ReferenceScriptNone
      )
    ]

tests :: TestTree
tests =
  testGroup
    "Test.Cardano.Api.Typed.TxBody"
    [ testProperty
        "makeTransactionBodyAutoBalance invariants"
        prop_make_transaction_body_autobalance_invariants
    , testProperty
        "makeTransactionBodyAutoBalance no change"
        prop_make_transaction_body_autobalance_no_change
    , testProperty
        "makeTransactionBodyAutoBalance test correct fees when mutli-asset tx"
        prop_make_transaction_body_autobalance_return_correct_fee_for_multi_asset
    , testProperty
        "makeTransactionBodyAutoBalance autobalances when deregistering certificates"
        prop_make_transaction_body_autobalance_when_deregistering_certs
    , testGroup
        "Dijkstra pool updates charge once for each required certificate witness"
        [ testProperty (caseName testCase) (prop_pool_update_witness_fees testCase)
        | testCase <- poolUpdateCases
        ]
    , testProperty
        "Conway pool re-registration charges the operator and every owner once"
        prop_conway_pool_registration_witness_fees
    , testProperty
        "calcMinFeeRecursive uses the pool state for a Dijkstra pool update"
        prop_pool_update_calc_min_fee_recursive
    , testProperty
        "calcMinFeeRecursive ignores sub-transaction pool updates of a script-invalid transaction"
        prop_pool_update_calc_min_fee_recursive_script_invalid
    , testGroup
        "Native minting policy signatures are charged by both balancers"
        [ testProperty "policy in the transaction" (prop_native_mint_witness_fees False)
        , testProperty "policy as a reference script" (prop_native_mint_witness_fees True)
        ]
    , testProperty
        "Governance actions are preserved by autobalance"
        prop_ensure_gov_actions_are_preserved_by_autobalance
    , testProperty
        "makeTransactionBodyAutoBalance fails on zero ada balance with negative assets"
        prop_make_transaction_body_auto_balance_fails_on_zero_ada_negative_assets
    , testProperty
        "estimateBalancedTxBody balances a transaction with no outputs"
        prop_estimate_balanced_tx_body_balances_without_outputs
    , testProperty
        "estimateBalancedTxBody keeps native assets in the change output"
        prop_estimate_balanced_tx_body_keeps_native_assets_in_change
    , testProperty
        "estimateBalancedTxBody fails when an output spends undeclared native assets"
        prop_estimate_balanced_tx_body_fails_on_undeclared_native_assets
    , testProperty
        "estimateBalancedTxBody fails when certificate deposits exceed the declared ada"
        prop_estimate_balanced_tx_body_fails_when_deposits_exceed_declared_ada
    ]
