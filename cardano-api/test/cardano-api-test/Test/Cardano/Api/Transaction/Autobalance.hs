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
import Data.Default (def)
import Data.Function
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import GHC.Exts (IsList (..))
import Lens.Micro ((.~))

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
import Test.Tasty (TestTree, testGroup)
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

prop_pool_update_witness_fees :: Property
prop_pool_update_witness_fees = H.withTests 10 $ H.property $ do
  fundingTxId <- forAll genTxId
  poolId <- unStakePoolKeyHash <$> forAll (genVerificationKeyHash AsStakePoolKey)
  owner <- unStakeKeyHash <$> forAll (genVerificationKeyHash AsStakeKey)
  blsKey <- toLedgerBlsKey <$> forAll (genSigningKey AsBlsKey)
  let era = Exp.DijkstraEra
      apiEra = convert era
      address = mkKeyHashAddress apiEra
      input = TxIn fundingTxId . TxIx
      funding =
        TxOut
          address
          (lovelaceToTxOutValue apiEra 100_000_000)
          TxOutDatumNone
          ReferenceScriptNone
      utxo = UTxO $ fromList [(input index, funding) | index <- [0 .. 2]]
      pool = def{L.sppId = poolId, L.sppOwners = Set.singleton owner, L.sppCost = L.Coin 350_000_000}
      otherCost = pool{L.sppCost = L.Coin 400_000_000}
      registered poolParams =
        def
          { L.psStakePools =
              M.singleton poolId $
                L.mkStakePoolState (CS.EpochNo 0) L.SNothing mempty mempty L.SNothing poolParams
          }
      pending = (registered otherCost){L.psFutureStakePoolParams = M.singleton poolId pool}
      certificate = Exp.makeStakePoolRegistrationCertificate pool{L.sppBlsKey = L.SJust blsKey}
      params = dijkstraTestParams
      protocolParams = LedgerProtocolParameters params
      baseBody =
        defaultTxBodyContent apiEra
          & setTxIns [(input 0, BuildTxWith $ KeyWitness KeyWitnessForSpending)]
          & setTxProtocolParams (pure $ pure protocolParams)
      experimentalBody =
        Exp.defaultTxBodyContent
          & Exp.setTxIns [(input 0, Exp.AnyKeyWitnessPlaceholder)]
          & Exp.setTxProtocolParams params
      certificates cert = Exp.mkTxCertificates era [(cert, Exp.AnyKeyWitnessPlaceholder)]
      -- Keep the existing input allowance separate from the ledger's funding key.
      requiredKeys certificateKeys = 1 + certificateKeys + estimateTransactionKeyWitnessCount baseBody
      checkExperimental poolState certificateKeys signed = do
        let content =
              experimentalBody
                & Exp.setTxCertificates (certificates certificate)
                & Exp.setTxSignedSubTransactions signed
        (tx, balanced) <-
          H.leftFail $
            Exp.makeTransactionBodyAutoBalance
              testSystemStart
              testEpochInfo
              params
              poolState
              mempty
              (toLedgerUTxO apiEra utxo)
              content
              address
              Nothing
        Exp.txFee balanced === Exp.evaluateTransactionFee params tx (requiredKeys certificateKeys) 0 0
      checkBoth poolState certificateKeys = do
        H.annotateShow poolState
        let content = baseBody & setTxCertificates (mkTxCertificates apiEra [(certificate, Nothing)])
        BalancedTxBody _ body _ fee <-
          H.leftFail $
            makeTransactionBodyAutoBalance
              apiEra
              testSystemStart
              testEpochInfo
              protocolParams
              poolState
              mempty
              utxo
              content
              address
              Nothing
        fee === evaluateTransactionFee apiEra params body (requiredKeys certificateKeys) 0 0
        checkExperimental poolState certificateKeys []
  -- The operator always signs. The owner signs only if the latest pool cost changes.
  checkBoth (registered pool) 1
  checkBoth (registered otherCost) 2
  checkBoth pending 1
  let signUpdate index poolParams =
        forAll . genSignedSubTransaction $
          Exp.defaultSubTxBodyContent
            & Exp.setTxIns [(input index, Exp.AnyKeyWitnessPlaceholder)]
            & Exp.setTxCertificates (certificates $ Exp.makeStakePoolRegistrationCertificate poolParams)
  same <- signUpdate 1 pool
  different <- signUpdate 2 otherCost
  checkExperimental (registered pool) 2 [same, different]
  checkExperimental (registered pool) 1 [different, same]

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
    , testProperty
        "Dijkstra pool updates charge once for each required certificate witness"
        prop_pool_update_witness_fees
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
