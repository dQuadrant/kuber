{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Builds the requests in TransactionJSON on the offline chain and looks at the resulting transactions.
module Test.TxBuilderTest (tests) where

import Cardano.Api
import qualified Cardano.Api.Ledger as L
import Cardano.Kuber.Api
import qualified Cardano.Kuber.Data.Parsers as Parsers
import Cardano.Kuber.Util (addressInEraToPaymentKeyHash, splitMetadataStrings, timestampToSlotEither)
import qualified Cardano.Ledger.Api as Ledger
import Control.Lens ((&), (.~), (^.))
import Control.Monad (foldM, forM, forM_)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word16, Word64, Word8)
import Test.OfflineChain
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "TxBuilder"
    [ testCase "every voter keeps its own votes" $ do
        tx <- readRequest "votesOfTwoVoters" >>= buildTx
        votesOf tx
          @?= Map.fromList
            [ (dRep 0xaa, Map.fromList [(proposal 0x22 0, L.VoteYes), (proposal 0x33 1, L.Abstain)]),
              (dRep 0xbb, Map.fromList [(proposal 0x22 0, L.VoteNo)])
            ],
      testCase "the voter of a vote can have the name key, and the last vote counts" $
        forM_ [([True], L.VoteYes), ([True, False], L.VoteNo)] $ \(answers, counted) -> do
          request <-
            parse $
              A.object
                [ "selections" A..= [T.replicate 64 "1" <> "#0"],
                  "votes" A..= [A.object ["proposal" A..= (T.replicate 64 "2" <> "#0"), "key" A..= T.replicate 56 "a", "role" A..= A.String "drep", "vote" A..= answer] | answer <- answers]
                ]
          tx <- buildTx request
          votesOf tx @?= Map.singleton (dRep 0xaa) (Map.singleton (proposal 0x22 0) counted),
      testCase "all selected UTxOs can be spent" $ do
        tx <- readRequest "payFromTwoSelections" >>= buildTx
        inputsOf tx @?= Set.fromList [utxo 0x11 0, utxo 0x11 1],
      testCase "a mint uses the Plutus script of a UTxO outside the wallet" $ do
        request <- readRequest "mintByPlutusReference"
        tx <- buildTx request
        referenceInputsOf tx @?= Set.singleton (utxo 0x44 0)
        collateralOf tx @?= Set.singleton (utxo 0x11 1)
        withReference <- buildTx $ request <> txReferenceTxIn (utxo 0x11 1)
        collateralOf withReference @?= Set.singleton (utxo 0x44 1),
      testCase "a mint uses a simple script of the wallet, does not spend it, and is signed" $ do
        request <- readRequest "mintBySimpleReference"
        tx <- buildTx $ request <> txWalletSignKey policyKey
        -- The first UTxO can pay, but the change needs a second one.
        inputsOf tx @?= Set.fromList [utxo 0x11 0, utxo 0x11 1]
        referenceInputsOf tx @?= Set.singleton (utxo 0x44 1)
        withoutSecond <- buildTx $ request {txSelections = [TxSelectableTxIn [utxo 0x11 0, utxo 0x44 1]]} <> txWalletSignKey policyKey
        inputsOf withoutSecond @?= Set.singleton (utxo 0x11 0)
        collateralOf tx @?= Set.empty
        getTxWitnesses tx @?= [makeShelleyKeyWitness shelleyBasedEra (getTxBody tx) (WitnessPaymentKey policyKey)],
      testCase "a proposal uses the script of a UTxO outside the wallet" $ do
        request <- readRequest "proposalByReference"
        tx <- buildTx request
        referenceInputsOf tx @?= Set.singleton (utxo 0x44 0)
        collateralOf tx @?= Set.singleton (utxo 0x11 1)
        spendingIt <- buildTx $ request <> txConsumeTxIn (utxo 0x44 0)
        assertBool "The script UTxO is not spent" $ utxo 0x44 0 `Set.member` inputsOf spendingIt
        referenceInputsOf spendingIt @?= Set.empty,
      testCase "a request that a transaction cannot hold is refused with the reason" $ do
        let mint script value = A.object ["selections" A..= [wallet], "mints" A..= [A.object ["script" A..= script, "amount" A..= A.object ["Token" A..= value]]]]
            sig = A.object ["type" A..= A.String "sig", "keyHash" A..= T.replicate 56 "a"]
            guardScript = A.object ["type" A..= A.String "guard", "credential" A..= A.object ["keyHash" A..= T.replicate 56 "a"]]
            selection index = A.object ["selections" A..= [T.replicate 64 "1" <> "#" <> index]]
        _ <- parse $ selection "65535" :: IO TxBuilder
        refused "Invalid InputSelection" $ selection "65536"
        refused "not supported" $ mint guardScript $ A.Number 1
        forM_ [A.Bool True, A.Null, A.Number 1.5] $ \value ->
          refused "BadMetadata" $ mint sig $ A.object ["amount" A..= A.Number 1, "metadata" A..= A.object ["721" A..= A.object ["field" A..= value]]],
      testCase "a proposal becomes the action it names, in any spelling" $
        forM_ proposalActions $ \(key, value, action) ->
          forM_ [key, T.toLower key] $ \spelling -> do
            tx <- parse (proposalOf [Key.fromText spelling A..= value]) >>= buildTx
            actionsOf tx @?= [action],
      testCase "a proposal keeps the previous action it names" $
        forM_ [(key, value) | (key, value, _) <- proposalActions, key `notElem` ["info", "withdraw"]] $ \(key, value) -> do
          request <- parse $ proposalOf [Key.fromText key A..= value, "prevGovAction" A..= (T.replicate 64 "2" <> "#0")]
          tx <- buildTx request
          map previousOf (actionsOf tx) @?= [Just $ proposal 0x22 0]
          parse (A.toJSON request) >>= sameTx request,
      testCase "a parameter update can have the prevGovAction of kuber-client" $ do
        let update fields = proposalOf ["parameterUpdate" A..= A.object ("maxTxSize" A..= A.Number 16400 : fields)]
        request <- parse $ update []
        parse (update ["prevGovAction" A..= A.String ""]) >>= sameTx request,
      testCase "a wrong proposal is refused with the reason" $
        forM_
          [ ("only one action", ["info" A..= True, "hardFork" A..= valueOf "hardFork"]),
            ("given twice", ["hardfork" A..= valueOf "hardFork", "hardFork" A..= valueOf "hardFork"]),
            ("noConfidence", ["noConfidence" A..= False]),
            ("quorum", ["updateCommittee" A..= A.object ["quorum" A..= A.Number 1.5]]),
            ("Invalid key: members", ["updateCommittee" A..= A.object ["quorum" A..= A.Number 0.5, "members" A..= A.object []]]),
            ("Invalid key: script", ["newConstitution" A..= A.object ["url" A..= A.String "https://example.com/c", "dataHash" A..= T.replicate 64 "1", "script" A..= T.replicate 56 "b"]]),
            ("Invalid key: utxoCostPerByte", ["parameterUpdate" A..= A.object ["govActionDeposit" A..= A.Number 50000000000, "utxoCostPerByte" A..= A.Number 4000]])
          ]
          $ \(reason, fields) -> refused reason $ proposalOf fields,
      testCase "the server reads a proposal of the Haskell client" $ do
        byReference <- readRequest "proposalByReference"
        withScript <-
          parse $
            proposalOf
              [ "withdraw" A..= valueOf "withdraw",
                "guardrailScript" A..= A.String "186e32faa80a26810392fda6d559c7ed4721a65ce1c9d4ef3e1c87b4",
                "script" A..= plutusScript,
                "executionUnits" A..= A.object ["memory" A..= A.Number 500000, "steps" A..= A.Number 200000000]
              ]
        expected <- buildTx byReference
        tx <- buildTx withScript
        actionsOf tx @?= actionsOf expected
        unitsOf tx @?= [L.ExUnits 500000 200000000]
        withoutScript <- forM proposalActions $ \(key, value, _) -> parse $ proposalOf [Key.fromText (T.toLower key) A..= value]
        forM_ (byReference : withScript : withoutScript) $ \request -> parse (A.toJSON request) >>= sameTx request,
      testCase "the server reads a script input of the Haskell client" $ do
        let input index fields = A.object $ ["utxo" A..= (T.replicate 64 "5" <> index), "redeemer" A..= unit] ++ fields
            unit = A.object ["constructor" A..= A.Number 0, "fields" A..= ([] :: [Int])]
        request <-
          parse $
            A.object
              [ "selections" A..= [T.replicate 64 "1" <> "#0"],
                "inputs"
                  A..= [ input "#0" ["script" A..= (T.replicate 64 "4" <> "#0"), "executionUnits" A..= A.object ["memory" A..= A.Number 500000, "steps" A..= A.Number 200000000]],
                         input "#1" ["script" A..= plutusScript, "datum" A..= unit]
                       ]
              ]
        tx <- buildTx request
        inputsOf tx @?= Set.fromList [utxo 0x55 0, utxo 0x55 1]
        parse (A.toJSON request) >>= sameTx request
        -- The same inputs with their UTxOs, and a UTxO of the wallet that has a script
        UTxO utxos <- offlineUtxos
        script <- parse plutusScript :: IO TxPlutusScript
        address <- Parsers.parseAddress wallet
        let known index = (utxo 0x55 index, utxos Map.! utxo 0x55 index)
            emptyData = unsafeHashableScriptData $ ScriptDataConstructor 0 []
            units = Just $ ExecutionUnits {executionSteps = 300000000, executionMemory = 600000}
            withUtxos =
              txWalletUtxo (utxo 0x44 1) (utxos Map.! utxo 0x44 1)
                <> uncurry (txRedeemUtxoWithReferenceScript $ utxo 0x44 0) (known 0) emptyData units
                <> uncurry txRedeemUtxoWithDatum (known 1) script emptyData emptyData units
                <> txPayTo address (lovelaceToValue $ L.Coin 12000000)
        txWithUtxos <- buildTx withUtxos
        inputsOf txWithUtxos @?= Set.fromList [utxo 0x44 1, utxo 0x55 0, utxo 0x55 1]
        unitsOf txWithUtxos @?= [L.ExUnits 600000 300000000, L.ExUnits 600000 300000000]
        parse (A.toJSON withUtxos) >>= sameTx withUtxos,
      testCase "a proposal without a script stays next to one with a script" $ do
        withScript <- readRequest "proposalByReference"
        info <- parse $ proposalOf ["info" A..= True]
        expected <- mapM (fmap actionsOf . buildTx) [withScript, info]
        tx <- buildTx $ withScript <> info
        Set.fromList (actionsOf tx) @?= Set.fromList (concat expected),
      testCase "a proposal that is given twice is refused" $ do
        info <- parse $ proposalOf ["info" A..= True, "deposit" A..= A.Number 1000000]
        build (info <> info) >>= either (\e -> assertBool (show e) $ "given twice" `isInfixOf` show e) (const $ assertFailure "It was built"),
      testCase "the change takes a UTxO with a datum or a script only if no other is enough" $ do
        let payment selections = parse $ A.object ["selections" A..= (selections :: [T.Text]), "outputs" A..= [A.object ["address" A..= wallet, "value" A..= A.Number 199999500000]]]
        tx <- payment [wallet] >>= buildTx
        inputsOf tx @?= Set.fromList [utxo 0x11 0, utxo 0x11 1]
        onlyWithScript <- payment [T.replicate 64 "1" <> "#0", T.replicate 64 "4" <> "#1"] >>= buildTx
        inputsOf onlyWithScript @?= Set.fromList [utxo 0x11 0, utxo 0x44 1],
      testCase "the Haskell client reads the protocol parameters of the server" $ do
        parameters <- protocolParameters
        fromServer <- parse $ A.toJSON parameters
        unLedgerProtocolParameters fromServer @?= unLedgerProtocolParameters parameters,
      testCase "several collaterals count once" $ do
        let request lovelace =
              A.object
                [ "selections" A..= [wallet],
                  "collaterals" A..= [T.replicate 64 "1" <> "#0", T.replicate 64 "1" <> "#1"],
                  "outputs" A..= [A.object ["address" A..= wallet, "value" A..= A.Number lovelace]]
                ]
        -- The two collaterals have 200003 ADA, so the payment needs another UTxO, too.
        tx <- parse (request 200004000000) >>= buildTx
        assertBool "Not enough inputs" $ Set.size (inputsOf tx) > 1
        refused "Missing Balance" $ request 300000000000,
      testCase "every protocol parameter is read, in an update and in given parameters" $ do
        models <- costModels
        let values = ("CostModels", "costModels", models) : parameterValues
            version = A.object ["major" A..= A.Number 11, "minor" A..= A.Number 0]
            fields = A.object [Key.fromText name A..= value | (name, _, value) <- values]
            fieldsOfLedger = A.object [Key.fromText name A..= value | (_, name, value) <- values]
            with key value = \case A.Object object -> A.Object $ KeyMap.insert key value object; other -> other
        request <- parse $ proposalOf ["parameterUpdate" A..= fields]
        tx <- buildTx request
        [A.toJSON update | L.ParameterChange _ update _ <- actionsOf tx] @?= [fieldsOfLedger]
        parse (A.toJSON request) >>= sameTx request
        given <- parse $ with "ProtocolVersion" version fields
        A.toJSON (given :: LedgerProtocolParameters ConwayEra) @?= with "protocolVersion" version fieldsOfLedger
        case A.fromJSON $ with "txFeePerBite" (A.Number 1) fields :: A.Result (LedgerProtocolParameters ConwayEra) of
          A.Error message -> assertBool message $ "Invalid key: txFeePerBite" `isInfixOf` message
          A.Success _ -> assertFailure "An unknown parameter was accepted",
      testCase "the metadata of a token is below its policy and name" $ do
        request <- readRequest "mintWithMetadata"
        tx <- buildTx request
        let policy = "34e6054e3e74ecf4a9b6eb4e34a865f6b0b5fee85e6a9bfba0d2d025"
        map
          (nftField tx)
          [["version"], [policy, "Token", "name"], [policy, "Token", "image"], [policy, "123", "name"], [policy, "ff", "name"]]
          @?= map Just [TxMetaNumber 1, TxMetaText "Name in the metadata of the transaction", TxMetaText "ipfs://first", TxMetaText "Second token", TxMetaText "Third token"]
        -- The Haskell client sends the request as JSON.
        parse (A.toJSON request) >>= sameTx request,
      testCase "the Haskell functions build the same transactions as JSON" $ do
        token <- Parsers.parseAssetName "Token"
        address <- Parsers.parseAddress wallet
        let unit = unsafeHashableScriptData $ ScriptDataConstructor 0 []
            mint = txWalletAddress address <> txMints [TxMintData (TxMintingReferenceScript (utxo 0x44 0) Nothing (Just unit)) [(token, 1)] Map.empty]
        readRequest "mintByPlutusReference" >>= sameTx mint
        withCollateral <- buildTx $ mint <> txCollateral (utxo 0x11 0)
        collateralOf withCollateral @?= Set.singleton (utxo 0x11 0)
        let withDatum = txWalletAddress address <> txPayToScriptWithDataInTx address (lovelaceToValue $ L.Coin 5000000) unit
        payment <-
          parse $
            A.object
              [ "outputs"
                  A..= [ A.object
                           [ "address" A..= wallet,
                             "value" A..= A.Number 5000000,
                             "datum" A..= A.object ["constructor" A..= A.Number 0, "fields" A..= ([] :: [Int])],
                             "inlineDatum" A..= False
                           ]
                       ]
              ]
        sameTx withDatum $ txWalletAddress address <> payment
        datumsOf <$> buildTx withDatum >>= (@?= [toAlonzoData unit]),
      testCase "a long text in the metadata is split into parts of 64 bytes" $
        forM_ [T.replicate 17 "🙂", T.replicate 9 "words 🙂🙂🙂🙂 ", " " <> T.replicate 30 "語🙂", T.replicate 99 "ab", "0x" <> T.replicate 40 "AB"] $ \text -> do
          let parts = case Map.elems $ splitMetadataStrings $ Map.singleton 1 $ A.String text of
                [A.Array values] -> [part | A.String part <- toList values]
                _ -> []
          T.concat parts @?= text
          assertBool (show parts) $ all ((<= 64) . BS.length . encodeUtf8) parts,
      testCase "a value in hex stays bytes in the metadata, at most 64 in each part" $ do
        let sizes = [(31, [31]), (32, [32]), (64, [64]), (100, [64, 36]), (128, [64, 64])]
        tx <- parse (A.object ["selections" A..= [wallet], "metadata" A..= A.object [Key.fromString (show size) A..= ("0x" <> T.replicate size "ab") | (size, _) <- sizes]]) >>= buildTx
        metadataOf tx
          @?= Map.fromList
            [ (fromIntegral size, case map (TxMetaBytes . (`BS.replicate` 0xab)) parts of [whole] -> whole; several -> TxMetaList several)
              | (size, parts) <- sizes
            ],
      testCase "a refund alone does not leave the transaction without an input" $ do
        tx <- readRequest "deregisterStake" >>= buildTx
        inputsOf tx @?= Set.singleton (utxo 0x11 0),
      testCase "a time before the chain start has no slot" $ do
        let slotOf = either (const Nothing) Just . timestampToSlotEither systemStart eraHistory
        map slotOf [1767225599, 1767225600, 1767225700] @?= [Nothing, Just 0, Just 100]
    ]

build :: TxBuilder -> IO (Either FrameworkError (Tx ConwayEra))
build request = do
  utxos <- offlineUtxos
  parameters <- protocolParameters
  evaluateKontract (OfflineChain utxos) $ snd <$> executeRawTxBuilder request parameters

-- | Build a transaction. The functions of the ledger check that it is balanced, and that its fee is enough but not much too high.
buildTx :: TxBuilder -> IO (Tx ConwayEra)
buildTx request = do
  utxos <- offlineUtxos
  parameters <- protocolParameters
  tx <- build request >>= either (assertFailure . show) pure
  let body = getTxBody tx
      ledgerParameters = unLedgerProtocolParameters parameters
      L.Coin fee = ledgerBody tx ^. Ledger.feeTxBodyL
      L.Coin minimumFee = calculateMinTxFee shelleyBasedEra ledgerParameters utxos body $ fromIntegral $ length $ scriptKeys utxos tx
  txOutValueToValue (evaluateTransactionBalance shelleyBasedEra ledgerParameters Set.empty stakeDeposits utxos body) @?= mempty
  assertBool ("The fee is " ++ show fee ++ ", the minimum is " ++ show minimumFee) $ minimumFee <= fee && fee < minimumFee + 20000
  pure tx

-- | The keys that only the simple scripts of a transaction name. The ledger does not know that they sign.
scriptKeys :: UTxO ConwayEra -> Tx ConwayEra -> Set (Hash PaymentKey)
scriptKeys (UTxO utxos) tx = foldMap keysOf (attached ++ referenced) `Set.difference` Set.fromList (mapMaybe ownerOf $ Set.toList $ inputsOf tx)
  where
    attached = case getTxBody tx of ShelleyTxBody _ _ scripts _ _ _ -> [script | ScriptInEra _ (SimpleScript script) <- map (fromShelleyBasedScript shelleyBasedEra) scripts]
    referenced = [script | Just (TxOut _ _ _ (ReferenceScript _ (ScriptInAnyLang _ (SimpleScript script)))) <- map (`Map.lookup` utxos) $ Set.toList $ referenceInputsOf tx]
    ownerOf txin = Map.lookup txin utxos >>= \(TxOut address _ _ _) -> addressInEraToPaymentKeyHash address
    keysOf = \case
      RequireSignature key -> Set.singleton key
      RequireAllOf scripts -> foldMap keysOf scripts
      RequireAnyOf scripts -> foldMap keysOf scripts
      RequireMOf _ scripts -> foldMap keysOf scripts
      _ -> mempty

sameTx :: TxBuilder -> TxBuilder -> Assertion
sameTx actual expected = do
  tx <- buildTx actual
  expectedTx <- buildTx expected
  tx @?= expectedTx

readRequest :: FilePath -> IO TxBuilder
readRequest = readTransactionJson

parse :: (A.FromJSON a) => A.Value -> IO a
parse json = case A.fromJSON json of
  A.Success value -> pure value
  A.Error message -> assertFailure message

-- | The request is refused, and the error has the given text.
refused :: String -> A.Value -> Assertion
refused reason request = do
  result <- case A.fromJSON request of
    A.Error message -> pure message
    A.Success builder -> either show (const "It was built") <$> build builder
  assertBool (result ++ ": " ++ show request) $ reason `isInfixOf` result

-- | The protocol parameters: the name in a request, the name in the JSON of the ledger, and a value
parameterValues :: [(T.Text, T.Text, A.Value)]
parameterValues =
  [ ("MinFeeA", "txFeePerByte", A.Number 45),
    ("MinFeeB", "txFeeFixed", A.Number 200000),
    ("MinFeeRefScriptCostPerByte", "minFeeRefScriptCostPerByte", A.Number 16),
    ("MaxBBSize", "maxBlockBodySize", A.Number 100000),
    ("MaxTxSize", "maxTxSize", A.Number 20000),
    ("MaxBHSize", "maxBlockHeaderSize", A.Number 1200),
    ("KeyDeposit", "stakeAddressDeposit", A.Number 3000000),
    ("PoolDeposit", "stakePoolDeposit", A.Number 600000000),
    ("EMax", "poolRetireMaxEpoch", A.Number 20),
    ("NOpt", "stakePoolTargetNum", A.Number 600),
    ("A0", "poolPledgeInfluence", A.Number 0.4),
    ("Rho", "monetaryExpansion", A.Number 0.004),
    ("Tau", "treasuryCut", A.Number 0.3),
    ("MinPoolCost", "minPoolCost", A.Number 180000000),
    ("CoinsPerUTxOByte", "utxoCostPerByte", A.Number 4000),
    ("Prices", "executionUnitPrices", A.object ["priceMemory" A..= A.Number 0.06, "priceSteps" A..= A.Number 0.00008]),
    ("MaxTxExUnits", "maxTxExecutionUnits", A.object ["memory" A..= A.Number 15000000, "steps" A..= A.Number 11000000000]),
    ("MaxBlockExUnits", "maxBlockExecutionUnits", A.object ["memory" A..= A.Number 70000000, "steps" A..= A.Number 30000000000]),
    ("MaxValSize", "maxValueSize", A.Number 6000),
    ("CollateralPercentage", "collateralPercentage", A.Number 160),
    ("MaxCollateralInputs", "maxCollateralInputs", A.Number 4),
    ("PoolVotingThresholds", "poolVotingThresholds", A.object [key A..= A.Number 0.51 | key <- ["motionNoConfidence", "committeeNormal", "committeeNoConfidence", "hardForkInitiation", "ppSecurityGroup"]]),
    ("DRepVotingThresholds", "dRepVotingThresholds", A.object [key A..= A.Number 0.67 | key <- ["motionNoConfidence", "committeeNormal", "committeeNoConfidence", "updateToConstitution", "hardForkInitiation", "ppNetworkGroup", "ppEconomicGroup", "ppTechnicalGroup", "ppGovGroup", "treasuryWithdrawal"]]),
    ("CommitteeMinSize", "committeeMinSize", A.Number 8),
    ("CommitteeMaxTermLength", "committeeMaxTermLength", A.Number 150),
    ("GovActionLifetime", "govActionLifetime", A.Number 7),
    ("GovActionDeposit", "govActionDeposit", A.Number 60000000000),
    ("DRepDeposit", "dRepDeposit", A.Number 400000000),
    ("DRepActivity", "dRepActivity", A.Number 21)
  ]

-- | A request with one proposal. The fields name its action.
proposalOf :: [A.Pair] -> A.Value
proposalOf fields =
  A.object
    [ "selections" A..= [T.replicate 64 "1" <> "#0"],
      "proposals" A..= [A.object $ ["refundAccount" A..= stakeAddress, "anchor" A..= A.object ["url" A..= A.String "https://example.com", "dataHash" A..= T.replicate 64 "0"]] ++ fields]
    ]

-- | Every action: its key and value in a request, and what it is in the transaction
proposalActions :: [(T.Text, A.Value, L.GovAction (ShelleyLedgerEra ConwayEra))]
proposalActions =
  [ ("info", A.Bool True, L.InfoAction),
    ("noConfidence", A.Bool True, L.NoConfidence L.SNothing),
    ("hardFork", A.object ["protocolVersion" A..= A.object ["major" A..= A.Number 12, "minor" A..= A.Number 0]], L.HardForkInitiation L.SNothing $ L.ProtVer (fromJust $ L.mkVersion (12 :: Int)) 0),
    ("withdraw", A.object [Key.fromText stakeAddress A..= A.Number 1000000], L.TreasuryWithdrawals (Map.singleton (toShelleyStakeAddr $ fromJust $ deserialiseAddress AsStakeAddress stakeAddress) (L.Coin 1000000)) L.SNothing),
    ("parameterUpdate", A.object ["minFeeB" A..= A.Number 200000], L.ParameterChange L.SNothing (Ledger.emptyPParamsUpdate & Ledger.ppuMinFeeBL .~ L.SJust (L.Coin 200000)) L.SNothing),
    ( "newConstitution",
      A.object ["url" A..= A.String "https://example.com/c", "dataHash" A..= T.replicate 64 "1", "scriptHash" A..= T.replicate 56 "b"],
      L.NewConstitution L.SNothing $ L.Constitution (L.Anchor (fromJust $ L.textToUrl 64 "https://example.com/c") (L.unsafeMakeSafeHash $ fromJust $ L.hashFromBytes $ BS.replicate 32 0x11)) (L.SJust $ scriptHash 0xbb)
    ),
    ( "updateCommittee",
      A.object ["add" A..= A.object [Key.fromText (T.replicate 56 "a") A..= A.Number 50, Key.fromText ("scriptHash-" <> T.replicate 56 "b") A..= A.Number 60], "remove" A..= [T.replicate 56 "c"], "quorum" A..= A.Number 0.6],
      L.UpdateCommittee L.SNothing (Set.singleton $ keyHash 0xcc) (Map.fromList [(keyHash 0xaa, L.EpochNo 50), (L.ScriptHashObj $ scriptHash 0xbb, L.EpochNo 60)]) $ fromJust $ L.boundRational 0.6
    )
  ]
  where
    keyHash byte = L.KeyHashObj $ L.KeyHash $ fromJust $ L.hashFromBytes $ BS.replicate 28 byte
    scriptHash byte = toShelleyScriptHash $ either (error . show) id $ deserialiseFromRawBytes AsScriptHash $ BS.replicate 28 byte

-- | The value of an action in a request
valueOf :: T.Text -> A.Value
valueOf name = head [value | (key, value, _) <- proposalActions, key == name]

-- | The address and the stake address of the wallet in utxos.json
wallet, stakeAddress :: T.Text
wallet = "addr_test1qpw57k84mzwmpqyx6n9smye79mxt8rqpfpvx7p6chz95sm7a3aw5tgv4fc9weuwme2u29aerv5hk0m2lkpkgasn7gtxqwen0r7"
stakeAddress = "stake_test1urwc7h295x25uzhv78du4w9z7u3k2tm8a40mqmywcfly9nq4ahkk4"

actionsOf :: Tx ConwayEra -> [L.GovAction (ShelleyLedgerEra ConwayEra)]
actionsOf tx = Ledger.pProcGovAction <$> toList (ledgerBody tx ^. Ledger.proposalProceduresTxBodyL)

-- | The action that must be the last one before this action
previousOf :: L.GovAction (ShelleyLedgerEra ConwayEra) -> Maybe L.GovActionId
previousOf = \case
  L.ParameterChange previous _ _ -> idOf previous
  L.HardForkInitiation previous _ -> idOf previous
  L.NoConfidence previous -> idOf previous
  L.UpdateCommittee previous _ _ _ -> idOf previous
  L.NewConstitution previous _ -> idOf previous
  _ -> Nothing
  where
    idOf :: L.StrictMaybe (Ledger.GovPurposeId purpose) -> Maybe L.GovActionId
    idOf = fmap Ledger.unGovPurposeId . L.strictMaybeToMaybe

-- | The execution units of the scripts
unitsOf :: Tx ConwayEra -> [L.ExUnits]
unitsOf (ShelleyTx _ tx) = map snd $ Map.elems $ Ledger.unRedeemers $ tx ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL

-- | The datums next to the transaction
datumsOf :: Tx ConwayEra -> [Ledger.Data (ShelleyLedgerEra ConwayEra)]
datumsOf (ShelleyTx _ tx) = Map.elems $ Ledger.unTxDats $ tx ^. Ledger.witsTxL . Ledger.datsTxWitsL

votesOf :: Tx ConwayEra -> Map L.Voter (Map L.GovActionId L.Vote)
votesOf tx = Map.map (Map.map L.vProcVote) $ L.unVotingProcedures $ ledgerBody tx ^. L.votingProceduresTxBodyL

inputsOf, referenceInputsOf, collateralOf :: Tx ConwayEra -> Set TxIn
inputsOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.inputsTxBodyL
referenceInputsOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.referenceInputsTxBodyL
collateralOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.collateralInputsTxBodyL

metadataOf :: Tx ConwayEra -> Map Word64 TxMetadataValue
metadataOf tx = case txMetadata $ getTxBodyContent $ getTxBody tx of
  TxMetadataInEra _ (TxMetadata labels) -> labels
  TxMetadataNone -> mempty

-- | A field of the NFT metadata, which has the label 721. Every key of the path must be text.
nftField :: Tx ConwayEra -> [Text] -> Maybe TxMetadataValue
nftField tx path = do
  nft <- Map.lookup 721 $ metadataOf tx
  foldM (\value key -> case value of TxMetaMap fields -> lookup (TxMetaText key) fields; _ -> Nothing) nft path

ledgerBody :: Tx ConwayEra -> L.TxBody L.TopTx (ShelleyLedgerEra ConwayEra)
ledgerBody tx = case getTxBody tx of ShelleyTxBody _ body _ _ _ _ -> body

-- | The Plutus script in utxos.json. It accepts everything.
plutusScript :: A.Value
plutusScript = A.object ["type" A..= A.String "PlutusScriptV3", "description" A..= A.String "", "cborHex" A..= A.String "46450101002499"]

-- | The key of the simple script in utxos.json
policyKey :: SigningKey PaymentKey
policyKey = either (error . show) id $ deserialiseFromRawBytes (AsSigningKey AsPaymentKey) $ BS.replicate 32 0x55

-- | The DRep whose key hash repeats one byte
dRep :: Word8 -> L.Voter
dRep byte = L.DRepVoter $ L.KeyHashObj $ L.KeyHash $ fromJust $ L.hashFromBytes $ BS.replicate 28 byte

-- | The governance action of a transaction whose id repeats one byte
proposal :: Word8 -> Word -> L.GovActionId
proposal byte index = L.GovActionId (toShelleyTxId $ repeatedTxId byte) (L.GovActionIx $ fromIntegral index)

-- | An output of a transaction whose id repeats one byte
utxo :: Word8 -> Word16 -> TxIn
utxo byte index = TxIn (repeatedTxId byte) (TxIx index)

repeatedTxId :: Word8 -> TxId
repeatedTxId = either (error . show) id . deserialiseFromRawBytes AsTxId . BS.replicate 32
