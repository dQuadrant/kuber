{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Builds the requests in TransactionJSON on the offline chain and looks at the resulting transactions.
module Test.TxBuilderTest (tests) where

import Cardano.Api
import qualified Cardano.Api.Ledger as L
import Cardano.Kuber.Api
import qualified Cardano.Kuber.Data.Parsers as Parsers
import Cardano.Kuber.Util (splitMetadataStrings, timestampToSlotEither)
import qualified Cardano.Ledger.Api as Ledger
import Control.Lens ((&), (.~), (^.))
import Control.Monad (foldM, forM_)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word16, Word8)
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
      testCase "protocol parameters keep every fee field" $ do
        parameters <- unLedgerProtocolParameters <$> protocolParameters
        parameters ^. Ledger.ppMinFeeAL @?= L.Coin 44
        parameters ^. Ledger.ppMinFeeBL @?= L.Coin 155381
        parameters ^. Ledger.ppMinFeeRefScriptCostPerByteL @?= perByte 15,
      testCase "a parameter update keeps every fee field" $ do
        request <-
          parse $
            A.object
              [ "selections" A..= [T.replicate 64 "1" <> "#0"],
                "proposals"
                  A..= [ A.object
                           [ "refundAccount" A..= A.String "stake_test1urwc7h295x25uzhv78du4w9z7u3k2tm8a40mqmywcfly9nq4ahkk4",
                             "anchor" A..= A.object ["url" A..= A.String "https://example.com", "dataHash" A..= T.replicate 64 "0"],
                             "parameterupdate" A..= A.object ["minFeeA" A..= A.Number 45, "minFeeB" A..= A.Number 200000, "minFeeRefScriptCostPerByte" A..= A.Number 20]
                           ]
                       ]
              ]
        tx <- buildTx request
        [update | Ledger.ParameterChange _ update _ <- Ledger.pProcGovAction <$> toList (ledgerBody tx ^. Ledger.proposalProceduresTxBodyL)]
          @?= [ Ledger.emptyPParamsUpdate
                  & Ledger.ppuMinFeeAL .~ L.SJust (L.Coin 45)
                  & Ledger.ppuMinFeeBL .~ L.SJust (L.Coin 200000)
                  & Ledger.ppuMinFeeRefScriptCostPerByteL .~ L.SJust (perByte 20)
              ],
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
        wallet <- Parsers.parseAddress "addr_test1qpw57k84mzwmpqyx6n9smye79mxt8rqpfpvx7p6chz95sm7a3aw5tgv4fc9weuwme2u29aerv5hk0m2lkpkgasn7gtxqwen0r7"
        let unit = unsafeHashableScriptData $ ScriptDataConstructor 0 []
            mint = txWalletAddress wallet <> txMints [TxMintData (TxMintingReferenceScript (utxo 0x44 0) Nothing (Just unit)) [(token, 1)] Map.empty]
        readRequest "mintByPlutusReference" >>= sameTx mint
        withCollateral <- buildTx $ mint <> txCollateral (utxo 0x11 0)
        collateralOf withCollateral @?= Set.singleton (utxo 0x11 0)
        payment <-
          parse $
            A.object
              [ "outputs"
                  A..= [ A.object
                           [ "address" A..= serialiseAddress wallet,
                             "value" A..= A.Number 5000000,
                             "datum" A..= A.object ["constructor" A..= A.Number 0, "fields" A..= ([] :: [Int])],
                             "inlineDatum" A..= False
                           ]
                       ]
              ]
        sameTx (txWalletAddress wallet <> txPayToScriptWithDataInTx wallet (lovelaceToValue $ L.Coin 5000000) unit) (txWalletAddress wallet <> payment),
      testCase "a long text in the metadata is split into parts of 64 bytes" $
        forM_ [T.replicate 17 "🙂", T.replicate 9 "words 🙂🙂🙂🙂 ", " " <> T.replicate 30 "語🙂", T.replicate 99 "ab"] $ \text -> do
          let parts = case Map.elems $ splitMetadataStrings $ Map.singleton 1 $ A.String text of
                [A.Array values] -> [part | A.String part <- toList values]
                _ -> []
          T.concat parts @?= text
          assertBool (show parts) $ all ((<= 64) . BS.length . encodeUtf8) parts,
      testCase "a refund alone does not leave the transaction without an input" $ do
        tx <- readRequest "deregisterStake" >>= buildTx
        inputsOf tx @?= Set.singleton (utxo 0x11 0),
      testCase "a time before the chain start has no slot" $ do
        let slotOf = either (const Nothing) Just . timestampToSlotEither systemStart eraHistory
        map slotOf [1767225599, 1767225600, 1767225700] @?= [Nothing, Just 0, Just 100]
    ]

-- | Build a transaction. The functions of the ledger check that it is balanced, and that its fee is enough but not much too high.
buildTx :: TxBuilder -> IO (Tx ConwayEra)
buildTx request = do
  utxos <- offlineUtxos
  parameters <- protocolParameters
  tx <- evaluateKontract (OfflineChain utxos) (snd <$> executeRawTxBuilder request parameters) >>= either (assertFailure . show) pure
  let body = getTxBody tx
      ledgerParameters = unLedgerProtocolParameters parameters
      L.Coin fee = ledgerBody tx ^. Ledger.feeTxBodyL
      L.Coin minimumFee = calculateMinTxFee shelleyBasedEra ledgerParameters utxos body 0
  txOutValueToValue (evaluateTransactionBalance shelleyBasedEra ledgerParameters Set.empty stakeDeposits utxos body) @?= mempty
  assertBool ("The fee is " ++ show fee ++ ", the minimum is " ++ show minimumFee) $ minimumFee <= fee && fee < minimumFee + 20000
  pure tx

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

votesOf :: Tx ConwayEra -> Map L.Voter (Map L.GovActionId L.Vote)
votesOf tx = Map.map (Map.map L.vProcVote) $ L.unVotingProcedures $ ledgerBody tx ^. L.votingProceduresTxBodyL

inputsOf, referenceInputsOf, collateralOf :: Tx ConwayEra -> Set TxIn
inputsOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.inputsTxBodyL
referenceInputsOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.referenceInputsTxBodyL
collateralOf tx = Set.map fromShelleyTxIn $ ledgerBody tx ^. Ledger.collateralInputsTxBodyL

-- | A field of the NFT metadata, which has the label 721. Every key of the path must be text.
nftField :: Tx ConwayEra -> [Text] -> Maybe TxMetadataValue
nftField tx path = do
  TxMetadata labels <- case txMetadata $ getTxBodyContent $ getTxBody tx of
    TxMetadataInEra _ metadata -> Just metadata
    TxMetadataNone -> Nothing
  nft <- Map.lookup 721 labels
  foldM (\value key -> case value of TxMetaMap fields -> lookup (TxMetaText key) fields; _ -> Nothing) nft path

ledgerBody :: Tx ConwayEra -> L.TxBody L.TopTx (ShelleyLedgerEra ConwayEra)
ledgerBody tx = case getTxBody tx of ShelleyTxBody _ body _ _ _ _ -> body

perByte :: Rational -> L.NonNegativeInterval
perByte = fromJust . L.boundRational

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
