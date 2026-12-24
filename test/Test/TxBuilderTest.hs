{-# LANGUAGE GADTs #-}

-- | Builds the requests in TransactionJSON on the offline chain and looks at the resulting transactions.
module Test.TxBuilderTest (tests) where

import Cardano.Api
import qualified Cardano.Api.Ledger as L
import Cardano.Kuber.Api
import qualified Cardano.Ledger.Api as Ledger
import Control.Lens ((^.))
import qualified Data.ByteString as BS
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import Data.Word (Word8)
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
            ]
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

readRequest :: FilePath -> IO TxBuilder
readRequest = readTransactionJson

votesOf :: Tx ConwayEra -> Map L.Voter (Map L.GovActionId L.Vote)
votesOf tx = Map.map (Map.map L.vProcVote) $ L.unVotingProcedures $ ledgerBody tx ^. L.votingProceduresTxBodyL

ledgerBody :: Tx ConwayEra -> L.TxBody L.TopTx (ShelleyLedgerEra ConwayEra)
ledgerBody tx = case getTxBody tx of ShelleyTxBody _ body _ _ _ _ -> body

-- | The DRep whose key hash repeats one byte
dRep :: Word8 -> L.Voter
dRep byte = L.DRepVoter $ L.KeyHashObj $ L.KeyHash $ fromJust $ L.hashFromBytes $ BS.replicate 28 byte

-- | The governance action of a transaction whose id repeats one byte
proposal :: Word8 -> Word -> L.GovActionId
proposal byte index = L.GovActionId (toShelleyTxId $ repeatedTxId byte) (L.GovActionIx $ fromIntegral index)

repeatedTxId :: Word8 -> TxId
repeatedTxId = either (error . show) id . deserialiseFromRawBytes AsTxId . BS.replicate 32
