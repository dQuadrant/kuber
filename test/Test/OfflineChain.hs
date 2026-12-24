{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Builds transactions without a node. The chain is a set of UTxOs in the Conway era.
module Test.OfflineChain where

import Cardano.Api
import Cardano.Api.Ledger (GovState)
import Cardano.Kuber.Api
import Cardano.Kuber.Data.Models (UtxoModal (UtxoModal))
import Cardano.Kuber.Util (addressInEraToAddressAny)
import qualified Cardano.Ledger.Api as Ledger
import Cardano.Slotting.Time (slotLengthFromSec)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map (Map)
import qualified Data.Map as Map
import Data.SOP.NonEmpty (NonEmpty (NonEmptyOne))
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Ouroboros.Consensus.Block (GenesisWindow (GenesisWindow))
import qualified Ouroboros.Consensus.HardFork.History as History

newtype OfflineChain = OfflineChain (UTxO ConwayEra)

instance HasChainQueryAPI OfflineChain where
  kQueryProtocolParams = notAvailable "protocol parameters"
  kQueryUtxoByAddress addresses = utxosWhere $ \_ (TxOut address _ _ _) -> addressInEraToAddressAny address `Set.member` addresses
  kQueryUtxoByTxin txins = utxosWhere $ \txin _ -> txin `Set.member` txins
  kQueryChainPoint = pure ChainPointAtGenesis

instance HasCardanoQueryApi OfflineChain where
  kQuerySystemStart = pure systemStart
  kGetNetworkId = pure $ Testnet $ NetworkMagic 42
  kQueryGenesisParams = notAvailable "genesis parameters"
  kQueryCurrentEra = pure $ AnyCardanoEra ConwayEra
  kQueryEraHistory = pure eraHistory
  kQueryStakeDeposit credentials = pure $ Map.restrictKeys stakeDeposits credentials
  kQueryDrepState _ = notAvailable "DRep state"
  kQueryGovState :: forall era w. (IsTxBuilderEra era) => Kontract OfflineChain w FrameworkError (GovState (ShelleyLedgerEra era))
  kQueryGovState = case bCardanoEra @era of
    ConwayEra -> pure Ledger.emptyGovState
    _ -> notAvailable "governance state"
  kQueryDRepDistribution _ = notAvailable "DRep distribution"

notAvailable :: String -> Kontract OfflineChain w FrameworkError a
notAvailable what = kError FeatureNotSupported $ "The offline chain has no " ++ what

utxosWhere :: (IsTxBuilderEra era) => (TxIn -> TxOut CtxUTxO ConwayEra -> Bool) -> Kontract OfflineChain w FrameworkError (UTxO era)
utxosWhere condition = do
  OfflineChain (UTxO utxos) <- kGetBackend
  pure $ updateUtxoEra $ UTxO $ Map.filterWithKey condition utxos

-- | The registered stake keys. The wallet in utxos.json has only one.
stakeDeposits :: Map StakeCredential Coin
stakeDeposits = Map.singleton (StakeCredentialByKey key) (Coin 2000000)
  where
    key = either (error . show) id $ deserialiseFromRawBytesHex "dd8f5d45a1954e0aecf1dbcab8a2f723652f67ed5fb06c8ec27e42cc"

-- | 2026-01-01 00:00 UTC
systemStart :: SystemStart
systemStart = SystemStart $ posixSecondsToUTCTime 1767225600

-- | One era with slots of one second and no end.
eraHistory :: EraHistory
eraHistory =
  EraHistory $
    History.mkInterpreter $
      History.Summary $
        NonEmptyOne $
          History.EraSummary
            { History.eraStart = History.initBound,
              History.eraEnd = History.EraUnbounded,
              History.eraParams =
                History.EraParams
                  { History.eraEpochSize = EpochSize 86400,
                    History.eraSlotLength = slotLengthFromSec 1,
                    History.eraSafeZone = History.UnsafeIndefiniteSafeZone,
                    History.eraGenesisWin = GenesisWindow 86400,
                    History.eraPerasRoundLength = History.NoPerasEnabled
                  }
            }

-- | The mainnet values, with the cost model of the Hydra devnet.
protocolParameters :: IO (LedgerProtocolParameters ConwayEra)
protocolParameters = do
  parameters <- readJson "test/Test/protocolParameters.json"
  models <- costModels
  case A.fromJSON $ A.Object $ KeyMap.insert "CostModels" models parameters of
    A.Success result -> pure result
    A.Error message -> fail message

costModels :: IO A.Value
costModels = do
  genesis <- readJson "kuber-hydra/devnet/cardano-node/genesis-conway.json"
  pure $ A.object ["PlutusV3" A..= KeyMap.lookup "plutusV3CostModel" (genesis :: A.Object)]

readJson :: (A.FromJSON a) => FilePath -> IO a
readJson path = A.eitherDecodeFileStrict path >>= either fail pure

-- | The UTxOs in utxos.json
offlineUtxos :: IO (UTxO ConwayEra)
offlineUtxos = do
  UtxoModal utxos <- readTransactionJson "utxos"
  pure utxos

readTransactionJson :: (A.FromJSON a) => FilePath -> IO a
readTransactionJson name = readJson $ "test/Test/TransactionJSON/" ++ name ++ ".json"
