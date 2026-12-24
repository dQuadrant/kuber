-- | The chain that a transaction in the head sees.
module Websocket.HeadChain (HeadChain (..)) where

import Cardano.Api
import Cardano.Kuber.Api
import Cardano.Kuber.Util (addressInEraToAddressAny)
import qualified Data.Map as Map
import qualified Data.Set as Set

-- | The UTxOs are those of the head. Everything else comes from layer 1.
data HeadChain = HeadChain
  { headUtxos :: UTxO ConwayEra,
    layer1 :: ChainConnectInfo
  }

instance HasChainQueryAPI HeadChain where
  kQueryProtocolParams = onLayer1 kQueryProtocolParams
  kQueryUtxoByAddress addresses = headUtxosWhere $ \_ (TxOut address _ _ _) -> addressInEraToAddressAny address `Set.member` addresses
  kQueryUtxoByTxin txins = headUtxosWhere $ \txin _ -> txin `Set.member` txins
  kQueryChainPoint = onLayer1 kQueryChainPoint

instance HasCardanoQueryApi HeadChain where
  kQuerySystemStart = onLayer1 kQuerySystemStart
  kGetNetworkId = onLayer1 kGetNetworkId
  kQueryGenesisParams = onLayer1 kQueryGenesisParams
  kQueryCurrentEra = onLayer1 kQueryCurrentEra
  kQueryEraHistory = onLayer1 kQueryEraHistory
  kQueryStakeDeposit = onLayer1 . kQueryStakeDeposit
  kQueryDrepState = onLayer1 . kQueryDrepState
  kQueryGovState = onLayer1 kQueryGovState
  kQueryDRepDistribution = onLayer1 . kQueryDRepDistribution

onLayer1 :: Kontract ChainConnectInfo w FrameworkError a -> Kontract HeadChain w FrameworkError a
onLayer1 query = KLift $ \chain -> evaluateKontract (layer1 chain) query

headUtxosWhere :: (IsTxBuilderEra era) => (TxIn -> TxOut CtxUTxO ConwayEra -> Bool) -> Kontract HeadChain w FrameworkError (UTxO era)
headUtxosWhere condition = do
  UTxO utxos <- headUtxos <$> kGetBackend
  pure $ updateUtxoEra $ UTxO $ Map.filterWithKey condition utxos
