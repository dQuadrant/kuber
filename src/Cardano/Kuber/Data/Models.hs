{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# HLINT ignore "Use newtype instead of data" #-}
{-# HLINT ignore "Use ++" #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Wno-orphans #-}


module Cardano.Kuber.Data.Models where

import Cardano.Api
import Data.Aeson (KeyValue ((.=)), object, (.!=))
import Data.Aeson.Types (Parser, Value (Object, String), (.:), (.:?))
import Data.Functor ( ($>), (<&>) )
import qualified Data.Text as T
import Data.Text.Conversions (Base16 (Base16), convertText)
import GHC.Generics (Generic)
import Cardano.Kuber.Utility.Text (toHexString)
import Cardano.Kuber.Data.Parsers (txinOrUtxoParser, parseHexString, parseRawBytes', parseRawBytes, parseRawBech32, parseBech32Type, parseHexString', parseRawBech32', txInParser, parseRawBech32_, parseRawTxInAnyEra)
import Cardano.Slotting.Time (fromRelativeTime)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds, POSIXTime)
import Cardano.Kuber.Error (FrameworkError)
import qualified Data.Aeson.Key as A
import qualified Data.Aeson as A
import Data.Word (Word64, Word8)
import qualified Data.Map as Map
import qualified Data.Vector as Vector
import Cardano.Api.Ledger (ConwayTxCert(..), ConwayGovCert (..), StrictMaybe (SNothing, SJust), Credential (KeyHashObj, ScriptHashObj), StandardCrypto, ConwayDelegCert (..), Delegatee (..), hashFromBytes, DRep (..), GovActionId (GovActionId), boundRational, unboundRational, PoolCert (..), AccountAddress)
import Cardano.Ledger.Hashes as Hashes
import Cardano.Ledger.Api (Constitution (Constitution), Anchor (Anchor), GovAction (..), ProposalProcedure (ProposalProcedure), PParamsUpdate, emptyPParamsUpdate, ppuMaxBBSizeL, GovPurposeId (GovPurposeId), GovActionIx (GovActionIx), PParams)
import qualified Cardano.Ledger.Api as Ledger
import qualified Cardano.Api.Shelley as CAPI
import qualified Cardano.Api.Experimental.Certificate as Exp
import qualified Data.ByteString as BS
import Data.Typeable (Typeable)
import qualified Data.Set as Set
import qualified Data.HashMap.Internal as HM
import qualified Data.ByteString.Char8 as BS8
import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Foldable (asum)
import Data.Map (Map)
import Data.Bits ((.&.))
import qualified Cardano.Crypto.Hash as Crypto
import Control.Lens ((&), (.~), Lens', (^.), Getting)
import qualified Data.Aeson.Types as A
import qualified Data.Aeson.KeyMap as A
import qualified Cardano.Ledger.Conway.PParams as Ledger
import Data.List (intercalate)
import qualified Cardano.Ledger.TxIn as Ledger
import qualified Cardano.Ledger.BaseTypes as Ledger
import qualified Cardano.Ledger.Credential as Ledger
import Cardano.Ledger.Binary.Plain (serializeAsHexText)
import Cardano.Ledger.Credential (parseCredential)
import Cardano.Kuber.Core.TxBuilder (TxVote (..), TxVoteL (..), IsTxBuilderEra (bAsEra), ProposalProcedureModal (..))
import qualified Cardano.Ledger.Conway.Governance as L
import Data.Maybe (fromMaybe)
import qualified Ouroboros.Consensus.HardFork.History.Qry as Qry
import Ouroboros.Consensus.HardFork.History.Summary (Bound (..), EraEnd (..), EraSummary (..))

class Wrapper  m a  where
  unWrap :: m  ->  a

newtype AssetModal = AssetModal AssetId deriving (Show)

newtype AddressModal  = AddressModal (AddressInEra ConwayEra) deriving (Show)
newtype RewardAcntModal crypto = RewardAcntModal AccountAddress deriving (Show,Eq)


newtype SignKeyModal = SignKeyModal (SigningKey PaymentKey) deriving (Show)

newtype UtxoModal  era = UtxoModal (UTxO era) deriving (Show)

newtype UtxoIdModal = UtxoIdModal (TxId, TxIx) deriving (Show)

newtype WitnessModal era = WitnessModal (KeyWitness era) deriving (Show)

newtype TxModal  = TxModal (InAnyCardanoEra Tx) deriving (Show)

newtype CertificateModal era = CertificateModal (Exp.Certificate (ShelleyLedgerEra era))

newtype ProposalModal  era = ProposalModal (Proposal era)

newtype GovActionModal era = GovActionModal (GovAction era)

-- newtype GovPurposeIdModal era = GovPurposeIdModal (GovPurposeId GovActionPurpose era) 

newtype ConstitutionModal era  = ConstitutionModal (Constitution era)

-- ConwaEra~ (ShelleyLedgerEra (Ledger.ConwayEra StandardCrypto))

newtype AnchorModal era = AnchorModal Anchor
-- newtype LProposalProcedureModal era  = LProposalProcedureModal (ProposalProcedure era)

-- ProposalProcedureModal (CAPI.ConwayEra) => ProposalProcedudure (ShelleyLedgerEra ( ShelleyLedgerEra (L.ConwayEra StandardCrypto) ))

newtype SystemStartModal = SystemStartModal SystemStart
data EraHistoryModal = EraHistoryModal (Maybe SystemStart) EraHistory
newtype GenesisParamModal era = GenesisParamModal (GenesisParameters era)

data EraHistoryBoundModal = EraHistoryBoundModal
  { ehbmSlot :: SlotNo
  , ehbmEpoch :: EpochNo
  , ehbmTimestamp :: POSIXTime
  , ehbmTime :: UTCTime
  }

data EraHistoryEntryModal = EraHistoryEntryModal
  { ehemEra :: Text
  , ehemStart :: EraHistoryBoundModal
  , ehemEnd :: Maybe EraHistoryBoundModal
  }

newtype VotingProcedureModal era = VotingProcedureModal (Ledger.VotingProcedure era)

instance Wrapper (VotingProcedureModal era) (Ledger.VotingProcedure era) where
  unWrap :: VotingProcedureModal era -> L.VotingProcedure era
  unWrap(VotingProcedureModal vp)=vp

newtype VoteModal = VoteModal Ledger.Vote

instance Wrapper VoteModal Ledger.Vote where
  unWrap (VoteModal vote) = vote


instance ToJSON (LedgerProtocolParameters BabbageEra)where
  toJSON (LedgerProtocolParameters param)=toJSON param

instance ToJSON (LedgerProtocolParameters ConwayEra)where
  toJSON (LedgerProtocolParameters param)=toJSON param

instance Ledger.ConwayEraPParams (ShelleyLedgerEra era) => FromJSON (LedgerProtocolParameters era)where
  -- The server writes the names of the ledger.
  parseJSON v@(A.Object obj) | A.member "txFeePerByte" obj = LedgerProtocolParameters <$> A.parseJSON v
  parseJSON (A.Object obj)=
    let paramParser :: FromJSON a => T.Text
            -> Lens' (PParams ledgerera) b
            -> (a -> b)
            -> (A.Object, PParams ledgerera)
            -> Parser (A.Object, PParams ledgerera)
        paramParser k f f2 (unread, pUpdate)   = do
          minSize <- unread .:? A.fromText (T.toLower k)
          pure (A.delete (A.fromText $ T.toLower k) unread, case minSize of
            Nothing ->  pUpdate
            Just val ->   pUpdate  & f .~  f2 val)
    in  (   lowerCaseKeys obj <&> (, Ledger.emptyPParams)
        >>= paramParser  "maxblocksize" Ledger.ppMaxBBSizeL id
        >>= paramParser  "minFeeA"   Ledger.ppMinFeeAL id
        >>= paramParser  "minFeeB"   Ledger.ppMinFeeBL id
        >>= paramParser "MinFeeRefScriptCostPerByte" Ledger.ppMinFeeRefScriptCostPerByteL id
        >>= paramParser "MaxBBSize" Ledger.ppMaxBBSizeL id
        >>= paramParser "MaxTxSize" Ledger.ppMaxTxSizeL id
        >>= paramParser "MaxBHSize" Ledger.ppMaxBHSizeL id
        >>= paramParser "KeyDeposit" Ledger.ppKeyDepositL id
        >>= paramParser "PoolDeposit" Ledger.ppPoolDepositL id
        >>= paramParser "EMax" Ledger.ppEMaxL id
        >>= paramParser "NOpt" Ledger.ppNOptL id
        >>= paramParser "A0" Ledger.ppA0L id
        >>= paramParser "Rho" Ledger.ppRhoL id
        >>= paramParser "Tau" Ledger.ppTauL id
        >>= paramParser "ProtocolVersion" Ledger.ppProtocolVersionL id
        >>= paramParser "MinPoolCost" Ledger.ppMinPoolCostL id
        >>= paramParser "CoinsPerUTxOByte" Ledger.ppCoinsPerUTxOByteL id
        >>= paramParser "CostModels" Ledger.ppCostModelsL id
        >>= paramParser "Prices" Ledger.ppPricesL id
        >>= paramParser "MaxTxExUnits" Ledger.ppMaxTxExUnitsL id
        >>= paramParser "MaxBlockExUnits" Ledger.ppMaxBlockExUnitsL id
        >>= paramParser "MaxValSize" Ledger.ppMaxValSizeL id
        >>= paramParser "CollateralPercentage" Ledger.ppCollateralPercentageL id
        >>= paramParser "MaxCollateralInputs" Ledger.ppMaxCollateralInputsL id
        >>= paramParser "PoolVotingThresholds" Ledger.ppPoolVotingThresholdsL id
        >>= paramParser "DRepVotingThresholds" Ledger.ppDRepVotingThresholdsL id
        >>= paramParser "CommitteeMinSize" Ledger.ppCommitteeMinSizeL id
        >>= paramParser "CommitteeMaxTermLength" Ledger.ppCommitteeMaxTermLengthL id
        >>= paramParser "GovActionLifetime" Ledger.ppGovActionLifetimeL id
        >>= paramParser "GovActionDeposit" Ledger.ppGovActionDepositL id
        >>= paramParser "DRepDeposit" Ledger.ppDRepDepositL id
        >>= paramParser "DRepActivity" Ledger.ppDRepActivityL id
      ) >>= \(unread, pparams) -> refuseKeys (`A.member` unread) obj $> LedgerProtocolParameters pparams
  parseJSON _= fail "Expected pParams object"

newtype DrepModal era = DrepModal DRep

instance Wrapper (DrepModal era) DRep where
  unWrap(DrepModal drep) = drep

data CredentialModal (r::KeyRole)  era = CredentialModal (Credential r) deriving (Show, Eq)


instance Wrapper (UtxoModal era) (UTxO era) where
  unWrap (UtxoModal utxos) = utxos

instance Wrapper  (UTxO era) (Map.Map TxIn (TxOut CtxUTxO era)) where
  unWrap (UTxO utxos) = utxos

instance Wrapper SystemStartModal SystemStart where
  unWrap  (SystemStartModal ss )= ss

instance Wrapper  EraHistoryModal EraHistory  where
  unWrap (EraHistoryModal _ eh) = eh

instance Wrapper  (GenesisParamModal era) (GenesisParameters era) where
  unWrap (GenesisParamModal gp) = gp

instance Wrapper (TxModal ) (InAnyCardanoEra Tx) where
    unWrap (TxModal tx) = tx

instance (ledgerera ~ ShelleyLedgerEra era) => Wrapper (CertificateModal era) (Exp.Certificate ledgerera) where
    unWrap (CertificateModal v) = v

instance Wrapper (ConstitutionModal era) (Constitution era) where
  unWrap (ConstitutionModal v) = v


instance Wrapper (ProposalModal era) (Proposal era) where
  unWrap (ProposalModal v) = v

instance Wrapper (AnchorModal era) Anchor where
  unWrap (AnchorModal a) = a

instance Wrapper (GovActionModal era) (GovAction era) where
  unWrap (GovActionModal a) = a

-- instance Wrapper (ProposalProcedureModal era) (ProposalProcedure (ShelleyLedgerEra era)) where
--   unWrap (ProposalProcedureModal p) =p

instance Wrapper (RewardAcntModal era) AccountAddress where
  unWrap (RewardAcntModal ra) =ra

unAssetModal (AssetModal a) = a

unAddressModal (AddressModal a) = a

unSignKeyModal (SignKeyModal s) = s


unWitnessModal (WitnessModal w) = w

unUtxoIdModal (UtxoIdModal x) = x

data BalanceResponse = BalanceResponse
  { utxos :: UTxO ConwayEra
  }
  deriving (Generic, Show, ToJSON)

data KeyHashResponse = KeyHashResponse
  { keyHash :: String
  }
  deriving (Generic, Show, ToJSON)


data SubmitTxModal = SubmitTxModal
  { rawTx :: InAnyCardanoEra Tx,
    witness :: Maybe (KeyWitness ConwayEra)
  }

instance FromJSON SubmitTxModal where
  parseJSON v@(Object o) =
    parseWrapped o
      <|> parseLegacyEnvelope v (o .:? "witness" <&> fmap unWitnessModal)
      <|> parseLegacyTxModal v
    where
      parseWrapped obj =
        SubmitTxModal
          <$> (obj .: "tx" >>= parseInAnyTxEnvelope)
          <*> (obj .:? "witness" <&> fmap unWitnessModal)
      parseLegacyEnvelope val witnessParser =
        SubmitTxModal
          <$> (parseJSON val >>= parseInAnyTxEnvelope)
          <*> witnessParser
      parseLegacyTxModal val = do
        TxModal tx <- parseJSON val
        pure $ SubmitTxModal tx Nothing
  parseJSON v =
    parseLegacyEnvelope v <|> parseLegacyTxModal v
    where
      parseLegacyEnvelope val = SubmitTxModal <$> (parseJSON val >>= parseInAnyTxEnvelope) <*> pure Nothing
      parseLegacyTxModal val = do
        TxModal tx <- parseJSON val
        pure $ SubmitTxModal tx Nothing

instance ToJSON SubmitTxModal where
  toJSON (SubmitTxModal tx witness) =
    submitTxModalValue
      (serialiseInAnyTxEnvelope tx)
      (fmap (\w -> toJSON (WitnessModal w)) witness)

submitTxModalValue :: TextEnvelope -> Maybe A.Value -> A.Value
submitTxModalValue txEnvelope witnessValue =
  object $
    [ "tx" .= txEnvelope
    ]
    ++ txEnvelopePairs txEnvelope
    ++ maybe [] (\w -> ["witness" .= w]) witnessValue

instance IsTxBuilderEra era => ToJSON (WitnessModal era) where
  toJSON (WitnessModal witness) = toJSON (toHexString (serialiseToCBOR witness) :: Text)

instance IsTxBuilderEra era => FromJSON (WitnessModal era) where
  parseJSON (String str) = do
    let cborHexText = case T.stripPrefix "a10081" str of
          Nothing -> str
          Just txt -> T.concat ["8200", txt]
    case convertText cborHexText of
      Nothing -> fail "Witness string is not hex encoded"
      Just (Base16 bs) -> case deserialiseFromCBOR (AsKeyWitness bAsEra) bs of
        Left e -> fail $ "Witness string: Invalid CBOR format : " ++ show e
        Right witness -> pure $ WitnessModal witness
  parseJSON _ = fail "Expecte Witness Modal cbor hex string"

instance  FromJSON TxModal  where
  parseJSON (String txStr) = do
    case convertText txStr of
      Nothing -> fail "Tx string is not hex encoded"
      Just (Base16 bs) -> do
        tx <- parseRawTxInAnyEra bs
        pure $ TxModal tx
  parseJSON (Object o) = o .: "cborHex"  >>= parseJSON
  parseJSON _ = fail "Expected Tx cbor hex string"

instance ToJSON TxModal where
  toJSON (TxModal tx@(InAnyCardanoEra _ body)) = case toJSON $ serialiseInAnyTxEnvelope tx of
    Object km -> let hsmapTxt = A.toHashMapText km
      in A.toJSON $  HM.insert "hash" ( toJSON $ serialiseToRawBytesHexText $  getTxId $  getTxBody body) hsmapTxt
    val -> val

serialiseInAnyTxEnvelope :: InAnyCardanoEra Tx -> TextEnvelope
serialiseInAnyTxEnvelope (InAnyCardanoEra era tx) = case era of
  ByronEra -> error "Byron Era Unsupported"
  ShelleyEra -> serialiseToTextEnvelope Nothing tx
  AllegraEra -> serialiseToTextEnvelope Nothing tx
  MaryEra -> serialiseToTextEnvelope Nothing tx
  AlonzoEra -> serialiseToTextEnvelope Nothing tx
  BabbageEra -> serialiseToTextEnvelope Nothing tx
  ConwayEra -> serialiseToTextEnvelope Nothing tx

parseInAnyTxEnvelope :: MonadFail m => TextEnvelope -> m (InAnyCardanoEra Tx)
parseInAnyTxEnvelope te = case deserialiseFromTextEnvelopeAnyOf
    [ --FromSomeType (AsTx AsByronEra)   (InAnyCardanoEra ByronEra),
      FromSomeType (AsTx AsShelleyEra) (InAnyCardanoEra ShelleyEra)
    , FromSomeType (AsTx AsAllegraEra) (InAnyCardanoEra AllegraEra)
    , FromSomeType (AsTx AsMaryEra)    (InAnyCardanoEra MaryEra)
    , FromSomeType (AsTx AsAlonzoEra)  (InAnyCardanoEra AlonzoEra)
    , FromSomeType (AsTx AsBabbageEra) (InAnyCardanoEra BabbageEra)
    , FromSomeType (AsTx AsConwayEra)  (InAnyCardanoEra ConwayEra)
    ] te of
      Left _ -> fail "Couldn't deserialise transaction"
      Right val -> pure val

txEnvelopePairs :: TextEnvelope -> [A.Pair]
txEnvelopePairs txEnvelope = case A.toJSON txEnvelope of
  Object obj -> A.toList obj
  _ -> []

instance  FromJSON AddressModal  where
  parseJSON (String s)=  case deserialiseAddress (AsAddressInEra AsConwayEra) s of
      Nothing -> fail "Invalid address string. Couldn't be parsed as valid address for babbage era"
      Just aie -> pure $ AddressModal aie
  parseJSON _ = fail "Expected Address to be String"


instance ToJSON AddressModal where
  toJSON (AddressModal addr)= String $ serialiseAddress  addr

instance ToJSON SystemStartModal where
  toJSON (SystemStartModal ss)= case ss of { SystemStart ut -> A.object [
    "systemStart" .= ut
  ] }

instance FromJSON SystemStartModal where
  parseJSON (A.Object o) =  do
    ss <- o A..: "systemStart"
    pure (SystemStartModal $ SystemStart ss)
  parseJSON _ = fail "expected SystemStart Object"

instance ToJSON EraHistoryBoundModal where
  toJSON (EraHistoryBoundModal slot epoch timestamp time) =
    A.object
      [ "slot" .= slot
      , "epoch" .= epoch
      , "timestamp" .= timestamp
      , "time" .= time
      ]

instance ToJSON EraHistoryEntryModal where
  toJSON (EraHistoryEntryModal era start end) =
    A.object
      [ "era" .= era
      , "start" .= start
      , "end" .= end
      ]

instance ToJSON EraHistoryModal where
  toJSON (EraHistoryModal mSystemStart eraHistory) =
    A.object $
      [ "query" .= ("eraHistory" :: Text)
      , "format" .= ("kuber-era-history/v1" :: Text)
      , "rawCborHex" .= (toHexString (serialiseToCBOR eraHistory) :: Text)
      , "eras" .= maybe [] (`eraHistoryEntries` eraHistory) mSystemStart
      ]
      <> maybe [] (\systemStart -> ["systemStart" .= SystemStartModal systemStart]) mSystemStart

instance FromJSON EraHistoryModal where
  parseJSON (A.Object o) = do
    rawCborHex :: Text <- o A..: "rawCborHex"
    systemStart <- (o A..:? "systemStart" :: Parser (Maybe SystemStartModal)) <&> fmap unWrap
    rawCbor <- parseHexString' rawCborHex "Invalid era history CBOR hex"
    eraHistory <- case deserialiseFromCBOR (proxyToAsType (Proxy :: Proxy EraHistory)) rawCbor of
      Left decoderError -> fail $ "Failed to decode EraHistory CBOR: " ++ show decoderError
      Right decoded -> pure decoded
    pure $ EraHistoryModal systemStart eraHistory
  parseJSON _ = fail "Expected EraHistory object"

instance ToJSON (GenesisParamModal ShelleyEra) where
  toJSON (GenesisParamModal ss)= case ss of { GenesisParameters ut ni ra n es sl i j x lo pp -> A.object[
        "systemStartTime" .= ut
      , "networkId" .= (case ni of
          Mainnet -> A.String "mainnet"
          Testnet (NetworkMagic nm) -> A.Number (fromInteger$ toInteger nm))
      , "activeSlotsCoefficient" .= ra
      , "security" .= n
      , "epochLength" .=  es
      , "slotLength" .= sl
      , "slotsPerKesPeroid" .= i
      , "maxKesEvolution" .= j
      , "updateQuorum" .= x
      , "maxLovelaceSupply" .= lo
      , "initialUpdateableProtocolParameters" .= pp
  ] }

instance FromJSON (GenesisParamModal ShelleyEra) where
  parseJSON (A.Object o) = GenesisParameters
                <$> o .:  "systemStartTime"
                <*> (o .: "networkId" >>= parseNetwork )
                <*> (o.: "activeSlotsCoefficient")
                <*> (o.: "security")
                <*> (o.: "epochLength")
                <*> (o.: "slotLength")
                <*> (o.: "slotsPerKesPeroid")
                <*> (o.: "maxKesEvolution")
                <*> (o.: "updateQuorum")
                <*> (o.: "maxLovelaceSupply")
                <*> (o.: "initialUpdateableProtocolParameters") <&> GenesisParamModal
    where
      parseNetwork  (A.String str) = case str of
          "mainnet" -> pure Mainnet
          "preview" -> pure (Testnet $ NetworkMagic 1)
          "preprod" -> pure (Testnet $ NetworkMagic 2)
          "sancho" -> pure (Testnet $ NetworkMagic 4)
          "sanchonet" -> pure (Testnet $ NetworkMagic 4)
          _         -> fail $ "Unknown network name: " ++ T.unpack str
      parseNetwork (A.Number n) = pure $ Testnet (NetworkMagic $ fromInteger $ round n)
      parseNetwork _ = fail "Expected NetworkId"

  parseJSON _ = fail "Expected GenesisParameters Object"


data QueryTipResponse  = QueryTipResponse{
    blk:: String
  , qtrSlotNo ::  Word64
}

newtype TimeTranslationReq  = TimeTranslationReq POSIXTime
newtype SlotTranslationReq  = SlotTranslationReq SlotNo

data TranslationResponse = TranslationResponse {
    tResSlotNo:: SlotNo,
    tResTimestamp:: POSIXTime
}

instance ToJSON TranslationResponse  where
    toJSON (TranslationResponse slot time)= A.object [
          A.fromString "slot" A..= slot
        , A.fromString "time" A..= time
      ]
instance FromJSON TranslationResponse  where
    parseJSON (A.Object o )  = TranslationResponse
                        <$> (o A..: "slot" <&> SlotNo)
                        <*> (o A..: "time"<&> fromInteger )
    parseJSON _ = fail "Expected Translation Response object"


instance FromJSON  TimeTranslationReq where
  parseJSON (A.Object v) =do
    dateInt <- v A..:  A.fromString "time"
    pure $ TimeTranslationReq  (fromInteger dateInt)
  parseJSON (A.Number n) = pure $ TimeTranslationReq ( fromInteger (round n))
  parseJSON _ = fail "Expected TimeTranslationReq object or number"


instance  (StandardCrypto ~ crypto) => FromJSON (RewardAcntModal crypto) where
  parseJSON val@(A.Object o) = parseJSON  val <&> RewardAcntModal

  parseJSON (A.String txt) = parseRewardAcntTxt txt

    where errorMsg = "Neither encoded bech32 or hex"

  parseJSON _ = fail "Expected stake address  bech32 or cbor or keyhash hex "

instance (StandardCrypto ~ crypto) => ToJSON (RewardAcntModal crypto) where
    toJSON (RewardAcntModal ra) = A.String $ serialiseAddress $ fromShelleyStakeAddr ra

parseRewardAcntTxt txt =do
  stakeAddr <-  case parseHexString txt  of
          Just p -> parseRawBytes'  AsStakeAddress p "Hex value is not valid stake address"
          Nothing ->
            case parseBech32Type txt AsStakeAddress of
              Just v -> pure  v
              Nothing -> fail "Expected Hex or bech32 encoding of stake address "
  pure $ RewardAcntModal $ toShelleyStakeAddr stakeAddr

instance ( era ~ StandardCrypto ) => FromJSONKey (RewardAcntModal era) where
  fromJSONKey  = A.FromJSONKeyTextParser  parseRewardAcntTxt


-- instance FromJSONKey LT.Text where
--     fromJSONKey = FromJSONKeyText LT.fromStrict

instance ( era ~ StandardCrypto ) => ToJSONKey (RewardAcntModal era) where
  toJSONKey  =A.toJSONKeyText anctToJsonKey
    where
      anctToJsonKey (RewardAcntModal acnt) =  serialiseAddress $ fromShelleyStakeAddr acnt


instance Ord (RewardAcntModal era) where
  compare (RewardAcntModal c1) (RewardAcntModal c2) = compare c1 c2

instance ToJSON TimeTranslationReq where
  toJSON (TimeTranslationReq time) =  toJSON  time

instance FromJSON SlotTranslationReq where

  parseJSON (A.Object v) =do
    slotNo <- v A..:  A.fromString "slot"
    pure $ SlotTranslationReq  (fromInteger slotNo)
  parseJSON (A.Number n) = pure $ SlotTranslationReq ( fromInteger (round n))

  parseJSON _ = fail "Expected SlotTranslationReq object or number"

instance ToJSON SlotTranslationReq where
  toJSON (SlotTranslationReq (SlotNo slot)) =  toJSON    slot


data HealthStatusModal = HealthStatusModal{
    hsmCurrentChainPoint :: ChainPoint
  , hsmsecsSinceLastBlock :: Integer
} 

instance ToJSON HealthStatusModal where
  toJSON (HealthStatusModal cp secsSinceLastBlock) = A.object [
        A.fromString "nodeTip"  A..= cp
      , A.fromString "secsSinceLastBlock" A..= secsSinceLastBlock
    ]

instance FromJSON HealthStatusModal where
    parseJSON (A.Object o) =do
        ChainPointModal point  <- o  A..: "nodeTip"
        secsSinceLastBlock <- o A..: "secsSinceLastBlock"
        pure $ HealthStatusModal point secsSinceLastBlock

newtype ChainPointModal = ChainPointModal ChainPoint

instance Wrapper ChainPointModal ChainPoint where
  unWrap (ChainPointModal cp ) = cp

instance ToJSON ChainPointModal where
  toJSON (ChainPointModal cp) = case cp of
    ChainPointAtGenesis -> A.object [
      A.fromString "slot"  A..= (0::Integer),
      A.fromString "block" A..= ("genesis"::String )
      ]
    ChainPoint (SlotNo slot) ha -> A.object [
      A.fromString "slot"  A..= slot,
      A.fromString "block" A..= serialiseToRawBytesHexText ha
      ]

instance FromJSON ChainPointModal where
  -- parseJSON (A.Object o) =QueryTipResponse <$> o A..: "slot" <*> o A..: "block"
    parseJSON (A.Object o) =do
        block :: Text <- o  A..: "block"
        case block of
          "genesis" -> pure (ChainPointModal ChainPointAtGenesis)
          _ -> do
            hHash <- o A..: "block"
            slot <- o A..: "slot"
            pure $ ChainPointModal $ ChainPoint  (SlotNo slot) hHash
    parseJSON _ = fail "Expected ChainPoint Modal"

newtype AnyCardanoEraModal = AnyCardanoEraModal AnyCardanoEra
instance Wrapper AnyCardanoEraModal AnyCardanoEra where
  unWrap (AnyCardanoEraModal cEra) = cEra

instance ToJSON AnyCardanoEraModal where
  toJSON (AnyCardanoEraModal cEra) = case cEra of
    AnyCardanoEra ce ->
      A.object [
      A.fromString "currentEra" A..= (show ce::String)
      ]

instance FromJSON AnyCardanoEraModal where
  parseJSON (A.Object o) = do
    currentEra :: Text <- o A..: "currentEra"
    case currentEra of
      "ByronEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra ByronEra)
      "ShelleyEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra ShelleyEra)
      "AllegraEra"-> pure $ AnyCardanoEraModal (AnyCardanoEra AllegraEra)
      "MaryEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra MaryEra)
      "AlonzoEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra AlonzoEra)
      "BabbageEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra BabbageEra)
      "ConwayEra" -> pure $ AnyCardanoEraModal (AnyCardanoEra ConwayEra)
      _ -> fail "Could not deduce Era"
  parseJSON _ = fail "Expected AnyCardanoEra Modal"

eraHistoryEntries :: SystemStart -> EraHistory -> [EraHistoryEntryModal]
eraHistoryEntries systemStart eraHistory =
  zipWith mkEntry eraNames summaries
  where
    summaries = eraHistorySummaries eraHistory
    eraNames = take (length summaries) (knownEraNames <> fallbackNames)
    fallbackNames = [T.pack ("Era" ++ show i) | i <- [(length knownEraNames + 1) ..]]
    mkEntry eraName summary =
      EraHistoryEntryModal
        eraName
        (boundToModal systemStart $ eraStart summary)
        (eraEndToModal systemStart $ eraEnd summary)

eraHistorySummaries :: EraHistory -> [EraSummary]
eraHistorySummaries eraHistory =
  case slotToEpoch (SlotNo maxBound) eraHistory of
    Left pastHorizon -> Qry.pastHorizonSummary pastHorizon
    Right _ -> []

knownEraNames :: [Text]
knownEraNames =
  [ "Byron"
  , "Shelley"
  , "Allegra"
  , "Mary"
  , "Alonzo"
  , "Babbage"
  , "Conway"
  ]

boundToModal :: SystemStart -> Bound -> EraHistoryBoundModal
boundToModal systemStart (Bound relativeTime slotNo epochNo _) =
  let utcTime = fromRelativeTime systemStart relativeTime
   in EraHistoryBoundModal
        slotNo
        epochNo
        (utcTimeToPOSIXSeconds utcTime)
        utcTime

eraEndToModal :: SystemStart -> EraEnd -> Maybe EraHistoryBoundModal
eraEndToModal systemStart = \case
  EraEnd bound -> Just $ boundToModal systemStart bound
  EraUnbounded -> Nothing



instance IsTxBuilderEra era => FromJSON (UtxoModal era) where
  parseJSON v = case v of
    Object km -> doparse v
    String txt -> doparse v
    A.Array vs -> do
      res <- mapM doparse  $ Vector.toList  vs
      let utxo = mconcat $ map(\(UtxoModal (UTxO utxos))-> utxos)res
      pure $ UtxoModal (UTxO utxo)
    _ -> fail "parseError : Expected Utxo Modal Object"
    where
      doparse obj = do
        result <- txinOrUtxoParser obj
        case result of
          Left ti -> fail "Parse Utxo Failed, missing address, value "
          Right uto -> pure $ UtxoModal uto

instance IsTxBuilderEra era =>  ToJSON (UtxoModal era) where
  toJSON (UtxoModal (UTxO utxoMp)) = A.Array $ Vector.fromList  (map (\(tin,TxOut addr val datum sc)->
              let  baseUtxo = [
                      "address" .= addr
                    , "txin" .= tin
                    , "value"   .= val]
              in
                A.object $ (baseUtxo  ++ (case datum of
                 TxOutDatumNone -> []
                 TxOutDatumHash sdsie ha -> [ "datumHash" .= ha]
                 TxOutDatumInline rtisidsie sd -> [ "datum" .= scriptDataToJsonDetailedSchema sd])
                )   ++ (case sc of
                ReferenceScript rtisidsie sial -> ["script" .= sial]
                ReferenceScriptNone -> []
                )

    ) $ Map.toList utxoMp)



newtype ExUnitsResponseModal = ExUnitsResponseModal (Map.Map ScriptWitnessIndex (Either FrameworkError ExecutionUnits))


instance Wrapper ExUnitsResponseModal (Map.Map ScriptWitnessIndex (Either FrameworkError ExecutionUnits)) where
  unWrap (ExUnitsResponseModal m) =m

instance ToJSON ExUnitsResponseModal where
  toJSON (ExUnitsResponseModal mp) = let

          mints = Map.filterWithKey (\ k _ -> case k of
            ScriptWitnessIndexMint _ -> True
            _ -> False ) mp
          inputs = Map.filterWithKey (\ k _ -> case k of
            ScriptWitnessIndexTxIn _ -> True
            _ ->  False ) mp
          withdrawals = Map.filterWithKey (\ k _ -> case k of
            ScriptWitnessIndexWithdrawal _ -> True
            _ -> False ) mp
          certs = Map.filterWithKey (\ k _ -> case k of
            ScriptWitnessIndexCertificate _ -> True
            _ -> False ) mp

          mapInt  = Map.mapKeys (\case
            ScriptWitnessIndexTxIn wo -> wo
            ScriptWitnessIndexMint wo -> wo
            ScriptWitnessIndexCertificate wo -> wo
            ScriptWitnessIndexWithdrawal wo -> wo )

          mapErr = \case
            Left fe -> toJSON fe
            Right v -> toJSON v

          updateMap m =  Map.map mapErr $ mapInt m
      in A.object [
          "mints"       A..= updateMap mints
        , "inputs"      A..= updateMap inputs
        , "withdrawals" A..= updateMap withdrawals
        , "certs"       A..= updateMap certs
      ]

instance FromJSON ExUnitsResponseModal where
    parseJSON (A.Object v ) = do
        mints <-        v .:? "mints"     .!= Map.empty
        inputs <-       v .:? "inputs"    .!= Map.empty
        withdrawals <-  v .:? "withdrawals" .!= Map.empty
        certs <-        v .:? "certs"     .!= Map.empty
        mints' <- mapM parseExunits mints
        inputs' <- mapM parseExunits inputs
        withdrawals' <- mapM parseExunits withdrawals
        certs' <- mapM parseExunits certs


        pure $ ExUnitsResponseModal $
                  Map.mapKeys ScriptWitnessIndexMint  mints'
              <>  Map.mapKeys ScriptWitnessIndexTxIn inputs'
              <> Map.mapKeys ScriptWitnessIndexWithdrawal withdrawals'
              <> Map.mapKeys ScriptWitnessIndexCertificate certs'
        where
          parseExunits val@(A.Object o) = do
            msg  <- o .:? "message"
            case msg :: Maybe String of
              Nothing -> A.parseJSON val <&> Right
              Just any -> A.parseJSON val <&> Left
          parseExunits _ = fail "Expecte ExUnits object "

    parseJSON _ = fail "parseError : Expected Object"

instance FromJSON (AnchorModal era) where
  parseJSON (A.Object o) = do
     url <- o .: "url"
     dataHash <- o .:? "dataHash"
     dataHash' <- o.:? "hash"
     hash<-case (dataHash,dataHash') of
       (Just dh,_) -> pure dh
       (_,Just dh) -> pure dh
       _ -> fail "Expected .dataHash or .hash to be present"
     pure $ AnchorModal $ Anchor  url hash

  parseJSON  _ = fail "Expected Anchor Object"

instance ToJSON (AnchorModal era) where
  toJSON (AnchorModal (Anchor url hash)) = A.object [
        "url" .= url
      , "hash" .= hash
    ]

instance FromJSON  (ConstitutionModal ledgerera) where
  parseJSON (A.Object object) = do
      refuseKeys (`notElem` ["url", "datahash", "scripthash"]) object
      o <- lowerCaseKeys object
      url <- o .: "url"
      dataHash <- o .:? "datahash" >>= maybe (fail "key \"dataHash\" not found") pure
      scriptHash <- o .:? "scripthash"
      case scriptHash of 
        Just sh -> do 
          let scriptHashLedger = SJust $ sh
          pure $ ConstitutionModal $ Constitution (Anchor  url dataHash) scriptHashLedger
        Nothing -> pure $ ConstitutionModal $ Constitution (Anchor  url dataHash) SNothing
  parseJSON  _ = fail "Expected Proposal Object"


instance FromJSON  (GovActionModal ledgerera) where
  parseJSON (A.Object o) = do
    certType <- o .: "type"
    case T.toLower certType of
      "newconstitution" -> do
          (ConstitutionModal constitution) <- o .: "constitution"
          pure $ GovActionModal $ NewConstitution SNothing constitution
      _ -> fail "We only support  \"newconstitution\"|"

  parseJSON  _ = fail "Expected GovActionModal Object"

-- | The object with its keys in lower case, to read them in any spelling
lowerCaseKeys :: A.Object -> Parser A.Object
lowerCaseKeys object = do
  let lowered = A.mapKeyVal lowerCase id object
  when (length lowered < length object) $ fail "A key is given twice, in different spellings"
  pure lowered

lowerCase :: A.Key -> A.Key
lowerCase = A.fromText . T.toLower . A.toText

-- | Refuse keys that would be ignored. The condition gets them in lower case.
refuseKeys :: (A.Key -> Bool) -> A.Object -> Parser ()
refuseKeys isUnknown object = case filter (isUnknown . lowerCase) $ A.keys object of
  [] -> pure ()
  unknown -> fail $ "Invalid key: " ++ intercalate ", " (map A.toString unknown)

instance FromJSON  (ProposalProcedureModal ConwayEra) where
  parseJSON (A.Object object) = do
    o <- lowerCaseKeys object
    deposit :: Integer <- o.:? "deposit" .!= 0
    (RewardAcntModal returnAddress) <- o .:? "refundaccount" >>= maybe (fail "key \"refundAccount\" not found") pure
    (AnchorModal anchor) <- o .: "anchor"
    mUtxoIdModal <- o .:? "prevgovaction"

    let chain :: FromJSON v =>  A.Key ->( v ->  Parser a) -> Parser a -> Parser a
        chain key mapper onMissing =do
          result <- o.:? key
          maybe onMissing mapper  result

        prevGovActionId :: StrictMaybe (GovPurposeId purpose)
        prevGovActionId =case mUtxoIdModal of
            Nothing -> SNothing
            Just (UtxoIdModal ( prevGovTxId, TxIx prevGovTxIx)) -> SJust $ GovPurposeId (GovActionId (toShelleyTxId prevGovTxId) (GovActionIx $ fromIntegral prevGovTxIx))
        actionKeys = ["newconstitution","noconfidence","info","withdraw","hardfork","updatecommittee","parameterupdate"]
        knownKeys = actionKeys ++ ["refundaccount","deposit","anchor","prevgovaction","guardrailscript","script","executionunits"]
        actions = filter (\key -> maybe False (/= A.Null) $ A.lookup key o) actionKeys
    refuseKeys (`notElem` knownKeys) object
    when (length actions > 1) $ fail $ "A proposal can have only one action, but it has: " ++ intercalate ", " (map A.toString actions)
    constitutionHash  <- o .:? "guardrailscript"
    
    let maybeGuardrailScript = toStrictMaybe constitutionHash
    govAction <-
          chain  "newconstitution"  (parseNewConstitution prevGovActionId)
        $ chain "noconfidence" (parseNoConfidence prevGovActionId)
        $ chain "info" parseInfo
        $ chain "withdraw" (parseTreasuryWithdrawal maybeGuardrailScript)
        $ chain "hardfork" (parseHardforkInitiation prevGovActionId)
        $ chain "updatecommittee" (parseUpdateCommittee prevGovActionId)
        $ chain "parameterupdate" (parseParamUpdate prevGovActionId maybeGuardrailScript)
        $ pure InfoAction
    pure $ ProposalProcedureModal $ 
          ProposalProcedure (Coin deposit) returnAddress  govAction  anchor
    
    where
        parseUpdateCommittee prevAction (A.Object  committee)= do
           refuseKeys (`notElem` ["add","remove","quorum","qourum"]) committee
           obj <- lowerCaseKeys committee
           addMap  <- obj .:? "add" .!= mempty
           remove  <- obj .:? "remove" .!= mempty
           quorum <- obj .:? "qourum" >>= maybe (obj .: "quorum") pure
           threshold <- maybe (fail "The quorum must be between 0 and 1") pure $ boundRational quorum
           let toAdd = Map.mapKeys (\(CredentialModal c) -> c) $  Map.map EpochNo addMap
           let toRemove = Set.map (\(CredentialModal c) -> c)  remove
           pure $ UpdateCommittee prevAction  toRemove toAdd threshold
        parseUpdateCommittee _ _ = fail "Expected updateCommittee Object"

        parseNewConstitution prevAction (ConstitutionModal constitution) = pure $ NewConstitution prevAction constitution

        parseNoConfidence _ (A.Bool False) = fail "Expected \"noConfidence\" value to be true"
        parseNoConfidence prevAction _ = pure $ NoConfidence prevAction

        parseHardforkInitiation  prevAction(A.Object protObj) = do
          pVersion <- protObj .: "protocolVersion"
          pure $ HardForkInitiation prevAction pVersion

        parseHardforkInitiation prevAction v = do
          pVersion<-parseJSON v
          pure $ HardForkInitiation prevAction pVersion

        parseNoConfidenceProposasl prevAction _ = pure $ Ledger.NoConfidence prevAction

        parseTreasuryWithdrawal guardrailScript treasury@(A.Object _)  = do
          hmap :: Map (RewardAcntModal ledgerera') Coin <- A.parseJSON treasury
          let
              mapKeysM f hm = mapM (\(k,v)->do
                    k' <- f k
                    pure (k',v)
                ) (Map.toList hm) <&> Map.fromList

          let hmap'' = Map.mapKeys unWrap hmap
          -- TODO: Replace SNOTHING with actual script policy
          pure $ TreasuryWithdrawals hmap'' guardrailScript
        parseTreasuryWithdrawal  _ _ = fail "Expected \"accounts\" to be present for treasuryWithdrawal"

        parseInfo (A.Bool True) = pure InfoAction
        parseInfo _ = fail "Expected \"info\" value to be true"

  parseJSON  _ = fail "Expected GovActionModal Object"


parseParamUpdate prevGovAction maybeGuardrailScript v@(A.Object obj) = do
  let paramParser :: (FromJSON a) => T.Text
          -> Lens' (PParamsUpdate ledgerera) (StrictMaybe b)
          -> (a -> b)
          -> (A.Object, PParamsUpdate ledgerera)
          -> Parser (A.Object, PParamsUpdate ledgerera)
      paramParser k f f2 (unread, pUpdate)   = do
        minSize <- unread .:? A.fromText (T.toLower k)
        pure (A.delete (A.fromText $ T.toLower k) unread, case minSize of
          Nothing ->  pUpdate
          Just val ->   pUpdate  & f .~ SJust  (f2 val))

  (unread, param) <-    lowerCaseKeys obj <&> (, emptyPParamsUpdate)
          >>= paramParser  "maxblocksize" ppuMaxBBSizeL id
          >>= paramParser  "minFeeA"   Ledger.ppuMinFeeAL id
          >>= paramParser  "minFeeB"   Ledger.ppuMinFeeBL id
          >>= paramParser "MinFeeRefScriptCostPerByte" Ledger.ppuMinFeeRefScriptCostPerByteL id
          >>= paramParser "MaxBBSize" Ledger.ppuMaxBBSizeL id
          >>= paramParser "MaxTxSize" Ledger.ppuMaxTxSizeL id
          >>= paramParser "MaxBHSize" Ledger.ppuMaxBHSizeL id
          >>= paramParser "KeyDeposit" Ledger.ppuKeyDepositL id
          >>= paramParser "PoolDeposit" Ledger.ppuPoolDepositL id
          >>= paramParser "EMax" Ledger.ppuEMaxL id
          >>= paramParser "NOpt" Ledger.ppuNOptL id
          >>= paramParser "A0" Ledger.ppuA0L id
          >>= paramParser "Rho" Ledger.ppuRhoL id
          >>= paramParser "Tau" Ledger.ppuTauL id
          -- >>= paramParser "ProtocolVersion" Ledger.ppuProtocolVersionL id
          >>= paramParser "MinPoolCost" Ledger.ppuMinPoolCostL id
          >>= paramParser "CoinsPerUTxOByte" Ledger.ppuCoinsPerUTxOByteL id
          >>= paramParser "CostModels" Ledger.ppuCostModelsL id
          >>= paramParser "Prices" Ledger.ppuPricesL id
          >>= paramParser "MaxTxExUnits" Ledger.ppuMaxTxExUnitsL id
          >>= paramParser "MaxBlockExUnits" Ledger.ppuMaxBlockExUnitsL id
          >>= paramParser "MaxValSize" Ledger.ppuMaxValSizeL id
          >>= paramParser "CollateralPercentage" Ledger.ppuCollateralPercentageL id
          >>= paramParser "MaxCollateralInputs" Ledger.ppuMaxCollateralInputsL id
          >>= paramParser "PoolVotingThresholds" Ledger.ppuPoolVotingThresholdsL id
          >>= paramParser "DRepVotingThresholds" Ledger.ppuDRepVotingThresholdsL id
          >>= paramParser "CommitteeMinSize" Ledger.ppuCommitteeMinSizeL id
          >>= paramParser "CommitteeMaxTermLength" Ledger.ppuCommitteeMaxTermLengthL id
          >>= paramParser "GovActionLifetime" Ledger.ppuGovActionLifetimeL id
          >>= paramParser "GovActionDeposit" Ledger.ppuGovActionDepositL id
          >>= paramParser "DRepDeposit" Ledger.ppuDRepDepositL id
          >>= paramParser "DRepActivity" Ledger.ppuDRepActivityL id
  -- The type of kuber-client has prevGovAction in here. It is still ignored: it belongs next to the action.
  refuseKeys (\key -> key /= "prevgovaction" && key `A.member` unread) obj
  -- TODO: Replace SNothing with actual policy
  pure $ ParameterChange  prevGovAction  param maybeGuardrailScript

parseParamUpdate _  _ _ = fail "Expected Protocol Parameter Update Object"

-- | The keys are in the spelling that every version of the server reads.
instance (era ~  ConwayEra) => ToJSON (ProposalProcedureModal era) where
  toJSON (ProposalProcedureModal (ProposalProcedure (Coin co) refundAccnt ga an))
    = A.object $ ["anchor" .= an, "deposit" .= co , "refundAccount" .= RewardAcntModal refundAccnt ] ++  (case ga of
   ParameterChange sm ppu govPol -> addPrevGovAction sm $ ("parameterupdate" .= parameterUpdateJson ppu) : guardrailScript govPol
   HardForkInitiation sm pv -> addPrevGovAction sm ["hardfork" .= A.object ["protocolVersion" .= pv] ]
   TreasuryWithdrawals map govPol -> ("withdraw" .= Map.mapKeys RewardAcntModal map) : guardrailScript govPol
   NoConfidence sm -> addPrevGovAction sm ["noconfidence" .= True ]
   UpdateCommittee sm toRemove toAdd quorum -> addPrevGovAction sm  ["updatecommittee" .= A.object (
                  [ "qourum" .= unboundRational quorum]
              ++  (["remove" .= Set.map CredentialModal toRemove | not (null toRemove)])
              ++ (["add" .= Map.mapKeys CredentialModal toAdd | not (null toAdd)])
            )]
   NewConstitution sm (Constitution (Anchor url dataHash) scriptHash) -> addPrevGovAction sm
      ["newconstitution" .= A.object (["url" .= url, "dataHash" .= dataHash] ++ ["scriptHash" .= hash | SJust hash <- [scriptHash]]) ]
   InfoAction -> ["info" .= True ])
    where
      addPrevGovAction (SJust (GovPurposeId (GovActionId txid (GovActionIx index)))) v = ("prevGovAction"  .=  renderTxIn ( fromShelleyTxIn  $ Ledger.TxIn txid ( Ledger.TxIx $ fromIntegral index))) : v
      addPrevGovAction SNothing v = v

      guardrailScript govPol = ["guardrailscript" .= hash | SJust hash <- [govPol]]

      parameterUpdateJson ppu = let
                paramUpdateField :: (ToJSON a) => A.Key-> Getting (StrictMaybe v) (PParamsUpdate (ShelleyLedgerEra ConwayEra)) (StrictMaybe v)-> (v -> a)-> [A.Pair]
                paramUpdateField k getter f = case ppu ^. getter  of
                  SJust v -> [ k .= toJSON (f v)]
                  SNothing -> []
            in A.object $
             paramUpdateField "Maxblocksize" Ledger.ppuMaxBBSizeL id
          <> paramUpdateField "MinFeeA" Ledger.ppuMinFeeAL id
          <> paramUpdateField "MinFeeB" Ledger.ppuMinFeeBL id
          <> paramUpdateField "MinFeeRefScriptCostPerByte" Ledger.ppuMinFeeRefScriptCostPerByteL id
          <> paramUpdateField "MaxBBSize" Ledger.ppuMaxBBSizeL id
          <> paramUpdateField "MaxTxSize" Ledger.ppuMaxTxSizeL id
          <> paramUpdateField "MaxBHSize" Ledger.ppuMaxBHSizeL id
          <> paramUpdateField "KeyDeposit" Ledger.ppuKeyDepositL id
          <> paramUpdateField "PoolDeposit" Ledger.ppuPoolDepositL id
          <> paramUpdateField "EMax" Ledger.ppuEMaxL id
          <> paramUpdateField "NOpt" Ledger.ppuNOptL id
          <> paramUpdateField "A0" Ledger.ppuA0L id
          <> paramUpdateField "Rho" Ledger.ppuRhoL id
          <> paramUpdateField "Tau" Ledger.ppuTauL id
          <> paramUpdateField "MinPoolCost" Ledger.ppuMinPoolCostL id
          <> paramUpdateField "CoinsPerUTxOByte" Ledger.ppuCoinsPerUTxOByteL id
          <> paramUpdateField "CostModels" Ledger.ppuCostModelsL id
          <> paramUpdateField "Prices" Ledger.ppuPricesL id
          <> paramUpdateField "MaxTxExUnits" Ledger.ppuMaxTxExUnitsL id
          <> paramUpdateField "MaxBlockExUnits" Ledger.ppuMaxBlockExUnitsL id
          <> paramUpdateField "MaxValSize" Ledger.ppuMaxValSizeL id
          <> paramUpdateField "CollateralPercentage" Ledger.ppuCollateralPercentageL id
          <> paramUpdateField "MaxCollateralInputs" Ledger.ppuMaxCollateralInputsL id
          <> paramUpdateField "PoolVotingThresholds" Ledger.ppuPoolVotingThresholdsL id
          <> paramUpdateField "DRepVotingThresholds" Ledger.ppuDRepVotingThresholdsL id
          <> paramUpdateField "CommitteeMinSize" Ledger.ppuCommitteeMinSizeL id
          <> paramUpdateField "CommitteeMaxTermLength" Ledger.ppuCommitteeMaxTermLengthL id
          <> paramUpdateField "GovActionLifetime" Ledger.ppuGovActionLifetimeL id
          <> paramUpdateField "GovActionDeposit" Ledger.ppuGovActionDepositL id
          <> paramUpdateField "DRepDeposit" Ledger.ppuDRepDepositL id
          <> paramUpdateField "DRepActivity" Ledger.ppuDRepActivityL id

instance (era ~ ConwayEra)  =>  FromJSON (CertificateModal era) where
  parseJSON :: A.Value -> Parser (CertificateModal era)
  parseJSON (A.Object o ) = do
    certType <- o .: "type"
    mDeposit <- o .:? "deposit"
    mAnchor  <- o .:? "anchor"
    let smAnchor =  (case mAnchor of
                              Nothing -> SNothing
                              Just (AnchorModal a) -> SJust a  )

    let depositAmount = case mDeposit of
                                  Nothing -> SNothing
                                  Just lovelace -> SJust (Coin lovelace)
        depositAmount' = Coin $ Data.Maybe.fromMaybe 0 mDeposit

    case T.toLower certType of
      "registerstake" -> do
          (CredentialModal stakeCred) <- o .: "key"
          pure $  CertificateModal $  Exp.Certificate
                                  . ConwayTxCertDeleg
                                  $ ConwayRegCert
                                      stakeCred
                                      depositAmount
      "deregisterstake" -> do
          (CredentialModal stakeCred) <- o .: "key"
          pure $  CertificateModal $  Exp.Certificate
                                  . ConwayTxCertDeleg
                                  $ ConwayUnRegCert
                                      stakeCred
                                      depositAmount
      "delegate" -> do
          let spoParser val= do
                case parseBech32Type val (AsHash AsStakePoolKey) of
                    Just p -> pure p
                    Nothing -> parseHexString val >>= parseRawBytes (AsHash AsStakePoolKey)
          (CredentialModal stakeCred) <- o .: "key"
          mSpo1 <- o .:? "spo" -- TODO support pool bech32 type
          mSpo  <- case mSpo1 of
            Nothing ->  o .:? "pool"
            Just txt -> pure $ pure txt
          mDrep <- o.:? "drep"
          delegatee<-case mSpo of
            Nothing -> maybe (fail "expecting either \"spo\" or \"drep\" or both") (\(DrepModal d) -> pure $ DelegVote d) mDrep
            Just spoCred ->do
                pure $ maybe (DelegStake spoCred) (\(DrepModal d)  ->  DelegStakeVote spoCred d) mDrep
          pure $  CertificateModal $  Exp.Certificate
                                  $ ConwayTxCertDeleg $ ConwayDelegCert
                                      stakeCred
                                      delegatee
      "registerdrep" -> do
          (CredentialModal key) <- o .: "key"
          pure $  CertificateModal $  Exp.Certificate
                        . ConwayTxCertGov
                        $ ConwayRegDRep
                            key
                            depositAmount'
                            smAnchor
      "deregisterdrep" -> do
          (CredentialModal key) <- o .: "key"
          pure $  CertificateModal $  Exp.Certificate
                        . ConwayTxCertGov
                        $ ConwayUnRegDRep
                            key
                            depositAmount'
      "updatedrep" -> do
          (CredentialModal key) <- o .: "key"
          pure $  CertificateModal $  Exp.Certificate
                        . ConwayTxCertGov
                        $ ConwayUpdateDRep
                            key
                            smAnchor
      _ -> fail $ "Unknown cert.type :\""++ T.unpack certType ++"\". Expected one of ['updateDrep', 'deRegisterDrep','registerDrep', 'delegage', 'registerStake', 'deRegisterStake']"

  parseJSON  _ = fail "Expected Certificate Object"


instance (era ~ ConwayEra) => ToJSON (CertificateModal era ) where
  toJSON (CertificateModal (Exp.Certificate txCert)) = A.object  $case txCert of
    ConwayTxCertDeleg cdc -> case cdc of
      ConwayRegCert cre mDeposit -> [ keyJson cre ,"type" .= A.String "registerstake"] ++ withDeposit mDeposit
      ConwayUnRegCert cre mDeposit -> ["type" .= A.String "deregisterstake",keyJson cre] ++ withDeposit mDeposit
      ConwayDelegCert cre del -> ["type" .= A.String "delegate",keyJson cre] ++ delegateeToJson del
      ConwayRegDelegCert cre del co ->    ["type" .= A.String "register+delegate" ,keyJson cre, "deposit" .= co]
                                      ++  delegateeToJson del
    ConwayTxCertPool pc -> case pc of
      RegPool pp -> ["type" .=  A.String "registerpool","params" .= pp]
      RetirePool kh en -> ["type" .=  A.String "retirepool","epoch" .= en]
    ConwayTxCertGov cgc -> case cgc of
      ConwayRegDRep cre co sm -> ["type" .= A.String  "registerdrep",keyJson cre,"deposit" .= co ] ++ anchorToKeyValue sm
      ConwayUnRegDRep cre co -> ["type" .= A.String "deregisterdrep",keyJson cre,"deposit" .= co ]
      ConwayUpdateDRep cre sm -> ["type" .= A.String "updatedrep",keyJson cre] ++ anchorToKeyValue sm
      ConwayAuthCommitteeHotKey cre_cold cre_hot -> ["type" .= A.String "authcommittee", keyJson cre_cold, "hotkey" .= CredentialModal cre_hot]
      ConwayResignCommitteeColdKey cre sm -> ("type" .= A.String"resigncommittee") : anchorToKeyValue sm

    where
      keyJson cre = "key" .= CredentialModal cre
      delegateeToJson del =  case del of
          DelegStake kh -> ["pool" .= kh]
          DelegVote c -> ["drep" .= DrepModal c]
          DelegStakeVote kh dr -> ["pool" .= kh,"drep" .= DrepModal dr ]

      withDeposit md = addKeyIfJust "deposit" md



instance FromJSON (CredentialModal r ledgerera) where
  parseJSON :: A.Value -> Parser (CredentialModal r ledgerera)
  parseJSON (A.Object o) = do
    cred <- asum [parser1 o, parser2 o]
    pure $ CredentialModal cred
      where
        parser1 obj = ScriptHashObj <$> (obj .: "scriptHash" <|> obj .: "scripthash" <|> obj .: "script hash")
        parser2 obj = KeyHashObj <$> (obj .: "keyHash" <|> obj .: "keyhash"  <|> obj .: "key hash")
  parseJSON (A.String txt) = parseCredentialText txt
  parseJSON  _ = fail "Expected  Credential object or string"

parseCredentialText txt = case parseHexString txt of
    Just unHexed -> parseRawBytes unHexed True
    Nothing -> case parseRawBech32'  txt of
      Just parsed ->parseRawBytes parsed True
      Nothing -> (parseCredential txt <&> CredentialModal) <|> fail "Neither bech32 encoded credential nor  hex encoded"
    where
      parseRawBytes bytes stripPrefix=  do
                hash <- rawBytesToCred bytes stripPrefix
                pure $ CredentialModal  hash

instance Ord (CredentialModal r cre) where
  compare (CredentialModal c1) (CredentialModal c2) = compare c1 c2



instance Typeable r => ToJSONKey (CredentialModal r era) where
  toJSONKey  =A.toJSONKeyText anctToJsonKey
    where
      anctToJsonKey (CredentialModal cre) = case cre of
        ScriptHashObj sh -> Ledger.credToText cre
        KeyHashObj kh ->T.drop 4 $ serializeAsHexText kh --TODO do this properly

instance FromJSON VoteModal where
  parseJSON (A.String txt) = case T.toLower txt of
    "abstain" -> pure $ VoteModal Ledger.Abstain
    "yes" -> pure $ VoteModal Ledger.VoteYes
    "no"  -> pure $ VoteModal Ledger.VoteNo
    _ ->  fail  $ "Expected  \"yes\", \"no\" or \"abstain\" " ++"got: \"" ++ T.unpack txt ++ "\""
  parseJSON (A.Bool b) = pure $ VoteModal $ if b then  Ledger.VoteYes else Ledger.VoteNo
  parseJSON (A.Number n) = pure $ VoteModal if round n ==0 then Ledger.VoteNo else Ledger.VoteYes
  parseJSON _ = fail "Expected vote to be boolean or \"yes\", \"no\" or \"abstain\""

instance ToJSON VoteModal where
  toJSON (VoteModal vote) = case vote of
    Ledger.VoteNo -> A.Bool False
    Ledger.VoteYes -> A.Bool True
    Ledger.Abstain -> "abstain"

instance FromJSON (VotingProcedureModal era) where
  parseJSON (A.Object o) = do
     mAnchor <- o .:? "anchor"
     (VoteModal vote) <- o .: "vote"
     pure $ VotingProcedureModal (Ledger.VotingProcedure vote (toStrictMaybe mAnchor))
  parseJSON _ = fail "Expected VotingProcedure Object"

instance IsTxBuilderEra era => FromJSON (TxVote era) where
  parseJSON (A.Object o) = do
      govAction <- o .: "govAction" <|> o .: "proposal"
      mAnchor <- o.:? "anchor"
      (VoteModal vote) <- o .: "vote"
      voter <-  o.: "voter" <|> o .: "key"
      let
          mkTxVote f = do
            pure $ TxVote $ TxVoteL (govActionId govAction) (Ledger.VotingProcedure vote (toStrictMaybe mAnchor)) f
          getCred credBytes= rawBytesToCred credBytes  True <|> fail ".voter bech32 is not valid credential"
      case parseRawBech32_ voter  of
        Just (header,credBytes) -> do
            case header of
              "drep" ->  getCred credBytes >>= (mkTxVote . Ledger.DRepVoter)
              "cc_hot" -> getCred credBytes >>= (mkTxVote . Ledger.CommitteeVoter)
              "pool" -> case hashFromBytes credBytes of
                  Nothing -> fail $  "Invalid key :" ++ T.unpack voter
                  Just ha -> mkTxVote $ Ledger.StakePoolVoter (KeyHash ha)
              _ -> fail $ "Invalid credential type : " ++ T.unpack header

        Nothing  -> do
          role <- o.: "role" <|> fail ".role is required when voter is not bech32 credential"
          credBytes <- parseHexString' voter ".voter cannot parse as bech32 or hex "
          if role == "drep"
            then  getCred credBytes >>= (mkTxVote . Ledger.DRepVoter)
          else if role == "cc" || role == "committee"  || role == "cc_hot"
            then getCred credBytes >>= (mkTxVote . Ledger.CommitteeVoter)
          else if role == "pool" || role =="stakepool" || role=="stakePool"
            then case hashFromBytes credBytes of
                  Nothing -> fail $  "Invalid key :" ++ T.unpack voter
                  Just ha -> mkTxVote $ Ledger.StakePoolVoter (KeyHash ha)
          else fail $ ".role expected: drep, pool or cc but got: " ++ T.unpack role
    where
        govActionId
            (UtxoIdModal ( prevGovTxId, TxIx prevGovTxIx))
                =  GovActionId (toShelleyTxId prevGovTxId) (GovActionIx $ fromIntegral prevGovTxIx)
  parseJSON _ = fail "Expected Vote Object"

instance ToJSON (TxVote era) where
  toJSON (TxVote ( TxVoteL (GovActionId txid (GovActionIx index)) (Ledger.VotingProcedure vote mAnchor) voter) ) = A.object $ [
          "vote" .= VoteModal vote
        , "proposal" .= renderTxIn ( fromShelleyTxIn  $ Ledger.TxIn txid ( Ledger.TxIx $ fromIntegral index))
    ] ++ anchorToKeyValue mAnchor
      ++  (case voter of
          Ledger.CommitteeVoter cre -> ["voter" .=CredentialModal cre, "role" .= A.String "committee"]
          Ledger.DRepVoter cre -> ["voter" .=CredentialModal cre,"role" .= A.String "drep"]
          Ledger.StakePoolVoter kh -> ["voter" .=CredentialModal (KeyHashObj kh) , "role" .= A.String "stakePool"])

instance FromJSONKey (CredentialModal r ledgerera) where
  fromJSONKey  = A.FromJSONKeyTextParser  parseCredentialText

instance Typeable r => ToJSON (CredentialModal r ledgerera) where
  toJSON (CredentialModal cre) = case cre of
    ScriptHashObj sh -> A.object ["scriptHash" .= sh ]
    KeyHashObj kh -> A.String $ T.drop 4 $ serializeAsHexText kh


-- Serialization format  header for stake address
-- -- ┏━━━━━━━━━━━━━━━━┳━┯━┯━┯━┯━┯━┯━┯━┓
-- -- ┃ Reward Account ┃1┊1┊1┊x┊0┊0┊0┊x┃
-- -- ┗━━━━━━━━━━━━━━━━╋━┿━┿━┿━┿━┿━┿━┿━╋━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
-- --                  ┃1┊1┊1┊0┊0┊0┊0┊0┃ Testnet PaymentKey    StakingKey    ┃
-- --                  ┃1┊1┊1┊0┊0┊0┊0┊1┃ Mainnet PaymentKey    StakingKey    ┃
-- --                  ┃1┊1┊1┊1┊0┊0┊0┊0┃ Testnet PaymentScript StakingKey    ┃
-- --                  ┃1┊1┊1┊1┊0┊0┊0┊1┃ Mainnet PaymentScript StakingKey    ┃
-- --                  ┗━┷━┷━┷━┷━┷━┷━┷━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
-- --                          \       \
-- --                           \       `Is Mainnet Address
-- --                            `Account Credential is a Script

rawBytesToCred :: MonadFail f => Crypto.ByteString -> Bool -> f (Credential kr)
rawBytesToCred bytes stripPrefix
  | BS.length bytes == 28 =  doConvert bytes <&> KeyHashObj. KeyHash
  | BS.length bytes ==29 && stripPrefix = let
              headerByte = BS.index bytes 0
              isPublicKeyHash = (headerByte .&. 0x10 ::Word8) ==0
              hash = BS.drop 1 bytes
         in  if isPublicKeyHash
                then doConvert hash <&> KeyHashObj . KeyHash
                else doConvert hash <&> ScriptHashObj . Hashes.ScriptHash
  | otherwise = fail "Credential Hash is not of 28 byte length "
  where
    doConvert :: MonadFail m => BS8.ByteString -> m (Crypto.Hash ADDRHASH a)
    doConvert bytes
      = case hashFromBytes bytes of
              Nothing
                -> fail "Credential Hash .fromBytes, invalid credentialHash"
              Just ha -> pure ha

instance FromJSON (DrepModal era) where

  parseJSON :: A.Value -> Parser (DrepModal era)
  parseJSON (A.Object o ) = do
        cred <- asum [parser1 o, parser2 o]
        pure $ DrepModal . DRepCredential $ cred
          where
            parser1 obj = ScriptHashObj <$> (obj .: "scriptHash" <|> obj .: "scripthash" <|> obj .: "script hash")
            parser2 obj = KeyHashObj <$> (obj .: "keyHash" <|> obj .: "keyhash"  <|> obj .: "key hash")
  parseJSON (A.String s) = case T.toLower s of
    "abstain" -> pure  $ DrepModal DRepAlwaysAbstain
    "noconfidence" -> pure  $ DrepModal DRepAlwaysNoConfidence
    txt -> do
      case parseHexString txt of
        Just (unHexed ::BS.ByteString) -> drepFromBytes unHexed
        Nothing -> do
              rawBytes <- parseRawBech32 (Set.fromList $ map T.pack ["drep", "drep_test", "stake", "stake_test"]) txt
              drepFromBytes rawBytes
    where
      drepFromBytes bytes =  DrepModal . DRepCredential   <$>  rawBytesToCred  bytes True

  parseJSON  _ = fail "Expected Drep Object"

instance ToJSON (DrepModal era) where
  toJSON (DrepModal drep)= case drep of
      DRepCredential cre -> toJSON (CredentialModal cre)
      DRepAlwaysAbstain -> A.String "abstain"
      DRepAlwaysNoConfidence -> A.String "noConfidence"

parseFromDrepKeyBytes unHexed = case parseRawBytes (AsHash AsDRepKey) unHexed   of
    Just ( CAPI.DRepKeyHash drepkey) ->  let
                  keyHashobj = KeyHashObj drepkey
                in pure $ DrepModal $  DRepCredential keyHashobj
    Nothing -> fail "keyHash is not a valid Drep KeyHash"

data AsDrepModal

instance FromJSON UtxoIdModal where
  parseJSON v = txInParser v <&> (\(TxIn txid ix)-> UtxoIdModal (txid,ix))

toStrictMaybe (Just v) = SJust v
toStrictMaybe Nothing =SNothing

fromStrictMaybe :: StrictMaybe a -> Maybe a
fromStrictMaybe (SJust v) = Just v
fromStrictMaybe SNothing = Nothing

mapStrictMaybe :: StrictMaybe a -> (a -> b) -> Maybe b
mapStrictMaybe (SJust v) f = Just (f v)
mapStrictMaybe SNothing _ = Nothing

type PrevGovAction purpose = StrictMaybe (Ledger.GovPurposeId purpose)
type LedgerAnchor = Ledger.Anchor

toGovernanceAction
  :: PrevGovAction purpose -> LedgerAnchor
  -> Ledger.Constitution ledgerera
toGovernanceAction  prevGovAction anchor =  Constitution anchor SNothing


anchorToKeyValue  ma = addKeyIfJust "anchor" ma

addKeyIfJust  k = \case
  SJust val ->  [  k .= val]
  SNothing -> []
