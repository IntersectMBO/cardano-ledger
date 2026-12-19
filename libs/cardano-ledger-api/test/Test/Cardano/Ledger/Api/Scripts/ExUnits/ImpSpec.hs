{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Api.Scripts.ExUnits.ImpSpec (spec) where

import Cardano.Ledger.Alonzo.TxWits
import Cardano.Ledger.Api.Tx (evalStAnnTxExUnits, evalSubTxExUnits)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.UTxO
import Cardano.Ledger.Plutus
import Cardano.Ledger.Shelley.API.Mempool
import Cardano.Ledger.Shelley.LedgerState
import qualified Data.Map.Strict as Map
import Data.Proxy
import Lens.Micro
import Lens.Micro.Mtl
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples

spec :: Spec
spec = withImpInitEachEraVersion (Proxy @DijkstraEra) $
  describe "evalSubTxExUnits" $
    it "Estimates each sub-transaction on its own as within its batch" $ do
      let scriptHash = hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
      txIn1 <- produceScript scriptHash
      txIn2 <- produceScript scriptHash
      let overrideSubTxExUnits ::
            Tx TopTx DijkstraEra -> ImpTestM DijkstraEra (Tx TopTx DijkstraEra)
          overrideSubTxExUnits tx = do
            pp <- getsNES $ nesEsL . curPParamsEpochStateL
            utxo <- getUTxO
            Globals {epochInfo, systemStart} <- use impGlobalsL
            let stAnnTx = mkStAnnTx epochInfo systemStart pp utxo mempty tx
                batchReports =
                  Map.fromList
                    [ ( txIdTx (subStAnnTx ^. txStAnnTxG)
                      , evalStAnnTxExUnits subStAnnTx (pp ^. ppMaxTxExUnitsL) (pp ^. ppCostModelsL)
                      )
                    | subStAnnTx <- subTransactionsStAnnTx stAnnTx
                    ]
            flip traverseSubTxs tx $ \subTx -> do
              let report = evalSubTxExUnits pp subTx utxo epochInfo systemStart
              Map.lookup (txIdTx subTx) batchReports `shouldBe` Just report
              units <- either (fail . show) pure $ sequence report
              let redeemers = subTx ^. witsTxL . rdmrsTxWitsL . unRedeemersL
              Map.keysSet units `shouldBe` Map.keysSet redeemers
              (fixupPPHash >=> rederiveAddrTxWits) $
                subTx
                  & witsTxL . rdmrsTxWitsL . unRedeemersL
                    .~ Map.intersectionWith (\exUnits (dat, _) -> (dat, exUnits)) units redeemers
      withPostFixup (overrideSubTxExUnits >=> rederiveAddrTxWits) $
        submitTx_ $
          mkTopTxWithSubTxs
            [ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn1]
            , mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn2]
            ]
