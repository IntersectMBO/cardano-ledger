{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Genesis (
  expectedDijkstraGenesis,
  dijkstraPlutusV4CostModel,
) where

import Cardano.Ledger.BaseTypes (
  Milliseconds32 (..),
  StrictMaybe (..),
  boundRational,
  knownNonZeroBounded,
 )
import Cardano.Ledger.Coin (CoinPerByte (..), CompactForm (..))
import Cardano.Ledger.Core (MaxPledgeLeverage (..))
import Cardano.Ledger.Dijkstra.Genesis (DijkstraGenesis (..))
import Cardano.Ledger.Dijkstra.PParams (UpgradeDijkstraPParams (..))
import Cardano.Ledger.Plutus (
  CostModel,
  ExUnits (..),
  Language (PlutusV4),
  OrdExUnits (..),
  mkCostModel,
 )
import Cardano.Slotting.Slot (SlotInterval (..))
import Data.Maybe (fromJust)
import Test.Cardano.Ledger.Core.Rational (IsRatio (..))

expectedDijkstraGenesis :: DijkstraGenesis
expectedDijkstraGenesis =
  DijkstraGenesis
    { dgUpgradePParams =
        UpgradeDijkstraPParams
          { udppMaxRefScriptSizePerBlock = 1024 * 1024 -- 1MiB
          , udppMaxRefScriptSizePerTx = 200 * 1024 -- 200KiB
          , udppRefScriptCostStride = knownNonZeroBounded @25_600 -- 25 KiB
          , udppRefScriptCostMultiplier = fromJust $ boundRational 1.2
          , udppMaxPledgeLeverage = MaxPledgeLeverage SNothing
          , udppMinPoolMargin = fromJust $ boundRational 0.015
          , udppPlutusV4CostModel = dijkstraPlutusV4CostModel
          , udppLeiosAnnouncementPeriodLength = Milliseconds32 1_000
          , udppLeiosVotePeriodLength = Milliseconds32 4_000
          , udppLeiosDiffusionPeriodLength = Milliseconds32 7_000
          , udppLeiosCommitteeSize = 900
          , udppLeiosQuorumStakeThreshold = fromJust $ boundRational 0.75
          , udppMaxEndorserBlockReferencesSize = 100_000
          , udppMaxEndorserBlockTxsSize = 1_000_000
          , udppMaxEndorserBlockExUnits = OrdExUnits (ExUnits 720_000_000 200_000_000_000)
          , udppMaxRefScriptSizePerEndorserBlock = 4 * 1024 * 1024 -- 4 MiB
          , udppPerasMinCandidateBlockAge = SlotInterval 90
          , udppPerasHealingFactor = 1 %! 2
          , udppPerasCertBoost = 15
          , udppPerasTargetCommitteeSize = 800
          , udppPerasBootstrapRound = SJust 0
          , udppPerasQuorumThresholdSafetyMargin = 1 %! 20
          , udppRefInputsCostPerMultiAssetByte = CoinPerByte (CompactCoin 0)
          , udppRefInputsCostPerDatumByte = CoinPerByte (CompactCoin 0)
          }
    }

dijkstraPlutusV4CostModel :: CostModel
dijkstraPlutusV4CostModel =
  either (error . show) id $
    mkCostModel
      PlutusV4
      [ 100788
      , 420
      , 1
      , 1
      , 1000
      , 173
      , 0
      , 1
      , 1000
      , 59957
      , 4
      , 1
      , 11183
      , 32
      , 201305
      , 8356
      , 4
      , 16000
      , 100
      , 16000
      , 100
      , 16000
      , 100
      , 16000
      , 100
      , 16000
      , 100
      , 16000
      , 100
      , 100
      , 100
      , 16000
      , 100
      , 94375
      , 32
      , 132994
      , 32
      , 61462
      , 4
      , 72010
      , 178
      , 0
      , 1
      , 22151
      , 32
      , 91189
      , 769
      , 4
      , 2
      , 85848
      , 123203
      , 7305
      , -900
      , 1716
      , 960
      , 57
      , 85848
      , 0
      , 1
      , 1
      , 1000
      , 42921
      , 4
      , 2
      , 30623
      , 28755
      , 75
      , 1
      , 898148
      , 27279
      , 1
      , 51775
      , 558
      , 1
      , 39184
      , 1000
      , 60594
      , 1
      , 141895
      , 32
      , 83150
      , 32
      , 15299
      , 32
      , 76049
      , 1
      , 13169
      , 4
      , 22100
      , 10
      , 28999
      , 74
      , 1
      , 28999
      , 74
      , 1
      , 43285
      , 552
      , 1
      , 44749
      , 541
      , 1
      , 33852
      , 32
      , 68246
      , 32
      , 72362
      , 32
      , 7243
      , 32
      , 7391
      , 32
      , 11546
      , 32
      , 85848
      , 123203
      , 7305
      , -900
      , 1716
      , 960
      , 57
      , 85848
      , 0
      , 1
      , 90434
      , 519
      , 0
      , 1
      , 74433
      , 32
      , 85848
      , 123203
      , 7305
      , -900
      , 1716
      , 960
      , 57
      , 85848
      , 0
      , 1
      , 1
      , 85848
      , 123203
      , 7305
      , -900
      , 1716
      , 960
      , 57
      , 85848
      , 0
      , 1
      , 955506
      , 213312
      , 0
      , 2
      , 270652
      , 22588
      , 4
      , 1457325
      , 64566
      , 4
      , 20467
      , 1
      , 4
      , 0
      , 141992
      , 32
      , 100788
      , 420
      , 1
      , 1
      , 81663
      , 32
      , 59498
      , 32
      , 20142
      , 32
      , 24588
      , 32
      , 20744
      , 32
      , 25933
      , 32
      , 24623
      , 32
      , 43053543
      , 10
      , 53384111
      , 14333
      , 10
      , 43574283
      , 26308
      , 10
      , 16000
      , 100
      , 16000
      , 100
      , 962335
      , 18
      , 2780678
      , 6
      , 442008
      , 1
      , 52538055
      , 3756
      , 18
      , 267929
      , 18
      , 76433006
      , 8868
      , 18
      , 52948122
      , 18
      , 1995836
      , 36
      , 3227919
      , 12
      , 901022
      , 1
      , 166917843
      , 4307
      , 36
      , 284546
      , 36
      , 158221314
      , 26549
      , 36
      , 74698472
      , 36
      , 333849714
      , 1
      , 254006273
      , 72
      , 2174038
      , 72
      , 2261318
      , 64571
      , 4
      , 207616
      , 8310
      , 4
      , 1293828
      , 28716
      , 63
      , 0
      , 1
      , 1006041
      , 43623
      , 251
      , 0
      , 1
      , 100181
      , 726
      , 719
      , 0
      , 1
      , 100181
      , 726
      , 719
      , 0
      , 1
      , 100181
      , 726
      , 719
      , 0
      , 1
      , 107878
      , 680
      , 0
      , 1
      , 95336
      , 1
      , 281145
      , 18848
      , 0
      , 1
      , 180194
      , 159
      , 1
      , 1
      , 158519
      , 8942
      , 0
      , 1
      , 159378
      , 8813
      , 0
      , 1
      , 107490
      , 3298
      , 1
      , 106057
      , 655
      , 1
      , 1964219
      , 24520
      , 3
      , 607153
      , 231697
      , 53144
      , 0
      , 1
      , 116711
      , 1957
      , 4
      , 231883
      , 10
      , 1000
      , 24838
      , 7
      , 1
      , 232010
      , 32
      , 321837444
      , 25087669
      , 18
      , 617887431
      , 67302824
      , 36
      , 390841
      , 30257
      , 47
      , 27
      , 219951
      , 9444
      , 1
      , 1000
      , 228052
      , 228052
      , 3
      , 26
      , 29
      , 213283
      , 618401
      , 1998
      , 28258
      , 1
      , 1000
      , 38159
      , 2
      , 22
      , 1000
      , 128595
      , 1
      , 14
      , 18
      , 1000
      , 383231
      , 14
      , 29
      , 326163
      , 12304
      , 2
      , 4
      , 3
      , 129043
      , 10
      , 930912
      , 13220
      , 4
      , 3
      , 335279
      , 57077
      , 32
      , 32
      , 345402
      , 57932
      , 32
      , 36
      ]
