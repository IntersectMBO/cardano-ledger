{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Babbage.Transition (TransitionConfig (..), alonzoInjectCostModels) where

import Cardano.Ledger.Alonzo
import Cardano.Ledger.Alonzo.Transition
import Cardano.Ledger.Babbage.Era
import Cardano.Ledger.Babbage.State ()
import Cardano.Ledger.Babbage.Translation ()
import Cardano.Ledger.Genesis (NoGenesis (..))
import Cardano.Ledger.Shelley.Transition
import Control.DeepSeq (NFData)
import Lens.Micro
import NoThunks.Class (NoThunks (..))

instance EraTransition BabbageEra where
  newtype TransitionConfig BabbageEra = BabbageTransitionConfig
    { btcAlonzoTransitionConfig :: TransitionConfig AlonzoEra
    }
    deriving (Show, Eq, NoThunks, NFData)

  mkTransitionConfig NoGenesis = BabbageTransitionConfig

  injectIntoTestState hasFS cfg newEpochState =
    shelleyRegisterInitialFundsThenStaking
      hasFS
      cfg
      (alonzoInjectCostModels cfg newEpochState)

  tcPreviousEraConfigL =
    lens btcAlonzoTransitionConfig (\btc pc -> btc {btcAlonzoTransitionConfig = pc})

  tcTranslationContextL = lens (const NoGenesis) const

instance AlonzoEraTransition BabbageEra
