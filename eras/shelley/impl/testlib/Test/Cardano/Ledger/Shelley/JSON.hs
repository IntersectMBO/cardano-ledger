{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Shelley.JSON (
  roundTripJsonShelleyEraSpec,
) where

import Cardano.Ledger.Core
import Cardano.Ledger.Shelley.Transition
import Data.Proxy
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.JSON
import Test.Cardano.Ledger.Shelley.Era

roundTripJsonShelleyEraSpec :: forall era. ShelleyEraTest era => Proxy era -> Spec
roundTripJsonShelleyEraSpec _ =
  describe ("Shelley era JSON Roundtrip: " <> eraName @era) $ do
    roundTripJsonSpec @(TransitionConfig era)
