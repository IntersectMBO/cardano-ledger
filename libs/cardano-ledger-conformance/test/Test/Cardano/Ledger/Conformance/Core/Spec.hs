{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Test.Cardano.Ledger.Conformance.Core.Spec (spec) where

import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (ADDRHASH)
import Cardano.Ledger.TxIn (TxId)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Conformance
import Test.Cardano.Ledger.Conformance.SpecTranslate.Test

spec :: Spec
spec =
  describe "Translation" $ do
    describe "Hashes are displayed in the same way in the implementation and in the spec" $ do
      hashDisplayProp @ConwayEra @TxId
    describe "Utility properties" $ do
      prop "vkeyToInteger and vkeyFromInteger are inverses" $
        \vk -> vkeyFromInteger (vkeyToInteger vk) === Just vk
      prop "hashToInteger and integerToHash are inverses" $
        \h -> integerToHash (hashToInteger @ADDRHASH h) === Just h
