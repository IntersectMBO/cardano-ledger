{-# LANGUAGE TypeApplications #-}

-- | Deserializes `TranslationInstance`s from golden/translations.cbor file.
--
-- To regenerate the golden file (for example, if the logic in the translation changes),
-- run the following command from the root of the repository:
-- cabal run cardano-ledger-dijkstra:gen-golden
module Test.Cardano.Ledger.Dijkstra.GoldenTranslation (
  spec,
) where

import Cardano.Ledger.Dijkstra (DijkstraEra)
import Paths_cardano_ledger_dijkstra (getDataFileName)
import Test.Cardano.Ledger.Alonzo.Translation.Golden (assertTranslationResultsMatchGolden)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Dijkstra.Binary.Annotator ()
import Test.Cardano.Ledger.Dijkstra.Translation.TranslatableGen ()

spec :: Spec
spec =
  describe "Golden translation tests" $
    it "golden/translations.cbor" $
      assertTranslationResultsMatchGolden @DijkstraEra $
        getDataFileName "golden/translations.cbor"
