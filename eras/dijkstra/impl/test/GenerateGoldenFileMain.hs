{-# LANGUAGE TypeApplications #-}

module Main where

import Cardano.Ledger.Dijkstra (DijkstraEra)
import Test.Cardano.Ledger.Alonzo.Translation.Golden (generateGoldenFile)
import Test.Cardano.Ledger.Dijkstra.Translation.TranslatableGen ()

-- | Generates golden translation file for Dijkstra era
main :: IO ()
main = generateGoldenFile @DijkstraEra "eras/dijkstra/impl/golden/translations.cbor"
