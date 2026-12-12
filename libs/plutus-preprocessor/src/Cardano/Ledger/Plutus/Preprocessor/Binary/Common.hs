module Cardano.Ledger.Plutus.Preprocessor.Binary.Common (
  compiledCodeToPlutusBinary,
) where

import Cardano.Base.Bytes (byteArrayFromShortByteString)
import Cardano.Ledger.Plutus.Language (PlutusBinary (..))
import PlutusLedgerApi.Common (serialiseCompiledCode)
import PlutusTx (CompiledCode)

-- | Serialise compiled Plutus code into a `PlutusBinary`. Serialisation is the same for all
-- Plutus language versions.
compiledCodeToPlutusBinary :: CompiledCode a -> PlutusBinary
compiledCodeToPlutusBinary = PlutusBinary . byteArrayFromShortByteString . serialiseCompiledCode
