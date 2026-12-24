module Keri.KeyState.PreRotation
    ( commitKey
    , verifyCommitment
    ) where

-- \|
-- Module      : Keri.KeyState.PreRotation
-- Description : Pre-rotation key commitment
-- Copyright   : (c) 2026 Cardano Foundation
-- License     : Apache-2.0
--
-- Implements simplified pre-rotation: each next-key
-- commitment is the CESR-encoded hash of the public
-- key in its CESR text form. During rotation, the revealed public key
-- is hashed and compared against the commitment.

import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Keri.Cesr.Decode qualified as Cesr
import Keri.Cesr.DerivationCode
    ( DerivationCode (Blake2bDigest)
    )
import Keri.Cesr.Encode qualified as Cesr
import Keri.Cesr.Primitive (Primitive (..))
import Keri.Crypto.Blake3 qualified as Blake3

{- | Create a pre-rotation commitment for a public
key. The commitment is the CESR-encoded hash of the
key in its CESR text form, as in KERI, not of its raw bytes.
-}
commitKey :: Text -> Either String Text
commitKey cesrKey = do
    _ <- Cesr.decode cesrKey
    let keyHash = Blake3.hash (encodeUtf8 cesrKey)
    pure $
        Cesr.encode
            Primitive
                { code = Blake2bDigest
                , raw = keyHash
                }

{- | Verify that a CESR-encoded public key matches a
pre-rotation commitment digest.
-}
verifyCommitment
    :: Text
    -- ^ CESR-encoded public key
    -> Text
    -- ^ CESR-encoded commitment digest
    -> Either String Bool
verifyCommitment cesrKey commitment = do
    computed <- commitKey cesrKey
    pure (computed == commitment)
