-- | SHA-256 from Go's crypto/sha256: no package binds it yet.
module Services.Sha256 (sha256Hex) where

import Go.Bytes (Bytes)

-- | The SHA-256 of the bytes, in lowercase hex.
foreign import sha256Hex :: Bytes -> String
