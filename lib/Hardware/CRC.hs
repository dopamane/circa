{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (crcStep) where

import Clash.Prelude
import Data.Function
-- | poly,state
crcStep :: KnownNat n=>BitVector n -> BitVector n -> BitVector n
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
