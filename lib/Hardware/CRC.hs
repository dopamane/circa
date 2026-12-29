{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (crcStep) where

import Clash.Prelude
import Data.Function
-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
