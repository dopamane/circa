{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (crcChunk) where

import Clash.Prelude
import Data.Function
import Data.Monoid
import Data.Semigroup

crcChunk::(BitPack a,Bits a)=>Int->a->a->a
crcChunk s p= appEndo$stimesMonoid s $ Endo$crcStep p

-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
