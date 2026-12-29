{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (crcByte) where

import Clash.Prelude
import Data.Function
import Data.Monoid
import Data.Semigroup

-- | poly,crc,byte
crcByte :: KnownNat n=>BitVector n -> BitVector n -> BitVector 8 -> BitVector n
crcByte p c b=crcChunk p $ c`xor`resize b`shiftL`size# p-8

crcChunk::(BitPack a,Bits a)=>a->a->a
crcChunk p= appEndo$stimesMonoid (8::Int) $ Endo$crcStep p

-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
