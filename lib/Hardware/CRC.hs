{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (crcS,crcT,crcByte) where

import Clash.Prelude
import Clash.Prelude.Moore
import Data.Function
import Data.Monoid
import Data.Semigroup

-- | poly,init
crcS :: HiddenClockResetEnable dom=>KnownNat n=>BitVector n->BitVector n
  ->Signal dom (Maybe (BitVector 8)) ->Signal dom (BitVector n)
crcS p=medvedev $ crcT p

crcT :: KnownNat n=>BitVector n->BitVector n->Maybe(BitVector 8)->BitVector n
crcT p c =maybe c $ crcByte p c

-- | poly,crc,byte
crcByte :: KnownNat n=>BitVector n -> BitVector n -> BitVector 8 -> BitVector n
crcByte p c b=crcChunk p $ c`xor`resize b`shiftL`size# p-8

crcChunk::(BitPack a,Bits a)=>a->a->a
crcChunk p= appEndo$stimesMonoid (8::Int) $ Endo$crcStep p

-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
