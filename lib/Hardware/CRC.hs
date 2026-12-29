{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.CRC (CRC(..),CRCI(..),crcS,crcT,crcByte) where

import Clash.Prelude
import Data.Function
import Data.Monoid
import Data.Semigroup

data CRC a=CRC{poly::a,initv::a,refin::Bool,refout::Bool,finxor::a}
  deriving(Eq,Functor,Generic,NFDataX,Show)
type CRC8=CRC (BitVector 8)
type CRC16=CRC (BitVector 16)
type CRC32=CRC (BitVector 32)

data CRCI a=CRCI{byteM::Maybe (BitVector 8),polyM::Maybe a}deriving(Eq,Generic,NFDataX,Show)

crcinit :: CRC a -> (CRC a,a)
crcinit s=(s,initv s)

setpoly::Maybe a->CRC a->CRC a
setpoly (Just p) s=s{poly=p}
setpoly Nothing s=s

setinit::Maybe a->CRC a->CRC a
setinit (Just i) s=s{initv=i}
setinit Nothing s=s

calccrc::KnownNat n=>CRCI (BitVector n) ->(CRC (BitVector n),BitVector n)
  ->(CRC (BitVector n),BitVector n)
calccrc CRCI{byteM=Nothing} s=s
calccrc CRCI{byteM=Just b} (cfg,crc)=(cfg,crcByte (poly cfg) crc b)

-- | poly,init
crcS :: HiddenClockResetEnable dom=>KnownNat n=>CRC (BitVector n)
  ->Signal dom (CRCI (BitVector n))->Signal dom (BitVector n)
crcS s =moore crcT snd (s,initv s)

crcT :: KnownNat n =>(CRC (BitVector n),BitVector n)->CRCI (BitVector n)
  ->(CRC (BitVector n),BitVector n)
crcT s CRCI{byteM=Nothing}=s
crcT (cfg,crc) CRCI{byteM=Just b}=(cfg,crcByte (poly cfg) crc b)

-- | poly,crc,byte
crcByte :: KnownNat n=>BitVector n -> BitVector n -> BitVector 8 -> BitVector n
crcByte p c b=crcChunk p $ c`xor`resize b`shiftL`(finiteBitSize p-8)

crcChunk::(BitPack a,Bits a)=>a->a->a
crcChunk p= appEndo$stimesMonoid (8::Int) $ Endo$crcStep p

-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
