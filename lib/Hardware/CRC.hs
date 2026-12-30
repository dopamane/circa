{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | cyclic redundancy check
module Hardware.CRC (CRC(..),CRCI(..),crc,crcByte) where

import Clash.Prelude
import Data.Function
import Data.Maybe
import Data.Monoid
import Data.Semigroup

-- | config
data CRC n=CRC{poly::BitVector n,initv::BitVector n,refin::Bool,refout::Bool
  ,finxor::BitVector n} deriving(Eq,Generic,NFDataX,Show)

-- | clear sets current crc to init
data CRCI n=CRCI{byteM::Maybe (BitVector 8),polyM::Maybe (BitVector n)
  ,initvM::Maybe(BitVector n),refinM::Maybe Bool,refoutM::Maybe Bool
  ,finxorM::Maybe(BitVector n),crcClr::Bool}deriving(Eq,Generic,NFDataX,Show)

setcfg::CRCI n->CRC n->CRC n
setcfg i=finxor'.refout'.refin'.init'.poly'
  where
    poly' s=maybe s (\p->s{poly=p})$polyM i
    init' s=maybe s (\v->s{initv=v})$initvM i
    refin' s=maybe s (\r->s{refin=r})$refinM i
    refout' s=maybe s(\r->s{refout=r})$refoutM i
    finxor' s=maybe s(\f->s{finxor=f})$finxorM i

calccrc::KnownNat n=>CRCI n ->(CRC n,BitVector n)->BitVector n
calccrc i@CRCI{crcClr=True} (cfg,_)=fromMaybe (initv cfg)$initvM i
calccrc CRCI{byteM=Just b} (cfg,c)=crcByte (poly cfg) c $ applyWhen (refin cfg) ref b
calccrc _ (_,c)=c

-- | update crc each clock
crc :: HiddenClockResetEnable dom=>KnownNat n=>CRC n->Signal dom (CRCI n)->Signal dom (BitVector n)
crc s =moore crcT crcO (s,initv s)

crcT :: KnownNat n=>(CRC n,BitVector n) ->CRCI n-> (CRC n,BitVector n)
crcT s@(cfg,_) i = (setcfg i cfg,calccrc i s)

crcO ::KnownNat n=>(CRC n,BitVector n) -> BitVector n
crcO (cfg,c)= xor (finxor cfg)$applyWhen (refout cfg) ref c

ref :: KnownNat n => BitVector n -> BitVector n
ref = v2bv . reverse . bv2v

-- | poly,crc,byte
crcByte :: KnownNat n=>BitVector n -> BitVector n -> BitVector 8 -> BitVector n
crcByte p c b=crcChunk p $ c`xor`resize b`shiftL`(finiteBitSize p-8)

crcChunk::(BitPack a,Bits a)=>a->a->a
crcChunk p= appEndo$stimesMonoid (8::Int) $ Endo$crcStep p

-- | poly,state
crcStep :: (BitPack a,Bits a)=>a->a->a
crcStep p c=applyWhen (bitToBool$msb c) (xor p)$c`shiftL`1
