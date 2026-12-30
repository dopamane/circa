{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
module Main (main) where

import Clash.Prelude
import qualified Data.List as L
import Hardware.CRC
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Hardware.CRC" [crcByteTest,crcTest]

crcByteTest :: TestTree
crcByteTest=testCase "crcByte" $ do
  crcByte (0x7::BitVector 8) 0x0 0x31 @?= 0x97
  crcByte (0x1021::BitVector 16) 0x0 0x22 @?= 0x420
  crcByte (0x4C11DB7::BitVector 32) 0x0 0x44 @?= 0x278206AB

crcTest :: TestTree
crcTest=testCaseSteps"crc"$ \step ->do
  step "modbus"
  L.last (simulateN @System 5 (crc CRC{poly=0x8005,initv=0xFFFF,refin=True,refout=True
    ,finxor=0x0})$[b 0x44,b 0xA1,b 0x49,b 0xff]L.++L.repeat none) @?= (0xE632::BitVector 16)
  step "clrsetcfg-x25"
  L.last (simulateN @System 6 (crc CRC{poly=0,initv=0,refin=False,refout=False,finxor=0})$
    [none{polyM=Just 0x1021,initvM=Just 0xFFFF,refinM=Just True,refoutM=Just True
      ,finxorM=Just 0xFFFF,crcClr=True},b 0xab,b 0xcd,b 0x10,b 0x11]L.++L.repeat none) @?=
        (0xFF8A::BitVector 16)
  where
    none=CRCI Nothing Nothing Nothing Nothing Nothing Nothing False
    b byt=none{byteM=Just byt}
