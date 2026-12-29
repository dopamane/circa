{-# LANGUAGE DataKinds #-}
module Main (main) where

import Clash.Prelude
import Hardware.CRC
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Hardware.CRC" [crcByteTest]

crcByteTest :: TestTree
crcByteTest=testCase "crcByte" $ do
  crcByte (0x7::BitVector 8) 0x0 0x31 @?= 0x97
  crcByte (0x1021::BitVector 16) 0x0 0x22 @?= 0x420
  crcByte (0x4C11DB7::BitVector 32) 0x0 0x44 @?= 0x278206AB
