{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Test.RejBoundedPoly
-- Description : Unit Tests for Component.RejBoundedPoly (NIST FIPS 204 Algorithm 31)
--               Deterministic Baseline Tests, FIPS 204 Appendix C Security Cutoff Tests,
--               and Point-wise Bit-exact Verification against Software Reference Model.
module Test.RejBoundedPoly (spec) where

import AXI4Stream (AXI4Stream (..))
import Clash.Prelude
import Clash.Sized.Vector qualified as V
import Component.RejBoundedPoly (Input (..), Output (..), State (..), rejBoundedPolyT)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Word (Word8)
import Reference.Crypton (shake256)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Reference.RejBoundedPoly qualified as Reference
import Prelude qualified as P

-- | Complete unit test suite for RejBoundedPoly
spec :: Spec
spec = describe "RejBoundedPoly" $ do
  describe "Baseline Deterministic Tests (eta = 2)" $ do
    it "samples transparent sequential all-zero stream to all +2 coefficients" $ do
      -- 128 zero bytes produce 256 nibbles of 0. For eta=2: 2 - (0 mod 5) = 2.
      let candBytes = P.replicate 128 (0 :: Word8)
          candWords = packChunks candBytes
          candBeats = P.map (\w -> Input False 2 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 2 candBeats
          poly = polyOut out
          expectedPoly = Reference.run 2 candBytes

      done out `shouldBe` True
      err out `shouldBe` False
      poly `shouldBe` repeat 2
      poly `shouldBe` expectedPoly

    it "samples alternating nibble pattern correctly with rejection" $ do
      -- Byte 0xFA: z0 = 0x0A (10 < 15, coeff = 2 - 0 = 2), z1 = 0x0F (15 rejected)
      -- Byte 0x1B: z0 = 0x0B (11 < 15, coeff = 2 - 1 = 1), z1 = 0x01 (1 < 15, coeff = 2 - 1 = 1)
      let testPattern = P.take 256 (P.cycle [0xFA, 0x1B :: Word8])
          candWords = packChunks testPattern
          candBeats = P.map (\w -> Input False 2 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 2 candBeats
          poly = polyOut out
          expectedPoly = Reference.run 2 (unpackAll candWords)

      done out `shouldBe` True
      err out `shouldBe` False
      poly `shouldBe` expectedPoly

  describe "Baseline Deterministic Tests (eta = 4)" $ do
    it "samples transparent sequential all-zero stream to all +4 coefficients" $ do
      -- 128 zero bytes produce 256 nibbles of 0. For eta=4: 4 - 0 = 4.
      let candBytes = P.replicate 128 (0 :: Word8)
          candWords = packChunks candBytes
          candBeats = P.map (\w -> Input False 4 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 4 candBeats
          poly = polyOut out
          expectedPoly = Reference.run 4 candBytes

      done out `shouldBe` True
      err out `shouldBe` False
      poly `shouldBe` repeat 4
      poly `shouldBe` expectedPoly

    it "correctly rejects half-bytes >= 9 for eta = 4" $ do
      -- Byte 0x98: z0 = 8 (< 9, coeff = 4 - 8 = -4), z1 = 9 (>= 9, rejected)
      -- Byte 0x05: z0 = 5 (< 9, coeff = 4 - 5 = -1), z1 = 0 (< 9, coeff = 4 - 0 = 4)
      let testPattern = P.take 300 (P.cycle [0x98, 0x05, 0xAF :: Word8])
          candWords = packChunks testPattern
          candBeats = P.map (\w -> Input False 4 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 4 candBeats
          poly = polyOut out
          expectedPoly = Reference.run 4 (unpackAll candWords)

      done out `shouldBe` True
      err out `shouldBe` False
      poly `shouldBe` expectedPoly

  describe "FIPS 204 Appendix C Security & Cutoff (Table 3 Bound: 481 bytes)" $ do
    it "triggers cutoff at 481 bytes and zeroizes output on degenerate stream (eta = 4)" $ do
      -- 0xFF: both nibbles are 15, which are >= 9 (always rejected for eta = 4)
      let rejBytes = P.replicate 520 (0xFF :: Word8)
          candWords = packChunks rejBytes
          candBeats = P.map (\w -> Input False 4 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 4 candBeats
          poly = polyOut out
          nonZeros = [c | c <- toList poly, c /= 0]

      done out `shouldBe` True
      err out `shouldBe` True
      busy out `shouldBe` False
      tready out `shouldBe` False
      -- Verify intermediate state zeroization
      P.null nonZeros `shouldBe` True

    it "triggers cutoff at 481 bytes and zeroizes output on degenerate stream (eta = 2)" $ do
      -- 0xFF: both nibbles are 15, which are >= 15 (always rejected for eta = 2)
      let rejBytes = P.replicate 520 (0xFF :: Word8)
          candWords = packChunks rejBytes
          candBeats = P.map (\w -> Input False 2 (AXI4Stream w True False)) candWords
          out = runRejBoundedPolySim 2 candBeats
          poly = polyOut out
          nonZeros = [c | c <- toList poly, c /= 0]

      done out `shouldBe` True
      err out `shouldBe` True
      busy out `shouldBe` False
      tready out `shouldBe` False
      P.null nonZeros `shouldBe` True

  describe "SHAKE-256 Pseudo-random Stream Differential Tests (eta = 2 & 4)" $ do
    describe "eta = 2 (ML-DSA-44 / 87)" $ do
      for_ (P.zip [1 :: P.Int .. 10] testSeeds) $ \(idx, seedHex) ->
        it ("Seed #" P.++ P.show idx P.++ ": point-wise 100% bit-exact match against software model") $ do
          let (out, expectedPoly) = simulateShakeWithReference 2 seedHex
              poly = polyOut out
              coeffs = toList poly

          done out `shouldBe` True
          err out `shouldBe` False
          -- Check coefficient value range [-2, 2]
          P.all (\c -> c >= -2 P.&& c <= 2) coeffs `shouldBe` True
          -- Point-wise bit-exact comparison
          poly `shouldBe` expectedPoly

    describe "eta = 4 (ML-DSA-65)" $ do
      for_ (P.zip [1 :: P.Int .. 10] testSeeds) $ \(idx, seedHex) ->
        it ("Seed #" P.++ P.show idx P.++ ": point-wise 100% bit-exact match against software model") $ do
          let (out, expectedPoly) = simulateShakeWithReference 4 seedHex
              poly = polyOut out
              coeffs = toList poly

          done out `shouldBe` True
          err out `shouldBe` False
          -- Check coefficient value range [-4, 4]
          P.all (\c -> c >= -4 P.&& c <= 4) coeffs `shouldBe` True
          -- Point-wise bit-exact comparison
          poly `shouldBe` expectedPoly

-- | Execute FSM simulation and software reference model for a given SHAKE-256 seed
simulateShakeWithReference :: Unsigned 3 -> P.String -> (Output, Vec 256 (Signed 4))
simulateShakeWithReference etaVal seedHex =
  let seedBytes = hexToBS seedHex
      shakeOut = shake256 600 seedBytes
      shakeByteList = BS.unpack shakeOut
      candWords = packChunks shakeByteList
      expectedPoly = Reference.run etaVal (unpackAll candWords)
      candBeats = P.map (\w -> Input False etaVal (AXI4Stream w True False)) candWords
      hwOut = runRejBoundedPolySim etaVal candBeats
   in (hwOut, expectedPoly)

-- | Run RejBoundedPoly Mealy machine cycle-by-cycle respecting AXI4-Stream tready
runRejBoundedPolySim :: Unsigned 3 -> [Input] -> Output
runRejBoundedPolySim etaVal inputs =
  go (Input True etaVal (AXI4Stream 0 False False) : (inputs P.++ P.repeat (Input False etaVal (AXI4Stream 0 False False))))
     Idle
     (Output False False False False (repeat 0))
     (10000 :: Int)
  where
    go :: [Input] -> State -> Output -> Int -> Output
    go [] _ lastOut _ = lastOut
    go _  _ lastOut 0 = lastOut
    go (inp : inps) st lastOut cycles
      | done lastOut = lastOut
      | err lastOut  = lastOut
      | otherwise =
          let (st', out) = rejBoundedPolyT st inp
              inps' = if tready out then inps else inp : inps
           in go inps' st' out (cycles - 1)

-- | Pack 8 Word8 bytes into a 64-bit BitVector (Big-Endian matching Clash unpack)
packBytesBigEndian :: [Word8] -> BitVector 64
packBytesBigEndian bytes =
  let padded = P.take 8 (bytes P.++ P.repeat 0)
      vec = map fromIntegral (V.unsafeFromList padded) :: Vec 8 (Unsigned 8)
   in pack vec

-- | Group a byte stream into 64-bit beats
packChunks :: [Word8] -> [BitVector 64]
packChunks [] = []
packChunks bs =
  let (chunk, rest) = P.splitAt 8 bs
   in packBytesBigEndian chunk : packChunks rest

-- | Unpack a list of 64-bit words to Word8 list matching hardware unpacking order
unpackAll :: [BitVector 64] -> [Word8]
unpackAll [] = []
unpackAll (w : ws) =
  let vec = unpack w :: Vec 8 (Unsigned 8)
   in P.map fromIntegral (toList vec) P.++ unpackAll ws

-- | Convert hexadecimal string to ByteString
hexToBS :: P.String -> BS.ByteString
hexToBS [] = BS.empty
hexToBS (c1 : c2 : rest) =
  let b = (hexDigit c1 P.* 16) P.+ hexDigit c2
   in BS.cons (P.fromIntegral b) (hexToBS rest)
hexToBS _ = BS.empty

-- | Parse single hex character to Int
hexDigit :: P.Char -> P.Int
hexDigit c
  | c >= '0' P.&& c <= '9' = P.fromEnum c P.- P.fromEnum '0'
  | c >= 'a' P.&& c <= 'f' = P.fromEnum c P.- P.fromEnum 'a' P.+ 10
  | c >= 'A' P.&& c <= 'F' = P.fromEnum c P.- P.fromEnum 'A' P.+ 10
  | P.otherwise = 0

-- | 10 Representative test seeds
testSeeds :: [P.String]
testSeeds =
  [ "237C7B8820733D2CF35345F8A851996061675570CE42923EE2CD437E41B4A9B3",
    "2766E7AF9FF07D968D50CC05461CEFDDA4DDD2B856F92EBC92E29565EF31A652",
    "13FF7F329F91856F2BC49B01248091E6FEDF789DF8BF44C8413E5169C96BD290",
    "3DE7800219FB64662CE2179D02B2FE74C54D7F994280BE45827C39F25F170D0A",
    "87655EF7BC122C6FE77DADECD31A7F4F0EDAFE8EB50DEC734C2C5D737AB7FDEF",
    "069201C353FA2737198E3FB139FF98711DD375A37E069F7CF0628041F557D472",
    "5FF4E1DA1A2F8F6989EEF07839F4A151CEACF333685F49A6ADD6B91B503AF4F6",
    "12BFB3447DFE7144A6F0B41D2DA76F93526E051D2EB332EF825D2A424A59E0F2",
    "64655C5E9E839B8516D7675CA1CA70F9E9A6ED1ACBBA23D8F6DE59B408176CA8",
    "5D164F405A545CF82B7ED85C96A4CB4B4717591039E64ACB40758CE3EDF0C76C"
  ]
