module ExpandS where

import Data.Bits (shiftR)
import Data.Maybe (mapMaybe)
import Data.Word (Word8, Word16)

type Poly = [Int]
type Seed = [Word8]

-- Algorithm 15: CoeffFromHalfByte
-- Convert 4-bit nibble to coefficient in [-eta, eta]
coeffFromHalfByte :: Int -> Int -> Maybe Int
coeffFromHalfByte b eta
  | eta == 2 && b < 15 = Just (2 - (b `mod` 5))
  | eta == 4 && b < 9  = Just (4 - b)
  | otherwise          = Nothing

-- Split byte into low and high nibbles
splitByte :: Word8 -> [Int]
splitByte z = [z0, z1]
  where
    zInt = fromIntegral z
    z0   = zInt `mod` 16
    z1   = zInt `div` 16

-- Algorithm 31: RejBoundedPoly
-- Sample 256 bounded coefficients in [-eta, eta]
rejBoundedPoly :: Int -> [Word8] -> Poly
rejBoundedPoly eta stream =
  take 256 $ mapMaybe (`coeffFromHalfByte` eta) $ concatMap splitByte stream

-- Algorithm 11: IntegerToBytes(r, 2)
-- Convert 16-bit integer to 2 bytes (little-endian)
integerToBytes2 :: Word16 -> [Word8]
integerToBytes2 r = [fromIntegral r, fromIntegral (shiftR r 8)]

-- Sample single polynomial for given nonce
sampleSinglePoly :: ([Word8] -> [Word8]) -> Int -> Seed -> Word16 -> Poly
sampleSinglePoly shake256 eta rho nonce = rejBoundedPoly eta stream
  where
    nonceBytes   = integerToBytes2 nonce
    extendedSeed = rho ++ nonceBytes
    stream       = shake256 extendedSeed

-- Algorithm 33: ExpandS
-- Sample secret polynomial vectors s1 and s2
expandS :: ([Word8] -> [Word8]) -> Int -> Int -> Int -> Seed -> ([Poly], [Poly])
expandS shake256 eta l k rho = (s1, s2)
  where
    sample nonce = sampleSinglePoly shake256 eta rho nonce
    s1 = map sample [0 .. fromIntegral (l - 1)]
    s2 = map sample [fromIntegral l .. fromIntegral (l + k - 1)]
