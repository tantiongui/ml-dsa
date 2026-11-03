{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- |
-- Module      : Test.Reference.RejBoundedPoly
-- Description : Pure Haskell software reference model for NIST FIPS 204 Algorithm 31 (RejBoundedPoly)
-- License     : MIT
module Test.Reference.RejBoundedPoly
  ( run,
  )
where

import Clash.Prelude
import Component.CoeffFromHalfByte (coeffFromHalfByte)
import Data.Word (Word8)

-- | Pure software reference model for NIST FIPS 204 Algorithm 31 (RejBoundedPoly).
-- Given eta parameter (2 or 4) and an unbounded stream of candidate rejection bytes,
-- samples 256 coefficients in range [-eta, eta].
run :: Unsigned 3 -> [Word8] -> Vec 256 (Signed 4)
run eta bytes = loop 0 (repeat 0) bytes
  where
    loop :: Index 257 -> Vec 256 (Signed 4) -> [Word8] -> Vec 256 (Signed 4)
    loop 256 poly _  = poly
    loop _   poly [] = poly
    loop j   poly (b : bs) =
      let z  = fromIntegral b :: Unsigned 8
          z0 = truncateB z :: Unsigned 4
          z1 = truncateB (shiftR z 4) :: Unsigned 4

          mC0 = coeffFromHalfByte z0 eta
          mC1 = coeffFromHalfByte z1 eta

          (j1, poly1) = case mC0 of
            Just c0 | j < 256  -> (j + 1, replace (fromIntegral j :: Index 256) c0 poly)
            _                  -> (j, poly)

          (j2, poly2) = case mC1 of
            Just c1 | j1 < 256 -> (j1 + 1, replace (fromIntegral j1 :: Index 256) c1 poly1)
            _                  -> (j1, poly1)
       in if j2 == 256
            then poly2
            else loop j2 poly2 bs
