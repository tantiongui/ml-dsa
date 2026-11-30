{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- |
-- Module      : Component.ExpandS
-- Description : Hardware implementation of NIST FIPS 204 ExpandS (Algorithm 33)
-- License     : MIT
-- Standard    : NIST FIPS 204 (ML-DSA), Algorithm 33 & Algorithm 31
module Component.ExpandS
  ( Input (..),
    Output (..),
    Phase (..),
    State (..),
    absorb66,
    byteSwap64,
    expandST,
    expandS,
    topEntity,
  )
where

import AXI4Stream (AXI4Stream (..), idleAXI4Stream)
import Clash.Prelude
import Component.RejBoundedPoly qualified as RBP
import Permutation qualified
import Sponge.NonPipelined (complementAt)
import TH (mkRead)

-- | Extract 64-bit output words in standard SHAKE256 sponge order.
$(mkRead "squeezeSlice" 1600 [(i, i * 64, 64) | i <- [0 .. 16]])

-- | Single Keccak-f[1600] round wrapped as an opaque synthesis boundary.
{-# OPAQUE keccakRound #-}
keccakRound :: Index 24 -> BitVector 1600 -> BitVector 1600
keccakRound = Permutation.keccakF1600

-- | Input signals for ExpandS hardware module
data Input = Input
  { start :: Bool
  , eta   :: Unsigned 3
  , rho   :: BitVector 512
  } deriving (Generic, NFDataX, Show, Eq)

-- | Output signals for ExpandS hardware module (parallel 2's complement vectors)
data Output (l :: Nat) (k :: Nat) = Output
  { busy  :: Bool
  , done  :: Bool
  , err   :: Bool
  , s1Out :: Vec l (Vec 256 (Signed 4))
  , s2Out :: Vec k (Vec 256 (Signed 4))
  } deriving (Generic, NFDataX, Show, Eq)

-- | Sub-phase tracking Keccak permutation and squeezing
data Phase
  = AbsorbNonce
  | Permute (Index 24)
  | Squeeze (Index 17) Bool
  deriving (Generic, NFDataX, Show, Eq)

-- | Internal FSM state for ExpandS
-- Tracks:
--   1. Idle: Waiting for start signal
--   2. Active: Iterating polynomial index 0..(l+k-1), running SHAKE256 and RejBoundedPoly
--   3. Done: Sampling completed, holding parallel secret vectors s1 and s2
--   4. Error: Loop bound exceeded (cutoff >= 481 bytes), intermediate state destroyed
data State (l :: Nat) (k :: Nat)
  = Idle
  | Active
      { phase    :: Phase
      , polyIdx  :: Index (l + k)
      , kState   :: BitVector 1600
      , subState :: RBP.State
      , polys    :: Vec (l + k) (Vec 256 (Signed 4))
      , curEta   :: Unsigned 3
      , curRho   :: BitVector 512
      }
  | Done (Vec (l + k) (Vec 256 (Signed 4)))
  | Error
  deriving (Generic, NFDataX, Show, Eq)

-- | Absorb 64-byte rho' || IntegerToBytes(nonce, 2) with SHAKE256 padding.
absorb66 :: BitVector 512 -> Unsigned 16 -> BitVector 1600
absorb66 r nonce = pad66Bytes (placeMsg r (pack nonce))
  where
    placeMsg :: BitVector 512 -> BitVector 16 -> BitVector 1600
    placeMsg rhoBV nonceBV = (0 :: BitVector 1072) ++# nonceBV ++# rhoBV

    pad66Bytes :: BitVector 1600 -> BitVector 1600
    pad66Bytes =
      complementAt 1087
        . complementAt 528
        . complementAt 529
        . complementAt 530
        . complementAt 531
        . complementAt 532

-- | Reorder 64-bit sponge output to match RejBoundedPoly big-endian beat unpacking.
byteSwap64 :: BitVector 64 -> BitVector 64
byteSwap64 w = pack (reverse (unpack w :: Vec 8 (Unsigned 8)))

isFetchBeat :: RBP.State -> Bool
isFetchBeat (RBP.FetchBeat {}) = True
isFetchBeat _                  = False

zeroPoly :: Vec 256 (Signed 4)
zeroPoly = repeat 0

-- | Mealy transition function for ExpandS (Algorithm 33).
-- Generates secret polynomial vectors s1 and s2 using RejBoundedPoly.
expandST
  :: forall l k
   . (KnownNat l, KnownNat k, 1 <= l, 1 <= k)
  => State l k
  -> Input
  -> (State l k, Output l k)
expandST state Input{..} = case state of
  Idle ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle (repeat zeroPoly) eta rho, Output True False False (repeat zeroPoly) (repeat zeroPoly))
    else
      (Idle, Output False False False (repeat zeroPoly) (repeat zeroPoly))

  Active{..} -> case phase of
    AbsorbNonce ->
      let kState'       = absorb66 curRho (fromIntegral polyIdx)
          (subState', _) = RBP.rejBoundedPolyT RBP.Idle (RBP.Input True curEta idleAXI4Stream)
       in ( Active (Permute 0) polyIdx kState' subState' polys curEta curRho
          , Output True False False (repeat zeroPoly) (repeat zeroPoly)
          )

    Permute roundIdx ->
      let kState' = keccakRound roundIdx kState
          phase'  = if roundIdx == maxBound then Squeeze 0 False else Permute (roundIdx + 1)
       in ( Active phase' polyIdx kState' subState polys curEta curRho
          , Output True False False (repeat zeroPoly) (repeat zeroPoly)
          )

    Squeeze wordIdx blockDone ->
      if isFetchBeat subState && blockDone then
        ( Active (Permute 0) polyIdx kState subState polys curEta curRho
        , Output True False False (repeat zeroPoly) (repeat zeroPoly)
        )
      else
        let fetchNow               = isFetchBeat subState
            beat                   = byteSwap64 (squeezeSlice kState wordIdx)
            inStream               = if fetchNow then AXI4Stream beat True False else idleAXI4Stream
            (subState', subOut)    = RBP.rejBoundedPolyT subState (RBP.Input False curEta inStream)
            (wordIdx', blockDone') =
              if fetchNow
                then if wordIdx == maxBound then (0, True) else (wordIdx + 1, False)
                else (wordIdx, blockDone)
         in if RBP.err subOut then
              (Error, Output False True True (repeat zeroPoly) (repeat zeroPoly))
            else if RBP.done subOut then
              let polys' = replace polyIdx (RBP.polyOut subOut) polys
               in if polyIdx == maxBound then
                    let (s1, s2) = splitAtI polys'
                     in (Done polys', Output False True False s1 s2)
                  else
                    ( Active AbsorbNonce (polyIdx + 1) 0 RBP.Idle polys' curEta curRho
                    , Output True False False (repeat zeroPoly) (repeat zeroPoly)
                    )
            else
              ( Active (Squeeze wordIdx' blockDone') polyIdx kState subState' polys curEta curRho
              , Output True False False (repeat zeroPoly) (repeat zeroPoly)
              )

  Done polys ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle (repeat zeroPoly) eta rho, Output True False False (repeat zeroPoly) (repeat zeroPoly))
    else
      let (s1, s2) = splitAtI polys
       in (Done polys, Output False True False s1 s2)

  Error ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle (repeat zeroPoly) eta rho, Output True False False (repeat zeroPoly) (repeat zeroPoly))
    else
      (Error, Output False True True (repeat zeroPoly) (repeat zeroPoly))

-- | Sequential ExpandS circuit with initial state Idle
expandS
  :: forall dom l k
   . (HiddenClockResetEnable dom, KnownNat l, KnownNat k, 1 <= l, 1 <= k)
  => Signal dom Input
  -> Signal dom (Output l k)
expandS = mealy expandST Idle

{-# ANN
  topEntity
  ( Synthesize
      { t_name = "Component_ExpandS",
        t_inputs =
          [ PortName "CLK",
            PortName "RST",
            PortName "EN",
            PortProduct
              ""
              [ PortName "START",
                PortName "ETA",
                PortName "RHO"
              ]
          ],
        t_output =
          PortProduct
            ""
            [ PortName "BUSY",
              PortName "DONE",
              PortName "ERR",
              PortName "S1_OUT",
              PortName "S2_OUT"
            ]
      }
  )
  #-}
{-# NOINLINE topEntity #-}
-- | Top Entity for Verilog / SystemVerilog compilation (ML-DSA-44: l = 4, k = 4)
topEntity
  :: Clock System
  -> Reset System
  -> Enable System
  -> Signal System Input
  -> Signal System (Output 4 4)
topEntity = exposeClockResetEnable expandS
