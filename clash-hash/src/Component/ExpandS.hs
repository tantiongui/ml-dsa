{-# LANGUAGE AllowAmbiguousTypes #-}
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
    packCoeffs16,
    expandST,
    expandS,
    topEntity,
  )
where

import AXI4Stream (AXI4Stream (..), AXI4Stream64, idleAXI4Stream, validBeat)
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
  { start    :: Bool
  , eta      :: Unsigned 3
  , rho      :: BitVector 512
  , outReady :: Bool
  } deriving (Generic, NFDataX, Show, Eq)

-- | Output signals for ExpandS hardware module (64-bit AXI4-Stream of 2's complement coefficients)
data Output = Output
  { busy      :: Bool
  , done      :: Bool
  , err       :: Bool
  , streamOut :: AXI4Stream64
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
--   3. EmitPoly: Streaming 16 beats of 16x4-bit coefficients over AXI4-Stream
--   4. Done: All secret polynomials streamed
--   5. Error: Loop bound exceeded (cutoff >= 481 bytes), intermediate state destroyed
data State (l :: Nat) (k :: Nat)
  = Idle
  | Active
      { phase    :: Phase
      , polyIdx  :: Index (l + k)
      , kState   :: BitVector 1600
      , subState :: RBP.State
      , curEta   :: Unsigned 3
      , curRho   :: BitVector 512
      }
  | EmitPoly
      { emitIdx  :: Index 16
      , emitPoly :: Vec 256 (Signed 4)
      , polyIdx  :: Index (l + k)
      , curEta   :: Unsigned 3
      , curRho   :: BitVector 512
      }
  | Done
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

-- | Pack 16 4-bit coefficients into a 64-bit beat (coeff 0 in LSB [3:0]).
packCoeffs16 :: Vec 16 (Signed 4) -> BitVector 64
packCoeffs16 coeffs = pack (reverse coeffs)

isFetchBeat :: RBP.State -> Bool
isFetchBeat (RBP.FetchBeat {}) = True
isFetchBeat _                  = False

-- | Mealy transition function for ExpandS (Algorithm 33).
-- Samples secret polynomial vectors s1 and s2 and streams 64-bit beats.
expandST
  :: forall l k
   . (KnownNat l, KnownNat k, 1 <= l, 1 <= k)
  => State l k
  -> Input
  -> (State l k, Output)
expandST state Input{..} = case state of
  Idle ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle eta rho, Output True False False idleAXI4Stream)
    else
      (Idle, Output False False False idleAXI4Stream)

  Active{..} -> case phase of
    AbsorbNonce ->
      let kState'        = absorb66 curRho (fromIntegral polyIdx)
          (subState', _) = RBP.rejBoundedPolyT RBP.Idle (RBP.Input True curEta idleAXI4Stream)
       in ( Active (Permute 0) polyIdx kState' subState' curEta curRho
          , Output True False False idleAXI4Stream
          )

    Permute roundIdx ->
      let kState' = keccakRound roundIdx kState
          phase'  = if roundIdx == maxBound then Squeeze 0 False else Permute (roundIdx + 1)
       in ( Active phase' polyIdx kState' subState curEta curRho
          , Output True False False idleAXI4Stream
          )

    Squeeze wordIdx blockDone ->
      if isFetchBeat subState && blockDone then
        ( Active (Permute 0) polyIdx kState subState curEta curRho
        , Output True False False idleAXI4Stream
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
              (Error, Output False True True idleAXI4Stream)
            else if RBP.done subOut then
              ( EmitPoly 0 (RBP.polyOut subOut) polyIdx curEta curRho
              , Output True False False idleAXI4Stream
              )
            else
              ( Active (Squeeze wordIdx' blockDone') polyIdx kState subState' curEta curRho
              , Output True False False idleAXI4Stream
              )

  EmitPoly{..} ->
    let chunks     = unconcat d16 emitPoly :: Vec 16 (Vec 16 (Signed 4))
        beat       = packCoeffs16 (chunks !! emitIdx)
        isLastBeat = emitIdx == maxBound && polyIdx == maxBound
        outStream  = validBeat beat isLastBeat
        nextState
          | outReady && emitIdx == maxBound =
              if polyIdx == maxBound
                then Done
                else Active AbsorbNonce (polyIdx + 1) 0 RBP.Idle curEta curRho
          | outReady  = EmitPoly (emitIdx + 1) emitPoly polyIdx curEta curRho
          | otherwise = EmitPoly emitIdx emitPoly polyIdx curEta curRho
     in (nextState, Output True False False outStream)

  Done ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle eta rho, Output True False False idleAXI4Stream)
    else
      (Done, Output False True False idleAXI4Stream)

  Error ->
    if start then
      (Active AbsorbNonce 0 0 RBP.Idle eta rho, Output True False False idleAXI4Stream)
    else
      (Error, Output False True True idleAXI4Stream)

-- | Sequential ExpandS circuit with initial state Idle
expandS
  :: forall dom l k
   . (HiddenClockResetEnable dom, KnownNat l, KnownNat k, 1 <= l, 1 <= k)
  => Signal dom Input
  -> Signal dom Output
expandS = mealy (expandST @l @k) (Idle @l @k)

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
                PortName "RHO",
                PortName "STREAM_OUT_TREADY"
              ]
          ],
        t_output =
          PortProduct
            ""
            [ PortName "BUSY",
              PortName "DONE",
              PortName "ERR",
              PortProduct
                "STREAM_OUT"
                [ PortName "TDATA",
                  PortName "TVALID",
                  PortName "TLAST"
                ]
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
  -> Signal System Output
topEntity = exposeClockResetEnable (expandS @System @4 @4)
