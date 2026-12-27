{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Component.ExpandSToNTTAxis
-- Description : AXI4-Stream gearbox and coefficient adapter from ExpandS (64-bit) to NTTAxis (256-bit)
-- License     : MIT
-- Standard    : NIST FIPS 204 (ML-DSA), q = 8380417
module Component.ExpandSToNTTAxis
  ( Input (..),
    Output (..),
    State (..),
    coeffToModQ,
    convertHalf,
    adapterT,
    expandSToNTTAxis,
    topEntity,
  )
where

import AXI4Stream (AXI4Stream (..), AXI4Stream64, idleAXI4Stream, validBeat)
import Clash.Prelude

-- | Input signals for ExpandS-to-NTTAxis adapter
data Input = Input
  { inStream :: AXI4Stream64
  , outReady :: Bool
  } deriving (Generic, NFDataX, Show, Eq)

-- | Output signals for ExpandS-to-NTTAxis adapter
data Output = Output
  { inReady   :: Bool
  , outStream :: AXI4Stream 256
  } deriving (Generic, NFDataX, Show, Eq)

-- | Internal FSM state
-- Tracks:
--   1. PassLow: Forwarding low 8 coefficients [31:0] and latching high 8 [63:32]
--   2. SendHigh: Draining latched high 8 coefficients while stalling upstream
data State
  = PassLow (Index 32)
  | SendHigh (BitVector 32) (Index 32)
  deriving (Generic, NFDataX, Show, Eq)

-- | Convert a 4-bit 2's complement coefficient in [-eta, eta] to a 32-bit
--   slot carrying an unsigned residue in [0, q) (q = 8380417) in bits [22:0].
coeffToModQ :: Signed 4 -> BitVector 32
coeffToModQ c =
  let c24 :: Signed 24
      c24 = signExtend c
      q24 :: Signed 24
      q24 = 8380417
      reduced :: Unsigned 23
      reduced =
        if c < 0
          then truncateB (bitCoerce (q24 + c24) :: Unsigned 24)
          else truncateB (bitCoerce c24 :: Unsigned 24)
   in zeroExtend (pack reduced)

-- | Unpack 8 4-bit coefficients (coeff 0 in LSB [3:0]) and pack 8 32-bit mod-q
--   slots (slot 0 in LSB [31:0]) matching Component.NTTAxis framing.
convertHalf :: BitVector 32 -> BitVector 256
convertHalf half =
  let coeffs :: Vec 8 (Signed 4)
      coeffs = reverse (unpack half)
      slots :: Vec 8 (BitVector 32)
      slots = map coeffToModQ coeffs
   in pack (reverse slots)

-- | Mealy transition function for 64-bit (16x4b) to 256-bit (8x32b) adapter.
-- Asserts TLAST on beat 31 of every 256-coefficient polynomial.
adapterT :: State -> Input -> (State, Output)
adapterT state Input{..} = case state of
  PassLow beatIdx ->
    let loWord    = convertHalf (slice d31 d0 (tdata inStream))
        hiHalf    = slice d63 d32 (tdata inStream)
        outBeat   = if tvalid inStream then validBeat loWord False else idleAXI4Stream
        nextState =
          if tvalid inStream && outReady
            then SendHigh hiHalf (beatIdx + 1)
            else PassLow beatIdx
     in (nextState, Output outReady outBeat)

  SendHigh hiHalf beatIdx ->
    let hiWord    = convertHalf hiHalf
        isLast    = beatIdx == maxBound
        outBeat   = validBeat hiWord isLast
        nextState =
          if outReady
            then PassLow (if isLast then 0 else beatIdx + 1)
            else SendHigh hiHalf beatIdx
     in (nextState, Output False outBeat)

-- | Sequential ExpandS-to-NTTAxis adapter with initial state PassLow 0
expandSToNTTAxis
  :: HiddenClockResetEnable dom
  => Signal dom Input
  -> Signal dom Output
expandSToNTTAxis = mealy adapterT (PassLow 0)

{-# ANN
  topEntity
  ( Synthesize
      { t_name = "Component_ExpandSToNTTAxis",
        t_inputs =
          [ PortName "CLK",
            PortName "RST",
            PortName "EN",
            PortProduct
              ""
              [ PortProduct
                  "S_AXIS"
                  [ PortName "TDATA",
                    PortName "TVALID",
                    PortName "TLAST"
                  ],
                PortName "M_AXIS_TREADY"
              ]
          ],
        t_output =
          PortProduct
            ""
            [ PortName "S_AXIS_TREADY",
              PortProduct
                "M_AXIS"
                [ PortName "TDATA",
                  PortName "TVALID",
                  PortName "TLAST"
                ]
            ]
      }
  )
  #-}
{-# NOINLINE topEntity #-}
-- | Top Entity for Verilog / SystemVerilog compilation
topEntity
  :: Clock System
  -> Reset System
  -> Enable System
  -> Signal System Input
  -> Signal System Output
topEntity = exposeClockResetEnable expandSToNTTAxis
