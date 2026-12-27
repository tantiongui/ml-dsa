{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoStarIsType #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Component.NTTAxis (topEntity, AxisWord, AxisLanes, AxisBeats) where

import Clash.Prelude
import Component.NTT (datapath)
import Component.NTTCoeffController (IssueIndex, CoeffControl(..), makeCoeffControl)
import Component.NTTCoeffMem
  ( PhysicalAddress(..), ReadAddresses, ReadResults, WriteCommands
  , initialAddress, nextBase, physicalRamIndex, physicalRow
  )
import Component.NTTConfig (PECount, CoeffRamCount)
import GHC.TypeNats (Div)

-- Choose a power of two dividing 2 * PECount. Each lane is a 32-bit slot.
type AxisLanes = PECount
type AxisBeats = Div 256 AxisLanes
type AxisWord = BitVector (32 * AxisLanes)
type Groups = Div CoeffRamCount AxisLanes
type Beat = Index AxisBeats

beatAddress :: Beat -> PhysicalAddress
beatAddress i = initialAddress (fromIntegral i * natToNum @AxisLanes)

ramGroup :: PhysicalAddress -> Index Groups
ramGroup addr = fromIntegral (physicalRamIndex addr `div` natToNum @AxisLanes)

data Phase = Receive | Discard | Issue | Drain | Prime | Send
  deriving (Generic, NFDataX, Eq)

data State = State
  { phase :: Phase
  , position :: Beat
  , stage :: Index 8
  , issue :: IssueIndex
  , base :: Unsigned 6
  } deriving (Generic, NFDataX)

initial :: State
initial = State Receive 0 0 0 0

step :: State -> Bool -> Bool -> Bool -> Bool -> State
step s accepted lastIn finished sent =
  case phase s of
    Receive
      | accepted && lastIn && final -> initial {phase = Issue}
      | accepted && lastIn -> initial
      | accepted && final -> initial {phase = Discard}
      | accepted -> s {position = position s + 1}
    Discard
      | accepted && lastIn -> initial
    Issue
      | issue s == maxBound -> s {phase = Drain, issue = 0}
      | otherwise -> s {issue = issue s + 1}
    Drain
      | finished && stage s == maxBound -> s {phase = Prime, base = nextBase (base s)}
      | finished -> s {phase = Issue, base = nextBase (base s), stage = stage s + 1}
    Prime -> s {phase = Send}
    Send
      | sent && final -> initial
      | sent -> s {position = position s + 1}
    _ -> s
  where
    final = position s == maxBound

-- Aligned beats occupy consecutive RAMs in one row. Vec packs its head
-- at the MSB, while AXI lane zero occupies bits 31:0.
loadBeat :: State -> Bool -> AxisWord -> Maybe WriteCommands
loadBeat s accepted word
  | phase s == Receive && accepted =
      Just (concat (replace (ramGroup addr) writes (repeat (repeat Nothing))))
  | otherwise = Nothing
  where
    addr = beatAddress (position s)
    slots :: Vec AxisLanes (BitVector 32)
    slots = reverse (unpack word)
    writes = map (\slot -> Just (addressRow addr, unpack (slice d22 d0 slot))) slots

-- Prime issues the first synchronous read. On a stall, re-read the same
-- row and keep the same RAM group selected. Advance only on an output transfer.
readRows :: State -> Bool -> CoeffControl -> ReadAddresses
readRows s sent control
  | phase s == Prime || phase s == Send =
      repeat (physicalRow (base s) (fromIntegral (addressRow (beatAddress target))))
  | otherwise = ccReadAddresses control
  where
    target
      | sent && position s /= maxBound = position s + 1
      | otherwise = position s

selectResult :: State -> ReadResults -> AxisWord
selectResult s values = pack (reverse slots)
  where
    groups = unconcat (SNat @AxisLanes) values
    slots :: Vec AxisLanes (BitVector 32)
    slots = map (zeroExtend . pack) (groups !! ramGroup (beatAddress (position s)))

-- AXI4-Stream top entity
topEntity
  :: Clock System
  -> Signal System Bool
  -> Signal System AxisWord
  -> Signal System Bool
  -> Signal System Bool
  -> Signal System Bool
  -> ( Signal System Bool
     , Signal System AxisWord
     , Signal System Bool
     , Signal System Bool
     )

topEntity clk resetN inData inValid inLast outReady =
  (inReady, outData, outValid, outLast)

  where
    rst = unsafeFromActiveLow resetN
    state = withClockResetEnable clk rst enableGen (register initial next)
    next = step <$> state <*> accepted <*> inLast <*> finished <*> sent
    receiving s = phase s == Receive || phase s == Discard
    inReady = (&&) <$> resetN <*> (receiving <$> state)
    accepted = (&&) <$> inValid <*> inReady

    control s = makeCoeffControl (phase s == Issue) (stage s) (base s) (issue s)
    commands = control <$> state
    reads = readRows <$> state <*> sent <*> commands
    writes = loadBeat <$> state <*> accepted <*> inData
    (finished, values) = withClockResetEnable clk rst enableGen
      (datapath commands reads writes)

    outValid = (&&) <$> resetN <*> (((== Send) . phase) <$> state)
    sent = (&&) <$> outValid <*> outReady
    outLast = (&&) <$> outValid <*> (((== maxBound) . position) <$> state)
    outData = selectResult <$> state <*> values

-- HDL synthesis annotation
{-# ANN topEntity
  (Synthesize
    { t_name = "NTT256Axis"

    , t_inputs =
        [ PortName "aclk"
        , PortName "aresetn"
        , PortName "s_axis_tdata"
        , PortName "s_axis_tvalid"
        , PortName "s_axis_tlast"
        , PortName "m_axis_tready"
        ]

    , t_output = PortProduct ""
        [ PortName "s_axis_tready"
        , PortName "m_axis_tdata"
        , PortName "m_axis_tvalid"
        , PortName "m_axis_tlast"
        ]
    }) #-}