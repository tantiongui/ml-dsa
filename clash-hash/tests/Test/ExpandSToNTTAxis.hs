{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}

module Test.ExpandSToNTTAxis (spec) where

import AXI4Stream (AXI4Stream (..), AXI4Stream64, idleAXI4Stream, validBeat)
import Clash.Prelude hiding (tlast)
import Component.ExpandS qualified as ES
import Component.ExpandSToNTTAxis qualified as Adapter
import Test.Hspec
import Prelude qualified as P

qVal :: P.Integer
qVal = 8380417

-- | Unpack 8 32-bit slots matching Component.NTTAxis (slot 0 in LSB [31:0]).
unpackSlots8 :: BitVector 256 -> [P.Integer]
unpackSlots8 word =
  let slots :: Vec 8 (BitVector 32)
      slots = reverse (unpack word)
   in P.map (P.fromIntegral . (unpack :: BitVector 32 -> Unsigned 32)) (toList slots)

expectedModQ :: Signed 4 -> P.Integer
expectedModQ c =
  let v = P.fromIntegral c :: P.Integer
   in if v < 0 then qVal P.+ v else v

-- | Step pure Mealy adapter over input beats with an arbitrary downstream ready schedule.
runAdapter :: [AXI4Stream64] -> [Bool] -> [(BitVector 256, Bool)]
runAdapter = go (Adapter.PassLow 0)
  where
    go _ [] _ = []
    go _ _ [] = []
    go st inBeats@(b : bs) (rdy : rdys) =
      let (st', out) = Adapter.adapterT st (Adapter.Input b rdy)
          outS       = Adapter.outStream out
          inNext     = if not (tvalid b) || Adapter.inReady out then bs else inBeats
          emitted    = [(tdata outS, tlast outS) | tvalid outS && rdy]
       in emitted P.++ go st' inNext rdys

-- | Step ExpandS (ML-DSA-44: l=4, k=4) connected directly to ExpandSToNTTAxis.
runExpandSWithAdapter :: BitVector 512 -> Unsigned 3 -> [Bool] -> (Bool, Bool, [(BitVector 256, Bool)])
runExpandSWithAdapter rho eta readySched =
  go 0 (ES.Idle @4 @4) (Adapter.PassLow 0) readySched []
  where
    maxCycles :: P.Int
    maxCycles = 10000

    go cyc esSt adSt rdys acc
      | cyc P.>= maxCycles = (False, True, P.reverse acc)
      | otherwise =
          let rdy      = case rdys of { (r : _) -> r; [] -> True }
              rdys'    = case rdys of { (_ : rs) -> rs; [] -> [] }
              startNow = cyc == 0
              -- Peek ExpandS output (tvalid/tdata do not depend on outReady)
              (_, esOut0) = ES.expandST @4 @4 esSt (ES.Input startNow eta rho False)
              (adSt', adOut) = Adapter.adapterT adSt (Adapter.Input (ES.streamOut esOut0) rdy)
              (esSt', esOut) = ES.expandST @4 @4 esSt (ES.Input startNow eta rho (Adapter.inReady adOut))
              outS = Adapter.outStream adOut
              acc' = if tvalid outS && rdy then (tdata outS, tlast outS) : acc else acc
           in if ES.done esOut && not (tvalid outS)
                then (True, ES.err esOut, P.reverse acc')
                else go (cyc P.+ 1) esSt' adSt' rdys' acc'

spec :: Spec
spec = describe "Component.ExpandSToNTTAxis" $ do
  it "maps Signed 4 coefficients in [-4..4] to [0, q) with zeroed upper 9 bits" $ do
    let inputs :: [Signed 4]
        inputs = [-4, -3, -2, -1, 0, 1, 2, 3, 4]
    P.mapM_
      (\c -> do
        let slot = Adapter.coeffToModQ c
            val  = P.fromIntegral (unpack slot :: Unsigned 32) :: P.Integer
        val `shouldBe` expectedModQ c
        slice d31 d23 slot `shouldBe` (0 :: BitVector 9)
      )
      inputs

  it "splits a 64-bit ExpandS beat into two 256-bit NTTAxis beats in LSB-first lane order" $ do
    let coeffs :: Vec 16 (Signed 4)
        coeffs =
          (-4) :> (-3) :> (-2) :> (-1) :> 0 :> 1 :> 2 :> 3
            :> 4 :> (-2) :> 1 :> 0 :> (-1) :> 2 :> (-4) :> 3 :> Nil
        inBeat = validBeat (ES.packCoeffs16 coeffs) True
        out    = runAdapter [inBeat, idleAXI4Stream] (P.replicate 10 True)
    P.length out `shouldBe` 2
    let (w0, l0) = out P.!! 0
        (w1, l1) = out P.!! 1
    l0 `shouldBe` False
    l1 `shouldBe` False
    unpackSlots8 w0 `shouldBe` P.map expectedModQ (P.take 8 (toList coeffs))
    unpackSlots8 w1 `shouldBe` P.map expectedModQ (P.drop 8 (toList coeffs))

  it "asserts TLAST on beat 31 of every 256-coeff polynomial across backpressure stalls" $ do
    let makeBeat :: P.Int -> AXI4Stream64
        makeBeat idx =
          let c :: Signed 4
              c = P.fromIntegral ((idx `P.mod` 5) P.- 2)
           in validBeat (ES.packCoeffs16 (repeat c)) (idx == 31)
        -- 2 polynomials = 32 input beats (upstream TLAST only on final beat)
        inBeats = P.map makeBeat [0 .. 31] P.++ P.replicate 20 idleAXI4Stream
        -- Stall pattern exercising PassLow and SendHigh backpressure
        rdys    = P.cycle [True, False, True, True, False, False, True]
        out     = runAdapter inBeats rdys
    P.length out `shouldBe` 64
    let lastFlags = P.map P.snd out
        expectedLasts = P.concat (P.replicate 2 (P.replicate 31 False P.++ [True]))
    lastFlags `shouldBe` expectedLasts

  it "integrates end-to-end with ExpandS (ML-DSA-44) under periodic NTTAxis-style stalls" $ do
    let rho :: BitVector 512
        rho = 0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef
        -- Simulate periodic downstream busy stalls
        rdys = P.cycle (P.replicate 7 True P.++ P.replicate 3 False)
        (finished, hasErr, beats) = runExpandSWithAdapter rho 2 rdys
    finished `shouldBe` True
    hasErr `shouldBe` False
    -- 8 polynomials * 32 beats/poly = 256 output beats
    P.length beats `shouldBe` 256
    let lastFlags = P.map P.snd beats
        expectedLasts = P.concat (P.replicate 8 (P.replicate 31 False P.++ [True]))
    lastFlags `shouldBe` expectedLasts
    let allCoeffs = P.concatMap (unpackSlots8 . P.fst) beats
        validSet  = [0, 1, 2, qVal P.- 2, qVal P.- 1]
    P.length allCoeffs `shouldBe` 2048
    P.all (`P.elem` validSet) allCoeffs `shouldBe` True
