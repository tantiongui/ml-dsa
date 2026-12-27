# NIST FIPS 204 ML-DSA Hardware Implementation

Pure Haskell reference models and Clash HDL hardware implementations for NIST FIPS 204 (ML-DSA) algorithms.

## Key Modules

- **SampleInBall (Algorithm 29)**
  - Source: `clash-hash/src/Component/SampleInBall.hs`
  - Tests: `clash-hash/tests/Test/SampleInBall.hs` (52 unit tests: 50 official NIST ML-DSA-44 KAT vectors from `c_2.txt` + 2 boundary/security tests)
  - Summary: Generates 256-degree polynomials with Hamming weight $\tau = 39$ ($\pm 1$ non-zero coefficients) using a Mealy state machine. Conforms to NIST FIPS 204 Appendix C loop bounds with cutoff timeout and intermediate state zeroization.
- **CoeffFromHalfByte (Algorithm 15)**
  - Source: `clash-hash/src/Component/CoeffFromHalfByte.hs`
  - Summary: Converts 4-bit nibbles to polynomial coefficients in range $[-\eta, \eta]$ with rejection sampling for ML-DSA-44, 65, and 87.
- **RejBoundedPoly (Algorithm 31)**
  - Source: `clash-hash/src/Component/RejBoundedPoly.hs`
  - Tests: `clash-hash/tests/Test/RejBoundedPoly.hs` (26 unit tests: deterministic baseline, cutoff security, and SHAKE-256 random stream tests for $\eta \in \{2, 4\}$)
  - Summary: Samples 256-degree polynomials with coefficients bounded in $[-\eta, \eta]$ ($\eta \in \{2, 4\}$) using rejection sampling from a 64-bit AXI4-Stream. Conforms to NIST FIPS 204 Appendix C loop bounds (cutoff at 481 bytes) with intermediate state zeroization.
- **ExpandS (Algorithm 33)**
  - Source: `clash-hash/src/Component/ExpandS.hs`
  - Summary: Expands a 64-byte seed $\rho'$ into secret polynomial vectors $\mathbf{s}_1$ and $\mathbf{s}_2$ (2's complement `Signed 4` coefficients) over a 64-bit AXI4-Stream interface (16 coefficients per beat with `TREADY` backpressure and `TLAST` on the final beat), integrating SHAKE-256 absorption (`keccakF1600`) and `RejBoundedPoly`. Defaults to ML-DSA-44 ($\ell = 4, k = 4, \eta = 2$) at `topEntity`, with state zeroization on cutoff errors.
- **ExpandSToNTTAxis (AXI4-Stream Adapter)**
  - Source: `clash-hash/src/Component/ExpandSToNTTAxis.hs`
  - Tests: `clash-hash/tests/Test/ExpandSToNTTAxis.hs` (4 unit & integration tests: `Signed 4` → `mod q` mapping, 16→2×8 lane gearbox, per-polynomial `TLAST` under backpressure, and end-to-end `ExpandS` integration)
  - Summary: Bridges `ExpandS` (64-bit, 16 × `Signed 4` per beat) to `NTTAxis` (256-bit, 8 × 32-bit `mod q` slots per beat, $q = 8380417$), performing 1:2 beat splitting with a 32-bit upper-half buffer and asserting `TLAST` on beat 31 of every 256-coefficient polynomial.
- **NTT256 / NTT256Axis (Algorithm 41)**
  - Source: `clash-ntt/src/Component/NTT.hs`, `clash-ntt/src/Component/NTTAxis.hs`
  - Summary: Standalone 256-point forward NTT hardware accelerator (8-PE default, 11-stage pipelined butterfly, Montgomery multiplication, conflict-free banked RAM) with both parallel vector and configurable AXI4-Stream interfaces. See `clash-ntt/README.md` for build and benchmark instructions.
- **Hardware Metaprogramming & Generators**
  - Source: `clash-hash/src/TH.hs`
  - Summary: Template Haskell utilities for compile-time static circuit expansion in Clash (`mkRead2` for bit-slice multiplexers and `mkPopPair` for multi-stage FIFO buffer pattern matching in `SampleNTT6`).

## Getting Started

All development and benchmarking scripts are located under `clash-hash/`:

```bash
cd clash-hash
export PATH="$HOME/.ghcup/bin:$PATH"
```

### 1. Run Tests
```bash
# Run all tests in repository
stack test

# Run SampleInBall unit tests specifically (0.2s)
stack test --test-arguments="-p SampleInBall"

# Run RejBoundedPoly unit tests specifically (0.3s)
stack test --test-arguments="-p RejBoundedPoly"

# Run ExpandSToNTTAxis adapter unit & integration tests
stack test --test-arguments="-p ExpandSToNTTAxis"
```

### 2. Verilog Synthesis
Generates Verilog/SystemVerilog from Clash and performs logic synthesis:
```bash
# Synthesize SampleInBall
python3 scripts/synth.py SampleInBall

# Synthesize RejBoundedPoly
python3 scripts/synth.py RejBoundedPoly

# Synthesize ExpandS
python3 scripts/synth.py ExpandS

# Synthesize ExpandSToNTTAxis adapter
python3 scripts/synth.py ExpandSToNTTAxis

# Synthesize CoeffFromHalfByte
python3 scripts/synth.py CoeffFromHalfByte

# Synthesize SampleNTT6 (SN-O24-L6)
python3 scripts/synth.py SN-O24-L6
```

### 3. Run Benchmark
Runs the full pipeline (HDL gen, Yosys synthesis, OpenSTA timing):
```bash
# Benchmark SampleInBall
python3 scripts/bench.py SampleInBall

# Benchmark RejBoundedPoly
python3 scripts/bench.py RejBoundedPoly

# Benchmark ExpandS
python3 scripts/bench.py ExpandS
```

## Benchmark Results

Target period: 5.0 ns (200 MHz) with Nangate 45nm standard cell library.

| Module | Cells | Area ($\mu\text{m}^2$) | Critical Path (ns) | Worst Slack (ns) | WNS / TNS (ns) |
| :--- | ---: | ---: | ---: | ---: | ---: |
| `SampleInBall` | 11,607 | 14,694.372 | 1.24 | 3.72 | 0.000 / 0.000 |
| `RejBoundedPoly` | 15,218 | 20,854.134 | 1.37 | 3.59 | 0.000 / 0.000 |
| `ExpandS` | 41,429 | 59,203.088 | 1.40 | 3.57 | 0.000 / 0.000 |
