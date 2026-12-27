# ML-DSA in Haskell and Clash

This project implements parts of **ML-DSA (FIPS 204)** in Haskell and explores a synthesizable hardware implementation of the 256-point Number Theoretic Transform (NTT) using **Clash**.

The hardware exposes two interfaces to the same forward NTT datapath.

| Top level | Interface | 8-PE latency |
|---|---|---:|
| [Component.NTT](src/Component/NTT.hs) | Parallel vector with `start` and `done` | 250 cycles |
| [Component.NTTAxis](src/Component/NTTAxis.hs) | AXI4-Stream with eight 32-bit slots per beat | 297 cycles without stalls |

The vector measurement runs from `start` to `done`. The stream measurement includes all input and output transfers. See [AXI4-Stream integration](#axi4-stream-integration) for the wire format and [Benchmarking](#benchmarking) for reproducible commands.

## Quick start

From the repository root, enter the development shell and run the functional tests and both cycle simulations.

```bash
nix develop
stack build
stack test
stack run ntt-cycles
stack run ntt-cycles -- --axis
```

The software includes forward and inverse transforms, polynomial operations and key-generation support. Signing and verification remain incomplete.

## Main modules

### Software implementation

| Module | Purpose |
|---|---|
| `MLDSA` | Main ML-DSA module |
| `MLDSA.KeyGen` | Key generation and key encoding support |
| `MLDSA.NTT` | Software forward and inverse NTT reference |
| `MLDSA.Polynomial` | Polynomial types and operations |
| `MLDSA.Auxiliary` | Supporting ML-DSA functions |

### Clash hardware implementation

| Module | Purpose |
|---|---|
| `Component.NTT` | Top-level interface, controller state machine, load/unload logic, and module integration |
| `Component.NTTAxis` | AXI4-Stream framing, parallel RAM access and backpressure |
| `Component.NTTCore` | Modular arithmetic, 11-stage pipelined PE, and generic PE array |
| `Component.NTTCoeffMem` | Conflict-free coefficient memory with `4 * PECount` synchronous RAM blocks |
| `Component.NTTCoeffController` | Coefficient addresses, twiddle addresses, PE operand routing, and writeback control |
| `Component.NTTTwiddleMem` | One synchronous twiddle-factor ROM read lane per PE |
| `Component.NTTConfig` | PE count and derived issue counts and memory dimensions |
| `Component.NTTConstants` | Montgomery-domain ML-DSA twiddle-factor table |
| `Component.NTTTH` | Template Haskell helpers for fixed pipeline delays |

## NTT parameters

The implementation uses the ML-DSA modulus:

```text
q = 8380417
```

The transform contains:

```text
256 coefficients
8 radix-2 stages
128 butterflies per stage
1024 butterfly operations in total
PECount butterflies issued per cycle
128 / PECount issue cycles per stage
```

The forward transform uses the following logical stage lengths:

```text
128, 64, 32, 16, 8, 4, 2, 1
```

The zeta table is consumed as follows:

| Stage length | Zeta indices |
|---:|---:|
| 128 | 1 |
| 64 | 2-3 |
| 32 | 4-7 |
| 16 | 8-15 |
| 8 | 16-31 |
| 4 | 32-63 |
| 2 | 64-127 |
| 1 | 128-255 |

`zetasMont[0]` is not used by the forward NTT.

## Montgomery representation

The Clash butterfly uses Montgomery multiplication with:

```text
R = 2^24
R mod q = 16382
-q^(-1) mod R = 8380415
R^2 mod q = 196580
```

The hardware representation is:

```text
Polynomial input coefficients: ordinary values modulo q
Twiddle factors stored in hardware: zeta * R mod q
NTT output coefficients: ordinary values modulo q
```

The butterfly computes:

```text
t    = MontgomeryReduce(zetaMont * b)
outA = a + t mod q
outB = a - t mod q
```

Because `zetaMont = zeta * R mod q`, Montgomery reduction returns the ordinary-domain product `zeta * b mod q`.

The hardware twiddle ROM is initialized from `Component.NTTConstants.zetasMont`. Code that builds an alternative hardware twiddle table must convert ordinary zeta values first:

```haskell
toMontgomeryInteger :: Integer -> Integer
toMontgomeryInteger x =
  ((x `mod` 8380417) * 16382) `mod` 8380417
```

## Current hardware architecture

Set the number of processing elements in [NTTConfig.hs](src/Component/NTTConfig.hs). The current configuration issues eight butterflies per cycle.

```haskell
type PECount = 8
```

The controller issues coefficient-memory addresses, twiddle-ROM addresses, and
writeback metadata. Synchronous memory outputs pass through a PE-input register
and then the 11-stage butterfly pipelines before returning to coefficient memory.

Each PE computes one radix-2 butterfly, producing two coefficient values.
After the pipeline fills, the array can produce `PECount` butterfly results
(`2 * PECount` coefficient values) per cycle during a stage's output stream.

The controller drains the pipeline between stages.

| Parameter | Formula | 2 PEs | 4 PEs | 8 PEs | 16 PEs |
|---|---|---:|---:|---:|---:|
| Issue cycles per stage | `128 / PECount` | 64 | 32 | 16 | 8 |
| Total butterfly issue cycles | `1024 / PECount` | 512 | 256 | 128 | 64 |
| Coefficient RAM blocks | `4 * PECount` | 8 | 16 | 32 | 64 |
| Depth per RAM block | `96 / PECount` | 48 | 24 | 12 | 6 |
| Logical load/unload rows | `64 / PECount` | 32 | 16 | 8 | 4 |
| Twiddle read lanes | `PECount` | 2 | 4 | 8 | 16 |

These are configuration dimensions, not measured total latencies. Run functional
tests and cycle simulation after changing the PE count.

### Controller phases

`Component.NTT` uses the following phases:

| Phase | Purpose |
|---|---|
| `Idle` | Wait for `start` |
| `Load` | Load `4 * PECount` coefficients per cycle into coefficient memory |
| `Issue` | Issue `PECount` butterflies per cycle |
| `Drain` | Wait for the final pipelined result of a stage |
| `UnloadIssue` | Read `4 * PECount` final coefficients per cycle |
| `UnloadDrain` | Capture the final synchronous-memory output and assert completion |

The transform requires `128 / PECount` issue cycles per stage, with `PECount`
defined in `Component.NTTConfig`. The two-PE configuration requires 64 issue
cycles per stage. Complete operation latency also includes input loading,
eight pipeline drains, and output unloading.

`bench NTT` measures the exact interface-visible latency by simulation whenever it runs.

### Coefficient memory

The coefficient store uses four banks with `PECount` RAM blocks per bank.
Its total capacity remains:

```text
4 * PECount * (96 / PECount) = 384 coefficient locations = 1.5N
```

The `64 / PECount` live logical rows rotate through `96 / PECount` physical
rows. Base offsets follow `0`, `64 / PECount`, `32 / PECount`, then `0` again.

For two PEs these offsets are 0, 32, and 16; for 16 PEs they are 0, 4, and 2.

This arrangement uses fewer coefficient locations than two full polynomial
buffers (`2N = 512`). Physical implementation area still depends on the target
technology and memory mapping.

### Twiddle memory and timing isolation

Earlier versions selected twiddle factors combinationally inside the coefficient controller. That created a path through stage decoding, a large twiddle multiplexer, and the first multiplication stage.

The current version uses one synchronous twiddle ROM read lane per PE and a PE-input register. Coefficients, twiddles, and metadata are aligned after the one-cycle memory read:

| Cycle | Event |
|---|---|
| `n` | Issue coefficient and twiddle addresses |
| `n + 1` | Receive memory outputs and aligned read control |
| `n + 2` | Register complete PE inputs |
| `n + 13` | Receive PE results with aligned write metadata |

The PE-input register adds one cycle of latency per stage drain but does not reduce throughput.

## Parallel vector interface

`Component.NTT.topEntity` exposes:

```haskell
topEntity
  :: Clock System
  -> Reset System
  -> Enable System
  -> Signal System Bool
  -> Signal System (Vec 256 Coeff)
  -> ( Signal System Bool
     , Signal System (Vec 256 Coeff)
     )
```

The Boolean input is `start`. Pulse it for one enabled cycle while the controller
is idle; requests during an active transform are ignored.

The Boolean output is a one-cycle `done` indication when enable remains high,
and the vector output contains the completed 256-point transform.

Hold enable high throughout the benchmark measurement.

## AXI4-Stream integration

Use the Clash top entity `Component.NTTAxis.topEntity` to generate `NTT256Axis`.

The wrapper writes incoming coefficients directly into the banked memory and reads results from the same RAMs. It processes one polynomial at a time.

No separate RTL wrapper or external start signal is required.

```mermaid
flowchart TD
    S["AXI input"] -->|"256 bits"| U["Unpack 8 coefficients"]
    U --> W["Select RAM writes"]
    W --> M["4 banks of 8 RAMs"]
    M -->|"16 operands"| P["8 butterfly PEs"]
    T["Twiddle ROM"] --> P
    P -->|"16 results"| W
    M --> R["Select 8 results"]
    R --> O["Pack 256-bit AXI output"]
    C["Controller"] -.-> W
    C -.-> R
    C -.-> T
```

### Ports and framing

Directions are relative to the accelerator. All transfers use the rising edge of `aclk`.

| Port | Direction | Function |
|---|---|---|
| `aclk`, `aresetn` | In | Clock and active-low reset |
| `s_axis_tdata` | In | Input beat, 256 bits by default |
| `s_axis_tvalid`, `s_axis_tlast` | In | Valid input and final beat of the polynomial |
| `s_axis_tready` | Out | Wrapper can accept an input beat |
| `m_axis_tdata` | Out | Transformed coefficients in the same slot format |
| `m_axis_tvalid`, `m_axis_tlast` | Out | Valid output and final beat of the result |
| `m_axis_tready` | In | Downstream component can accept an output beat |

A beat transfers only when `TVALID` and `TREADY` are both high.

Hold input data, valid and last stable until accepted. The wrapper holds the corresponding output signals stable during backpressure. It deasserts input ready during computation and output.

Each frame contains 256 ordinary residues in `[0, 8380417)`.

Slot `j` occupies bits `[32*j+31 : 32*j]`. The low 23 bits carry the coefficient. The wrapper ignores the upper nine input bits and clears them on output.

Every slot is populated. There is no `TKEEP` port.

| Beat (zero-based) | Bits 31–0 | Bits 63–32 | … | Bits 255–224 | TLAST |
|---:|---|---|---|---|---:|
| 0 | a[0] | a[1] | … | a[7] | 0 |
| 1 | a[8] | a[9] | … | a[15] | 0 |
| 31 | a[248] | a[249] | … | a[255] | 1 |

### Controller and latency

```mermaid
stateDiagram-v2
    [*] --> Receive
    Receive --> Receive : Early TLAST resets position
    Receive --> Discard : Final beat lacks TLAST
    Discard --> Receive : Accept TLAST
    Receive --> Issue : Accept final beat with TLAST
    Issue --> Drain : Last issue of stage
    Drain --> Issue : Writeback complete, more stages
    Drain --> Prime : Final stage complete
    Prime --> Send : First RAM read ready
    Send --> Send : Stall or transfer nonfinal beat
    Send --> Receive : Final output accepted
```

An early `TLAST` drops the incomplete frame.

If the last expected beat lacks `TLAST`, the wrapper discards input through the next accepted `TLAST`.

Neither error generates a result. The next complete frame overwrites all input locations.

| Phase | Work at 8 PEs and 256 bits | Cycles without stalls |
|---|---|---:|
| Receive | Accept 32 beats | 32 |
| Issue | 16 issue cycles per stage × 8 stages | 128 |
| Drain | 13 cycles per stage × 8 stages | 104 |
| Prime | Start the first synchronous result read | 1 |
| Send | Transfer 32 beats | 32 |
| **Total** | **One complete polynomial** | **297** |

### Stream width

[NTTAxis.hs](src/Component/NTTAxis.hs) sets `AxisLanes = PECount` by default.

To fix the width independently, set `type AxisLanes = 4` for a 128-bit stream, for example. Choose a power of two that divides `2 * PECount` so each aligned beat fits in one RAM group.

Regenerate the HDL and match both connected interfaces after changing the width.

With eight PEs, each frame takes `256 / AxisLanes` beats in each direction.

The simulated latency without stalls is:

```text
233 + 2 * (256 / AxisLanes)
```

Input gaps and output stalls extend the transaction.

| TDATA width | Lanes | Beats per direction | Simulated cycles |
|---:|---:|---:|---:|
| 32 bits | 1 | 256 | 745 |
| 64 bits | 2 | 128 | 489 |
| 128 bits | 4 | 64 | 361 |
| **256 bits** | **8** | **32** | **297** |
| 512 bits | 16 | 16 | 265 |

## Synthesis and timing results

### 8 PEs with an 11-stage butterfly

The 32-bit stream and parallel top levels have reported synthesis and STA results. The 256-bit row has simulation results only. Area and timing depend on the synthesized interface width.

| Interface | Latency (cycles) | Area (µm²) | Critical path (ns) | Worst slack (ns) |
|---|---:|---:|---:|---:|
| Parallel vector | 250 | 312,851.112 | 1.33 | 3.64 |
| AXI4-Stream, 32 bits | 745 | 183,779.134 | 1.22 | 3.74 |
| AXI4-Stream, 256 bits | 297 | — | — | — |

### Historical 10-stage vector benchmarks

These Nangate45 results predate the additional modular correction stage.

| Metric | 2 PEs | 4 PEs | 8 PEs |
|---|---:|---:|---:|
| Area (µm²) | 213,222.940 | 245,891.464 | 310,231.544 |
| Critical path (ns) | 1.28 | 1.34 | 1.36 |
| Start-to-done latency (cycles) | 674 | 386 | 242 |
| Worst slack at a 5 ns constraint (ns) | 3.68 | 3.62 | 3.60 |
| WNS (ns) | 0.000 | 0.000 | 0.000 |
| TNS (ns) | 0.000 | 0.000 | 0.000 |

## Development environment

The recommended workflow uses Nix and Stack.

Enter the development shell from the repository root:

```bash
nix develop
```

The shell provides:

- GHC 9.6.6
- Stack
- Cabal
- Clash
- Yosys
- Python
- Synthesis, benchmark, and STA helper commands

## Build

Inside `nix develop`:

```bash
stack build
```

## Testing

The main full-transform test module is:

```text
tests/Test/NTT256.hs
```

The tests cover:

- Montgomery multiplication against ordinary modular multiplication
- Montgomery boundary cases
- Zero-polynomial behavior
- Full-transform agreement with `MLDSA.NTT.ntt`
- Coefficient outputs remaining in `[0, q)`
- Correct omission of zeta index zero
- Randomized reduced-input cases
- AXI framing recovery, input gaps, stalled output beats, final `TLAST` and two successive frames

Coefficient-memory mapping tests are located in:

```text
tests/Test/NTTCoeffMem.hs
```

Ensure this module is imported and included in `tests/Main.hs`. Compilation alone does not guarantee that its examples were executed.

Run all tests:

```bash
stack test
```

Run only Montgomery tests:

```bash
stack test --test-arguments="--match Montgomery"
```

Run only the full 256-point transform tests:

```bash
stack test --test-arguments="--match 'full 256-point'"
```

Run tests under the outer NTT description:

```bash
stack test --test-arguments="--match Component.NTT"
```

Hspec matches the text in `describe` and `it`, not the Haskell module name. A result such as:

```text
0 examples, 0 failures
```

means compilation succeeded, but the selected filter did not match any test description.

## Benchmarking

Run either target inside `nix develop`. Each command builds the design, checks the simulated transform against `MLDSA.NTT`, generates Clash HDL, runs Yosys synthesis and performs OpenSTA timing analysis.

```bash
bench NTT
bench NTTAxis
```

For a faster check, run the stream tests and simulations without synthesis.

```bash
stack test --test-arguments="--match NTTAxis"
stack run ntt-cycles
stack run ntt-cycles -- --axis
```

At eight PEs and eight lanes, expect `NTT_CYCLES=250` for the vector top and `NTT_CYCLES=297` for the stream top.

[NTTCycles.hs](bench/NTTCycles.hs) uses the ramp polynomial from 0 through 255 and checks the result against the software reference.

- **NTT** measures `doneCycle - startCycle` with enable held high.
- **NTTAxis** measures `lastOutputCycle - firstInputCycle + 1` using accepted transfers. The source offers consecutive beats and the sink keeps ready high. The check includes the transfer count and output `TLAST`.

The benchmark reruns simulation even when HDL, synthesis or STA results are cached.

Stage durations in seconds measure host execution time. The latency counter runs only in simulation and adds no hardware.

## Software reference

`MLDSA.NTT` contains the software reference:

```haskell
ntt
  :: Integer
  -> Data.Vector.Vector Integer
  -> Data.Vector.Vector Integer
  -> Data.Vector.Vector Integer
```

Its arguments are:

```text
modulus
ordinary-domain zeta table
ordinary-domain input polynomial
```

Hardware tests use Montgomery-domain zetas for the DUT. The software reference continues to receive ordinary-domain zetas.

## Key-generation support

The key-generation work includes functions and operations for:

- Seed generation and expansion
- Matrix generation
- Uniform polynomial sampling
- Public-key polynomial construction
- Seed expansion and key-generation intermediate values
- Polynomial and NTT support used by key generation

Relevant modules include:

```text
MLDSA/KeyGen.hs
MLDSA/Polynomial.hs
MLDSA/Auxiliary.hs
MLDSA/NTT.hs
```

## Current limitations

- Signing and verification are not yet complete.
- The hardware currently implements the forward NTT datapath. Hardware inverse NTT support remains future work.
- The parallel top's wide `Vec 256` input and output interface creates large top-level registers and routing.
- The design waits for the pipeline to drain between stages rather than overlapping adjacent stages.
- The synchronous twiddle table is replicated to provide one simultaneous read per PE.
- The current standard-cell results are pre-layout and do not include clock-tree or routing effects.
- FPGA resource use and frequency must be measured with the target vendor tools.
- ASIC memory area and timing must be measured using the intended SRAM/ROM macros.

## Architecture summary

Compared with the earlier fully combinational implementation, the current design:

- Reuses `PECount` pipelined butterfly PEs across all eight NTT stages.
- Issues `PECount` butterfly operations per issue cycle.
- Stores coefficients in a conflict-free `1.5N` memory organization.
- Reads `PECount` twiddle factors synchronously per issue cycle.
- Aligns coefficient data, twiddle data, and write metadata through explicit pipeline delays.
- Supports parallel `start`/`done` control and AXI4-Stream framing.
- Reduces the critical path while avoiding full combinational expansion of all 1024 butterfly operations.

  


  


