# Hardcaml FPGA

`hardcaml_fpga` is an OCaml library for declaring FPGA images and out-of-context
synthesis targets. It supplies a static catalog and the CLI for a project-owned
executable. HDL libraries can stay independent of FPGA tooling; only the
executable that connects your circuits to these declarations needs
`hardcaml_fpga`.

## Build and install

Build with an OCaml switch that has compatible versions of Hardcaml, Dune,
Jane Rope, Spawn and Yojson. The library is tested with the OxCaml
`5.2.0+ox` switch:

```sh
opam exec --switch=5.2.0+ox -- dune build -p hardcaml_fpga
opam exec --switch=5.2.0+ox -- dune runtest
opam exec --switch=5.2.0+ox -- dune install hardcaml_fpga
```

Vivado is needed only for `synth`, `implement`, and `bitstream`. Its device
support must include your complete part name. The runner looks for `vivado`
on `PATH`; `HARDCAML_FPGA_VIVADO` can specify another executable name or an
absolute path. Runs also use `sha256sum` for input and checkpoint digests.

## Declare a project

For example, a Dune executable at `fpga/cli/fpga.exe` can use
`(libraries hardcaml_fpga my_designs)`, then call:

```ocaml
open Hardcaml_fpga

let part : Device.t = { part = "xc7a100tcsg324-1" }
let board : Board.t = { id = "arty-a7-100t"; device = part; directory = "fpga/arty" }
let ip : Ip.t = { id = "counter"; library = "my_designs.counter"; directory = "ip/counter" }

let image : Image.t =
  { id = "blink"
  ; board = board.id
  ; design = { top = "blink"; create = (fun ~scope -> My_designs.blink scope) }
  ; directory = board.directory
  ; constraints =
      { clocks = [ { port = "clk"; period_ns = 10. } ]
      ; xdc = [ "fpga/arty/blink.xdc" ]
      }
  ; uses = [ ip.id ]
  }

let () =
  Cli.main
    { executable = "fpga/cli/fpga.exe"
    ; ip = [ ip ]
    ; boards = [ board ]
    ; images = [ image ]
    ; synthesis = []
    }
```

An image ties a design to a board; the board provides its FPGA part.
`Synthesis.t` instead names a device directly and builds out of context.
`uses` links a target to catalog IP IDs; it does not control RTL hierarchy.
Each run gives the callback a fresh hierarchical `Hardcaml.Scope.t`. Register
child circuits in its database, for example through `Hardcaml.Hierarchy.In_scope`.
Return a circuit named exactly as the declaration's `top`.

`Clock.t` defines a primary clock on a scalar top-level input. Its period is in
nanoseconds. The runner reads generated clock constraints before the listed XDC
files. Put constraints for package pins, electrical standards, generated clocks,
I/O delays and clock exceptions in XDC; declare each primary clock in one place.
XDC paths are relative to the project root and must resolve to project files.
List each XDC in read order and keep it self-contained: the runner reads copies
from the attempt directory and hashes those exact bytes. Relative file loads
inside an XDC are outside the declared input set.

## Run from the project root

```sh
dune exec fpga/cli/fpga.exe -- catalog
dune exec fpga/cli/fpga.exe -- run image blink synth \
  --output _build/silver-fpga/blink-synth --profile performance
dune exec fpga/cli/fpga.exe -- run image blink implement \
  --output _build/silver-fpga/blink-impl --profile performance --resume _build/silver-fpga/blink-synth
dune exec fpga/cli/fpga.exe -- run image blink bitstream \
  --output _build/silver-fpga/blink-bit --profile performance --resume _build/silver-fpga/blink-impl
```

`catalog` writes version-1 JSON to stdout. It validates declaration syntax and
references without elaborating a circuit, reading constraint files, or launching
Vivado. Projects can save this output as `hardcaml-fpga-targets.json`. The
catalog lists the selectable profiles and maps each displayed step to its launch
endpoint.

Stages are cumulative, and each run starts from fresh RTL:

| Stage | Targets | Outputs |
| --- | --- | --- |
| `rtl` | Image, synthesis | Hierarchical Verilog, XDC snapshot, input manifest |
| `synth` | Image, synthesis | Synthesis checkpoint, utilization, hierarchy and timing reports |
| `implement` | Image | Optimization, placement and routing; routed checkpoint, timing, utilization and DRC |
| `bitstream` | Image | `design.bit` for devices supported by Vivado `write_bitstream` |

| Profile | Synthesis | Optimization / placement / routing |
| --- | --- | --- |
| `default` (when omitted) | `Default` | `Default` / `Default` / `Default` |
| `area` | `AreaOptimized_high` | `ExploreArea` / `Default` / `Default` |
| `performance` | `PerformanceOptimized` | `Explore` / `ExtraNetDelay_high` / `Explore` |

Profiles select Vivado directives, so results depend on the part and design.
OOC estimates apply the synthesis directive only.

Each attempt uses a new directory under `_build/silver-fpga/`. `--resume`
explicitly continues from a completed `synth` image into `implement` or
`bitstream`, or from a completed `implement` image into `bitstream`. It requires
the same image, part, top, profile/directives and Vivado build. The runner
regenerates the inputs, checks their digest against the parent's result, and
copies and hashes the checkpoint before Vivado opens it. An incompatible parent
fails the attempt; to start fresh, omit `--resume` and choose a new directory.
Older receipts remain readable but lack the checkpoint metadata needed to resume.

`progress.json` updates atomically while stages run and retains failure status.
Each completed stage includes elapsed milliseconds. Checkpoint-backed steps
show `reused`; continuing a routed checkpoint runs the evidence checks again.
The runner retains the tool version, Tcl script, combined tool log, checkpoint
files, and raw reports. Failed tools or invalid required artifacts leave no
`result.json`.

Successful results list artifact paths relative to the attempt directory.
`lut`, `ff`, and `dsp` are resource counts; `bram` is in block RAM tiles and may
be fractional. `wns_ns`/`tns_ns` and `whs_ns`/`ths_ns` are setup and hold slack
from the final design timing summary. Routed DRC counts include critical
warnings in `drc_warnings`. `evidence.json` gives up to 100 clocks, 20 setup and
20 hold paths, and 100 hierarchy rows. Unavailable measurements are omitted.
Each clock has a name and constrained `period_ns`. Optional `kind` comes from
Vivado (`primary`, `generated`, `virtual`, or `unknown`). `source` is the primary
clock's source pin/port list, or the generated clock's Vivado `SOURCE` (the
reference pin/port); `master` names the generated clock's master. Per-clock
`wns_ns` and `whs_ns` are the worst setup and hold slacks in the final report's
Intra Clock Table, excluding inter-clock checks and other path groups. Path
samples can include `from_clock` and `to_clock`, the clocks of the sampled
startpoint and endpoint.
Negative slack and DRC findings remain visible after successful tool execution;
the run result does not convey design acceptance. No command programs a board.

## Smoke tests

`dune runtest` covers catalog validation, hierarchical elaboration, clock
constraints, live progress, accepted and rejected checkpoint continuations,
artifact validation, and report extraction using a scripted Vivado substitute.
With Vivado installed, the same fixture can
exercise real out-of-context synthesis and a complete Arty A7-100T image build:

```sh
dune exec test/smoke.exe -- run synthesis counter synth --output _build/silver-fpga/smoke-ooc
dune exec test/smoke.exe -- run image blink bitstream --output _build/silver-fpga/smoke-bitstream
```
