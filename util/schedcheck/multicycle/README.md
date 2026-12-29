# Multicycle extension for schedcheck

**[Start with an emitted method contract](MethodContracts.md).** Generate rows from register methods, infer a ready signal, check optional publication, latency and II promises, and compare the result with a fixed implementation. [Exchange](Family.md) uses this path to select and verify a scheduling family.

**[Explore the annotation language](Language.md).** Run `python3 surface.py examples/Pipe.sched` to see which orders pass and which clause rejects an order. The [full language proposal](Annotations.md) and [resolved types](ModuleSchedule.hs) travel with the standalone project.

A compiler-generated schedcheck proof explains one physical tick at a time. This extension checks method calls across ticks and relates the resulting behavior to a scheduled circuit. A separate proof can then explain the circuit's publications as original atomic operations. The original schedcheck driver and its single-cycle theorem are unchanged.

Read [what the scheduler can choose](Scheduling.md) for executable searches and an end-to-end proof of [Pipe](RowSystem.lean). See [the public API](SchedcheckMulticycle.lean), [the emitted-module example](GeneratedPair.lean) and [the overlapping memory pipeline](Overlap.lean) for other uses of the same framework.

## Build and replay

Run from `util/schedcheck/multicycle` with Lean 4.35.0 (including `leanchecker`), Python 3.10 or later, GNU Make and `sha256sum`. The examples use the [modular theory](../theory/modular/Modular.lean) and the [MkPair fixture](../../../testsuite/bsc.schedcheck/MkPair.lean.expected) from this checkout. You can run them without rebuilding the compiler.

```sh
python3 -B test_surface.py
python3 prepare.py --out multicycle-demo
make -C multicycle-demo -j4 check
```

Choose a new output directory each time. The prepared project is a standalone snapshot. The Makefile builds the imported Lean modules, audits the named claims and replays the compiled modules with `leanchecker`. The default review also checks that selected proof bodies transitively use the expected theorems, including the path from `RowSystem.pipe` to `rows_publish_atomically`. Use `make build` to skip independent replay. `SOURCES.sha256` records the Lean sources and `SURFACE.sha256` records the reader and input schedules.

For an isolated clean replay run `python3 verify.py --receipt multicycle-check.json`. Use a new report filename. This command compares the full module set with the kernel replay log and verifies the source hashes after the run.

## Use another generated module

Use `--schedule examples/Pipe.sched` to check one public schedule and its order examples. Repeat the flag for more schedules. With `--proof`, the client imports the generated contract modules too. The default regression also checks that the named [Pair](examples/Pair.sched) rows agree with MkPair's actual pair table and proves the tight +3 handoff in [SurfaceChecks](SurfaceChecks.lean).

Generate the ordinary modular obligation with a matching version of schedcheck. Supply the resulting file and a Lean client. The client imports the emitted module and `SchedcheckMulticycle`. For a split module, pass each dependency with its own `--generated`. Use one ordinary Lean module name per filename and one import per line.

```sh
schedcheck -o MyChild.lean mkMyChild.ba
python3 prepare.py --out my-proof \
  --generated MyChild.lean --proof MySchedule.lean --claim MySchedule.correct
make -C my-proof -j4 check
```

To try the client path using the bundled example, use `multicycle-demo/MkPair.lean` as the generated file, `GeneratedPair.lean` as the proof and `Schedcheck.Multicycle.GeneratedPair.compiled` as the claim. The preparer requires the imports. The audit requires a theorem defined by the client and checks its transitive axioms. Read the theorem statement and its hypotheses to see what the client proves. An import check alone cannot establish that a theorem says something useful about a particular circuit. Lean source is executable code. Use trusted inputs. This driver consumes Lean output and has no new bsc flag.

## What to supply

| Question | Interface | Result |
|---|---|---|
| Can a supplier support a ready-only client or pinned clocks? | [Method contracts](MethodContracts.md) | Extract each emitted body, infer a gate, prove publication and responses or explain a failed pin. |
| Can two instances of one FIFO family meet a caller's service and path requirements? | [Two-pass specialization](Family.md) | Discover calls with Bluetcl, infer coherent per-instance choices, build the selected Bluespec and check its RTL or explain a finite conflict. |
| Which issue and publication clocks are forced? | [TimingProgram](TimingInference.lean) and the [publication solver](lib/PublicationSolver.lean) | Check candidate placements against native traffic and order requirements, derive a least publication vector for each, and test which clocks can vary. [Run the MkPair inference pass](Scheduling.md#run-the-inference-pass). |
| How often can one method start? | [Initiation](lib/Initiation.lean), [PeriodicInitiation](lib/PeriodicInitiation.lean) and [NativeInitiation](NativeInitiation.lean) | Infer the least positive state spacing, explain shorter failures and choose the fastest placement that also meets native and resource constraints. [Run the II search](Scheduling.md#infer-the-minimum-initiation-interval). |
| Can timed accesses determine the whole row table? | [Horizon](lib/Horizon.lean), [HorizonInventory](lib/HorizonInventory.lean) and [HorizonRows](lib/HorizonRows.lean) | Bound fixed event and publication offsets, sample all signed lags in the window and derive the two tails. [Print the generated Acc and MkPair rows](Scheduling.md#print-the-generated-rows). |
| Can these owners be ordered? | [RowOrder](lib/RowOrder.lean) and [inferOrder](NamedCalls.lean) | Find a passing permutation, test which comparisons are forced, or find a common order across observations the scheduler cannot distinguish. |
| Can these rows be enforced with a finite window of grants? | [RowGate](lib/RowGate.lean) | Infer the least history depth for a fixed guard valuation and one chronological owner per clock, or prove that no such window suffices. |
| Where can two private stages launch? | [SerialRecipe](lib/SerialRecipe.lean) | Fill missing offsets subject to exact requirements and gap bounds, or check an externally selected layout. |
| Which launches can share a resource? | [Reservation](lib/Reservation.lean), [ReservationRows](lib/ReservationRows.lean) and [Periodic](lib/Periodic.lean) | Reserve every use of a grant, project resource conflicts into public rows, or infer all layouts that sustain a periodic batch. |
| Why do the rows imply atomic source values? | [RowFootprintBridge](RowFootprintBridge.lean) and [RowRefinement](RowRefinement.lean) | Combine footprint coverage, a checked placement, physical execution and an isolated source-step proof to explain a due result even with younger work in flight. |
| Are a child's scheduled calls legal? | [PhaseSchedule](TimedCalls.lean), public rows and launch groups | `checkTimedCalls` is equivalent to native `Modular.Legal` on each tick of the supplied prefix. The supplier proves coverage of mandatory methods and phase keys. |
| Is the complete finite launch set legal if traffic stops? | [checkDrained](Drained.lean) | Checks through the first idle clock after all phases. The theorem covers every future tick, including required calls on idle clocks. For continuing traffic use the prefix API. |
| Do physical signals implement these groups? | `PhaseSchedule.Run`, a passing table and the generated `Modular.Built` theorem | The wires, states, readiness and assertions must match. One serial order per tick works for all skipped-value assignments and preserves the modeled task logs. |
| Do those same ticks implement the external machine? | [Binding.Refinement](ClockRefinement.lean) and [PhaseSchedule.refines](CheckedPrefix.lean) | Supply a local state relation, initialization and a serial-step proof. Every pulse and each successive state match, including a prefix with work pending. No atomic source is required for this judgment. |
| Can the implementation get stuck? | `Binding.Service` | Prove at least one physical response on every offer from related states, and establish the native premises for every response. A permitted refusal is itself an observable response. |
| Does one accepted operation appear once at its fixed publication time? | `transfer` or `checked_prefix` plus a [certified supplier](lib/Boundary.lean) | The accepted stream, early results and done pulses agree with the contract. At publication, the retained values agree with running the original rule on the delayed accepted stream. |

## Where footprints come from for bsc output

`bsc -elab` writes the module's `.ba` file. [schedcheck](../../../src/comp/schedcheck.hs)
reads it, [extracts the design](../../../src/comp/Lean/Sched/Extract.hs) and
[analyzes call sites](../../../src/comp/Lean/Sched/Sites.hs). The
[certificate emitter](../../../src/comp/Lean/Sched/Emit/Cert.hs) projects each
rule or method's sites to a list of child instance and method pairs, `fp`.
Its proof `fpOk` discharges [`Modular.CertB.fp_ok`](../theory/modular/Modular.lean).
Every actual call in the step's trace uses a port on that list.

[`GeneratedPair.calls_in_footprint`](GeneratedPair.lean) uses the
[generated MkPair proof](../../../testsuite/bsc.schedcheck/MkPair.lean.expected)
to identify the register ports. [InferPair](InferPair.lean) checks the emitted method bodies
against those sites and proves locality for register operations.
[PairTiming](PairTiming.lean) infers the delayed write and the publication
clocks from client-supplied operation bodies, placement choices and order
requirements. [PairFootprints](PairFootprints.lean) and
[PairInferred](PairInferred.lean) run the selected clocks through the
emitted circuit and atomicity bridge. The [scheduler guide](Scheduling.md#infer-issue-and-publication-clocks)
shows why the same rows can force an issue time while leaving the
completion time open.

[MethodExamples](MethodExamples.lean) treats each exported MkPair
method as one request. Each has isolated II 1, although a `put` can
stall a following `total`. [PairInitiation](PairInitiation.lean)
instead studies an outer operation that calls `total` at issue and
`put` at `+k`. Repeating that operation needs `k + 1` clocks because
the next `total` must observe the preceding `put`.
[InitiationChecks.circuit](InitiationChecks.lean) connects the fastest
choice with a shared issue port to the generated circuit, the live
reservation arbiter and atomic publication for every finite prefix.

## Evidence and scope

**Method rows.** [MethodRows](lib/MethodRows.lean) projects the canonical
occurrence table to methods and signed lags. [AccRows](AccRows.lean)
recovers the entire table from 12 probes. The generated eight rows
equal [Acc](examples/Acc.sched) with the supplier's reset grouping
rule. The generator checks both that policy and chronological order
alone.

**Shared.** [SharedSchedule](SharedSchedule.lean) proves that the [public rows](examples/Shared.sched) check precisely the scaler capacity on chronological traffic with one owner per call. Repeating one step and one direct call every two clocks works. Repeating every three clocks fails at +5 latency. [One extra clock](Scheduling.md#share-a-scaler) permits two layouts at interval three.

[SharedArbiter](SharedArbiter.lean) shows why service within two available slots requires history and proves that one priority bit suffices. [SharedScale](SharedScale.lean) builds a register machine with one scaler and a delayed method tag. Every run agrees with the public grants and atomic publications. [The scheduler guide](Scheduling.md#how-much-arbitration-state-is-necessary) shows the surviving policies and a ten-clock run.

**Pipe.** [RowAccumulator](RowAccumulator.lean) derives a certified child from [footprint coverage](RowFootprintExamples.lean) and a forwarding circuit. [RowPipeline](RowPipeline.lean) installs it with a private scaler. [RowAdmission](RowAdmission.lean) infers a four-clock grant history from the public rows. [RowSystem](RowSystem.lean) composes them for one optional request per clock. Every physical run agrees with a source that executes steps at +5 and clears immediately, including a step result and clear acknowledgment on the same clock.

[PipeRows](PipeRows.lean) expands the parent rows into the two child
contracts. [PipeFootprints](PipeFootprints.lean) checks the shared handoff
and publication order with `enclose_two_children_rows_cover`. For every
[accepted prefix](PipePrefix.lean), `RowSystem.result_at` equates the
stored result at publication with the machine's output pulse.

**Generated module.** [PairFootprints.publishes](PairAtomic.lean)
uses the inferred rows and the physical-block bridge. For checked
placements with native publication, all published results agree at
each cut and the complete stores agree at drain. [PairExample](PairExample.lean)
exhibits a clock-legal overlap at +1 that disagrees with both serial
orders. The generated forward order passes exactly at spacings of
three or more clocks. [PairNative](PairNative.lean) builds the
hardware run from `MkPair.comb` and the register model.
`PairFootprints.Example.verified_circuit` applies the emitted
`MkPair.built` and the row bridge to the six-clock +3 example.
Relating these operations to an independently specified source machine
still requires the local refinement in `GeneratedPair.compiled`.

**Constructive implementation.** [RegisterMachine](RegisterMachine.lean) feeds the upstream register read through the circuit transition and drives the write bus with the next state. It proves progress and exact behavior using [schedcheck's real register semantics](RegisterTick.lean). `checked_schedule` accepts a qualified supplied schedule. `checked_target` handles successful construction in the [restricted design language](lib/Target.lean). Both give a physical witness for every offer stream and agreement for every run. The admission and source guard premises remain visible. The register holds abstract circuit state. Its representation is a reference implementation in Lean, with no claim about bit-level synthesis, physical layout or the internals of an opaque RAM.

**Overlap.** The first memory returns at +3 and completes at +4. A two-cycle dependent access can start at +3. The checked implementation accepts alternating banks every tick and publishes at +5, with an optional fixed padding parameter. It refuses adjacent requests to the same bank and rejects a false completion claim. The constructive fragment assumes one owner bundle per port per tick, a single clock, fixed placements, independent states in sibling subtrees and supplied traffic laws. The adapter permits richer private state under an explicit relation. General inference, in-flight reset cancellation and automatic recovery of original ownership from a .ba file remain outside this extension.
