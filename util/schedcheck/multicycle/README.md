# Multicycle extension for schedcheck

**[Start with the annotation language](Language.md).** Run `python3 surface.py examples/Pipe.sched` to see which orders pass and which clause rejects an order. The [full language proposal](Annotations.md) and [resolved types](ModuleSchedule.hs) travel with the standalone project.

A compiler-generated schedcheck proof explains one physical tick at a time. This extension checks method calls across ticks and relates the resulting behavior to a scheduled circuit. A separate proof can then explain the circuit's publications as original atomic operations. The original schedcheck driver and its single-cycle theorem are unchanged.

Start with [the public API](SchedcheckMulticycle.lean), [the emitted-module example](GeneratedPair.lean) and [the overlapping pipeline](Overlap.lean). The two examples answer different questions.

## Build and replay

Run from `util/schedcheck/multicycle` with Lean 4.35.0 (including `leanchecker`), Python 3.10 or later, GNU Make and `sha256sum`. The examples use the [modular theory](../theory/modular/Modular.lean) and the [MkPair fixture](../../../testsuite/bsc.schedcheck/MkPair.lean.expected) from this checkout. You can run them without rebuilding the compiler.

```sh
python3 -B test_surface.py
python3 prepare.py --out multicycle-demo
make -C multicycle-demo -j4 check
```

Choose a new output directory each time. The prepared project is a standalone snapshot. The Makefile builds the imported Lean modules, audits the named claims and replays the compiled modules with `leanchecker`. Use `make build` to skip independent replay. `SOURCES.sha256` records the Lean sources and `SURFACE.sha256` records the reader and input schedules.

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
| Are a child's scheduled calls legal? | [PhaseSchedule](TimedCalls.lean), public rows and launch groups | `checkTimedCalls` is equivalent to native `Modular.Legal` on each tick of the supplied prefix. The supplier proves coverage of mandatory methods and phase keys. |
| Is the complete finite launch set legal if traffic stops? | [checkDrained](Drained.lean) | Checks through the first idle clock after all phases. The theorem covers every future tick, including required calls on idle clocks. For continuing traffic use the prefix API. |
| Do physical signals implement these groups? | `PhaseSchedule.Run`, a passing table and the generated `Modular.Built` theorem | The wires, states, readiness and assertions must match. One serial order per tick works for all skipped-value assignments and preserves the modeled task logs. |
| Do those same ticks implement the external machine? | [Binding.Refinement](ClockRefinement.lean) and [PhaseSchedule.refines](CheckedPrefix.lean) | Supply a local state relation, initialization and a serial-step proof. Every pulse and each successive state match, including a prefix with work pending. No atomic source is required for this judgment. |
| Can the implementation get stuck? | `Binding.Service` | Prove at least one physical response on every offer from related states, and establish the native premises for every response. A permitted refusal is itself an observable response. |
| Does one accepted operation appear once at its fixed publication time? | `transfer` or `checked_prefix` plus a [certified supplier](lib/Boundary.lean) | The accepted stream, early results and done pulses agree with the contract. At publication, the retained values agree with running the original rule on the delayed accepted stream. |

## Evidence and scope

**Generated module.** The tests use MkPair's own total, copy and put annotations. They accept an intervening call, reject coincident puts and distinguish opposite orders. The theorem `GeneratedPair.compiled` consumes the emitted `MkPair.built`. Its solver hypotheses, physical run and local refinement remain explicit premises. The tests alone establish call legality, without a claim that every placement is an atomic implementation of a particular source rule.

**Constructive implementation.** [RegisterMachine](RegisterMachine.lean) feeds the upstream register read through the circuit transition and drives the write bus with the next state. It proves progress and exact behavior using [schedcheck's real register semantics](RegisterTick.lean). `checked_schedule` accepts a qualified supplied schedule. `checked_target` handles successful construction in the [restricted design language](lib/Target.lean). Both give a physical witness for every offer stream and agreement for every run. The admission and source guard premises remain visible. The register holds abstract circuit state. Its representation is a reference implementation in Lean, with no claim about bit-level synthesis, physical layout or the internals of an opaque RAM.

**Overlap.** The first memory returns at +3 and completes at +4. A two-cycle dependent access can start at +3. The checked implementation accepts alternating banks every tick and publishes at +5, with an optional fixed padding parameter. It refuses adjacent requests to the same bank and rejects a false completion claim. The constructive fragment assumes one owner bundle per port per tick, a single clock, fixed placements, independent states in sibling subtrees and supplied traffic laws. The adapter permits richer private state under an explicit relation. General inference, in-flight reset cancellation and automatic recovery of original ownership from a .ba file remain outside this extension.
