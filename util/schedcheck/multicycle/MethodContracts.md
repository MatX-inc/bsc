# One method contract, several uses

A caller offers one method and its arguments per clock. It can hold a
request until ready or try something else. Only a grant changes the
logical state. The supplier can expose just this handshake, or the
designer can also ask for clocks. Both uses go through the same
[contract](MethodBody.lean), emitted methods and [bridge](MethodBridge.lean).

## Try it

Run here with Python 3.10 or newer, this branch's matching `bsc`,
`bluetcl` and `schedcheck`, Lean from [lean-toolchain](lean-toolchain)
including `leanchecker`, and Yosys. The first invocation compiles and
replays the shared proof library under `SCHEDCHECK_CACHE` or
`~/.cache/schedcheck`. Each output path must be new.

```sh
work=$(mktemp -d)
python3 -B method_contract.py --module meter --out "$work/default"
python3 -B method_contract.py --module meter --out "$work/later" \
    --publish 4 --latency 1 --ii 3 --pin peek.ii=1
python3 -B method_contract.py --module fixed --out "$work/fixed"
python3 -B method_contract.py --module fixed --out "$work/pinned" \
    --publish 2 --latency 1 --ii 3
python3 -B specialize.py --out "$work/exchange"
python3 -B specialize.py --out "$work/registered" \
    --age-a 3 --publish 2 --latency 1 --ii 3
```

The meter exposes `valid`, `peek` (the method selector), `amount` and
`ready`. It returns separate valid and data signals for each method.
The fixed counter and [Exchange](Family.md) use enable and ready pairs.
No caller needs a schedule, a cycle counter or a copy of the rows.

| Subject | Per-method implementation facts | What the checks establish |
|---|---|---|
| [Meter](methods/Bodies.bsv) | `peek` reads the count immediately. `add` returns the old count at +1 and updates it at +2. | The default gate lets reads repeat every cycle. After an add, either method must wait until +3. |
| [FixedCounter](methods/FixedCounter.v) | Its existing controller writes at +2, responds at +1 and fixes publication at +2. | The unmodified controller's ready equals the inferred ready for every history. Its single-method minimum II is 3. |
| [Exchange](family/Exchange.bsv) | A token moves twice. The chosen slot and output layout determine writeback and response delay. | Six bindings remain without pins for either seed. The selected implementation refines the emitted atomic transfer, including reset and the first grant. |
| [MkPair](MethodExamples.lean) | One unmodified compiler fixture with three methods. | All isolated intervals are 1. The mixed stream still has hazards. Delaying `total` can block a subsequent `copy` or `put`. |

For example, issue `add(5)` at clock 0 on the reset meter. The response
at clock 1 is 0. The count becomes 5 at writeback. Under the default
contract either method is ready at clock 3. With `add.publish=4`, another
`add` can still issue at clock 3 because its own publication is later.
An immediate `peek` would publish the new count before the operation
that produced it. The inferred guard therefore holds that read until
clock 4. This extra restriction follows from the two methods' local
facts and the chosen cut.

## What the clocks mean

Offsets count from acceptance. The register adapter orders issue,
writeback and publication in that order within a clock.

* **Publish +D** selects the logical observation cut. It must include
  all of the call's physical events and respect any immutable supplier
  cut. Without a pin, use the fixed cut if present, otherwise writeback.
* **Latency L** requires the response value and its validity pulse
  exactly L clocks after the grant. A value can be known before the
  publication cut. A provider needs the corresponding response path.
* **II K** requires every isolated offer stream of that method with
  successive gaps at least K to pass unchanged, including irregular gaps.
  A larger K weakens this guarantee. The gate may accept denser traffic.
  Mixed traffic still follows the rows. For Exchange measure the first
  gap from the internal priming clock.

The short options apply to `add`, `step` or `exchange`. The meter
and counter also accept repeated `--pin METHOD.FIELD=N` options.
A refusal returns status 1. The meter and counter report a checked
reason for each failing method. Exchange checks the whole binding
family and gives a subset-minimal conflict.

```sh
python3 -B method_contract.py --module meter --out "$work/early" --publish 1
python3 -B method_contract.py --module meter --out "$work/delay" --pin peek.latency=1
python3 -B method_contract.py --module meter --out "$work/both" --ii 2 --pin peek.latency=1
python3 -B method_contract.py --module fixed --out "$work/move" --publish 3
python3 -B method_contract.py --module fixed --out "$work/dense" --ii 2
python3 -B specialize.py --out "$work/conflict" --age-a 3 --ii 1
```

The fixed II 2 refusal names the shared register. At +2 the second issue
reads it before the first writeback in that clock.
[The interval witness](MethodInference.lean) proves that every refused
positive gap in this adapter has such a read and write in common.
For a refused positive II K on the meter or counter, the certificate
also checks the actual rows on two offers at clocks 0 and K.
[The service theorem](MethodClocks.lean) rules out any scheduler that
obeys these rows and promises to accept that workload unchanged, even
one with knowledge of future offers.

A refusal applies to this supplier or the enumerated family. An
unsupported body, compilation failure or failed RTL comparison gives
status 2 and does not establish impossibility.

## Follow a proof

1. **Extract the method.** [The adapter](RegisterAdapter.lean.in)
   enumerates the exported methods in the order emitted by
   `schedcheck`. It takes exactly `kR` entries from `keyT` for each
   method, preserving register identities. It proves agreement with
   both the `fpOk` trace coverage and a walk of the actual `P.body`
   for arbitrary child replies. No pair table is supplied.
2. **Discharge local obligations.** Each method must terminate on its
   supported inputs, depend only on its declared reads and change only
   its declared writes and private result. [RegisterBody](RegisterBody.lean)
   checks the continuations, including ignored write replies, and proves
   the interpreter equivalent to the emitted `modU.meth` relation.
   The adapter also checks that cleanup and the empty rule leave
   register state unchanged. These are module-wide obligations.
3. **Compose.** Issue reads a snapshot and captures the result and
   pending writes in private slots. Writeback updates the shared
   registers. [The horizon construction](lib/HorizonRows.lean)
   compares shared accesses, phase order and publication at every
   relevant lag. The driver imports the resulting rows directly into
   `RowGate.infer`. [MethodInference](MethodInference.lean) proves
   existence of an exact gate of depth at most the horizon. The inferred
   depth is minimal in this history model.
4. **Observe.** [MethodBridge](MethodBridge.lean) applies
   `rows_publish_atomically` to every granted prefix. Every cut agrees
   with a serial run on the result records of published calls. At drain
   the whole store agrees. [MethodResponse](MethodResponse.lean)
   proves the sampled reply remains stable and the response line has
   exactly the required values and bubbles. [MethodClocks](MethodClocks.lean)
   proves both directions of the interval check.
5. **Check the implementation.** [MethodTable](MethodTable.lean)
   proves each veto tap consults a prior grant of the right method and
   age. The executable pass proposes rows and a finite gate image.
   The kernel rechecks the exact constants in `Use.lean`. Yosys
   separately proves the actual RTL invariant after reset and through
   an arbitrary next step. The meter stores its operand until writeback.
   The fixed counter receives unrestricted requests, with the generated
   guard used only for comparison.

Look in `manifest.json` under `contract` for register indices, clocks,
minimum intervals, signed rows and veto taps. A lag is the right
acceptance cycle minus the left one. Bounds are inclusive and a null
bound is open-ended. Each triple `[d, x, y]` in `bans` means a grant
of method index x rules out y exactly d clocks later. The numerical
indices come from the emitted interface. The method proof, `Use.lean`
and replay log live beside the manifest for the meter and counter,
or in `proof/` for Exchange. A failed use has a checked rejection
instead of a ready circuit.

## Fixed implementations and limits

[MethodRigid](MethodRigid.lean) also handles a bounded native controller
that stalls more often. Check that every stream it accepts is legal for
the inferred rows. For every explicit II pin, check the reverse inclusion
from that workload into the native controller. The finite refinement
checker can exhibit a single call or a pair witnessing failure.
[MkPair's fixed example](MethodExamples.lean) can publish atomically
with two recovery clocks between grants, yet refuses II 1 despite a
footprint minimum of 1.

A foreign block needs an atomic specification, trustworthy effect and
timing evidence, and a proof or assumption that the physical block
implements them. A black box alone cannot supply that evidence. Here
the fixed RTL is available and checked. The automatic register adapter
covers total, straight-line emitted methods with register children, one
request per clock and no autonomous state-changing rules. Opaque data
operators retain the compiler proof's hypotheses. The concrete
bit-vector, reset and wiring comparisons are independent two-state
SAT checks. Extraction, the compiler and translation to SAT are outside
the Lean kernel.

Run `python3 -B test_method_contract.py --rtl -v` for the emitted examples,
including incorrect pins, rows and hardware. Changing `peek` to a constant
removes the read hazard. Giving it a data-dependent guard takes it outside
the adapter's supported fragment and fails certification. The standard
[replay](README.md#build-and-replay) includes MkPair, the generic
contract and the Exchange composition proofs.
