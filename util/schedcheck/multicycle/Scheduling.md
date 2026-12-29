# What can the scheduler choose?

The [Pipe contract](examples/Pipe.sched) allows a new step on every clock and
puts its final answer and publication at +5. A clear completes immediately.
If a step starts at clock 0, a clear at 4 conflicts. A clear at 5 can share
the publication clock provided the step publishes first.

`RowSystem.build` constructs a register machine for this example.
`RowSystem.pipe` proves the construction succeeds. Fix the
input alphabet and scale factor once. For **every** offer stream, a stream
of output pins has a physical run if and only if it is the stream produced
by the atomic publication model. This gives both existence and agreement
for every run. No successful schedule, supplier correctness proof or
physical run is assumed from the caller.

## Which choices survive the requirements?

| Given | Inferred | Still a choice |
|---|---|---|
| Operation bodies, candidate issue clocks, required orders and optional publication bounds | All feasible placements and each one's earliest publication vector | Placement priority and any unobserved delay that preserves the requirements |
| One method, timed shared accesses and a fixed placement | Least positive gap for forward publication and the pairs blocking a shorter gap | Grouping, reordering or a different placement |
| Candidate placements, allowed arguments and capacity-one bindings | Fastest periodic stream satisfying native, state and reservation constraints | Priority between tied solutions and the bindings to consider |
| A finite inventory, event footprints, times and joint order | Direct bans at each observed method pair and signed lag | Which guards or phases to expose, and how to justify other lags |
| Source owners, live calls, clocks, applicable rows and required precedences | A legal owner permutation, or failure for that inventory | Priority between owners that can legally go either way |
| Two private fixed-latency children, optional exact offsets and bounds on the gap | The earliest feasible layout, or failure in this family | Later layouts that pass the same checker |
| A batch, exact repeat interval, fixed resource binding and target timing | All feasible launch pairs, accounting for overlaps across iterations | Placement among the solutions, or a different binding to check |
| Fixed uses on unit-capacity resources and an ordered list of offers | The first feasible grants and all outstanding reservations | Priority, retry policy and any stronger service requirement |
| Two direct clients, optional initial priority and a bound of two available slots | All qualifying fixed or rotating policies and their register-machine implementations | Either initial priority unless pinned |
| One offer per clock, chronological owners, fixed guard values, exact acceptance of legal streams | A gate and the least sufficient window of previous grants, if one exists | State encoding and sharing of comparisons |
| A public contract and an implementation | Agreement requires evidence for traffic, data, timing and publication | Private storage, forwarding, and representation that preserve the evidence |

### Choose the clocks

Let `x` and `y` be the launch offsets for [Acc.mac](examples/Acc.sched)
and [Scale.apply](examples/Scale.sched). The accumulator result arrives
at +3 and its writeback occurs at +4. The scaler takes two clocks. For a
common result and publication offset `d`, `RowPipeline.offsets` gives
the complete test on nonnegative offsets.

```
x + 3 ≤ y        y + 2 ≤ d
```

| Requirement | All possible (x, y) |
|---|---|
| d = 4 | None |
| d = 5 | (0, 3) |
| d = 6 | (0, 3), (0, 4), (1, 4) |
| d = 6, at least one register between stages | (0, 4) |
| d = 6, y = 4, no interstage register | (1, 4) |

The last case requires reasoning backward from the consumer. In general
`SerialRecipe.infer` propagates a maximum gap backward, then schedules
forward and runs `SerialRecipe.check`. Its result is no later in any
coordinate than any other solution. A zero gap needs a directed path in
the same clock. A nonzero gap needs retention of the right invocation's
value. The circuit here supplies that storage.

The public timing is a separate obligation. For the step-only design
`RowPipeline.synthesized_iff` characterizes exact targets by
`5 ≤ result ≤ publish`. A +6 variant changes the interface. Even when
the child allows `mac@0` followed by `clear@5`, an enclosing step that
publishes at +6 would be overtaken. `RowPipeline.with_clear_iff` checks
both conditions. Requiring a separate clear at +5 forces both launches,
the result and publication to be `(0, 3, 5, 5)`.

### Choose an order with the information available

`inferOrder` groups occurrences by their original owner and returns a
permutation of the group indices. A required edge is strict. A preference
only breaks ties. `RowOrder.infer` translates the active restrictions to
edges, repeatedly takes the first ready owner, then checks the result
with the original occurrence checker. A forbidden joint owner cannot be
repaired by reordering. A valid preference is preserved.

First establish feasibility. For two distinct owners present in the
inventory, try adding each orientation as a required edge. If both
succeed, retain both witnesses as alternatives. If one fails, the other
is forced, including by transitive paths (`can_precede_iff`, `forced_iff`).
For example, two independent reads can swap. A read and write of the
example register at the same clock must put the read first.

A scheduler must commit using information available at the decision.
When several samples look identical at that point, `RowOrder.common`
finds one order that passes every sample in the supplied finite class.
Opposite directions in hidden modes can each be feasible while the common
search fails. The supplier must justify coverage of the modes. It can
resolve private choices locally before exporting the public restrictions.
`common_order_atomicity` applies the chosen order to any actual member
with the supplier's realization and footprint evidence.

### Decide what to accept

`RowGate.infer` specializes the rows for rank zero, one distinct owner per
clock, chronological order and a fixed guard valuation. A forward order
at positive lag already holds. A demand for the opposite order blocks
the pair. For negative lag the method roles reverse. The largest positive
blocked age determines the window. A pair at that age surrounded by idle
ticks proves that a shorter window would forget too much.

The gate accepts exactly the streams whose every finite prefix passes
the original row checker. Its selector checks a new offer against earlier
**grants**, recording a bubble on refusal. For Pipe this needs four ticks
of history. It grants every step and grants an offered clear exactly when
no step was granted in the preceding four ticks. The client must retry a
refused clear. There is no queue or fairness promise.

Depth counts ticks. The number of storage bits depends on the encoding.
A countdown since the last step
could replace the four history slots after proving equivalent behavior.
An unbounded exclusion such as “once A occurs, never grant B” has no
exact fixed window. A persistent flag could implement it. Failure of
this inference procedure is specific to the window model.

## Where footprints come from for bsc output

Start with the **child ports**. `bsc -elab` writes a `.ba` file.
`schedcheck` reads the elaborated package and schedule. `Lean.Sched.Extract`
reconstructs value-use conditions with `buildUseMaps`. `Lean.Sched.Sites`
analyzes the conditional calls. For each public method or internal rule,
`Lean.Sched.Emit.Cert` projects the sites to pairs of child instance and
method. The generated Lean definition `fp` lists ports the step may call.
`fpOk` proves that every call in its actual `trS` trace is on that list.
A guard can suppress a listed call. The projection drops the condition,
argument and return value.

The regression uses the emitted `MkPair` module unchanged.
[GeneratedPair.emitted](GeneratedPair.lean) reads the first `kR`
entries of each `keyT` row. `emitted_eq` proves equality with `fp`,
including the empty internal rule. `calls_in_footprint` applies
`fpOk` to every trace.

| Public method | Register read ports | Register write ports |
|---|---|---|
| `total` | 0 and 1 | none |
| `copy` | 0 | 1 |
| `put` | none | 0 |

To use **state footprints** in the atomicity proof, the supplier also
needs the implementation of each port and the chosen placement.

1. Assign keys to the state touched by each event. A register's read
   and write ports refer to the same cell. Distinct memories may be
   independent. For two possibly aliasing addresses, keep a common key
   until there is evidence they differ. A child can supply its own
   checked summary when its internals are hidden.
2. Include any state that can affect readiness, guards or written
   values in the reads. Include updated cells, private handoffs,
   capacity slots and observable records in the writes as appropriate.
   Prove `ProtectedCut.Local` for the event step. Untouched keys keep
   their values. Agreement on reads determines success and the values
   written on success.
3. Connect live events to their original calls and owners, give each
   event a cycle and phase, and prove the inventory, internal order,
   deadlines and publication obligations. The scheduler can choose
   offsets and storage subject to those proofs.

For [Acc](examples/Acc.sched), `accR` and `accW` describe the forwarded
sum, saved per-call value and writeback. In [Pipe](examples/Pipe.sched)
the scaler reads that same saved key at +3 and writes a result record
and a launch slot. These are explicit supplier models. The current
`.ba` path supplies the port certificate. It does not automatically
recover the original multicycle grouping or the timed store model.

### Infer issue and publication clocks

**Publication can be derived for a fixed placement.** Keep the
publication time in the contract whenever a caller observes it.
For an unspecified cut the scheduler can compute the earliest feasible
one. [TimingProgram.placement_iff](TimingInference.lean) proves that
keeping only this solution for each placement loses no feasible
placement.

Consider the outer operations in [GeneratedPair.program](GeneratedPair.lean).
Both start at their acceptance clock. The client groups `total` and
`put` into a delayed operation and `copy` and `put` into an immediate
one. The client supplies the arguments and the site phases (read 0,
write 1). The default publication phase follows all sites, here phase 2.
The emitted child supplies the register accesses and native schedule.
The same site list drives both the circuit and the row generator.

Let `p` be the delayed publication offset and let the immediate
operation publish at acceptance. [PairTiming](PairTiming.lean)
proves the following constraints for every nonnegative launch lag `d`.

* The delayed write has to finish by publication, so `k ≤ p`.
* Two delayed calls can run in forward order exactly when `k < d`.
  The first write must precede the second read. Their publication
  offsets cancel.
* A delayed call followed by an immediate call also needs `p ≤ d`.
  Equal publication clocks are legal. Equal write clocks collide.

At `d = 3`, a single allowed forward launch leaves nine pairs `(k,p)`.
Requiring delayed calls to allow forward order at +3 and forbid it at
+2 forces `k = 2`. Both `p = 2` and `p = 3` work. Requiring **all ten**
rows in [PairPlan](examples/PairPlan.sched) leaves exactly those same
two answers. `recovered` proves this without imposing a search limit on
`p`. `regenerated` checks that each answer independently generates
those ten rows. The default picks +2. If a caller specifies +3, the
pass respects that clock. Specifying +1 makes the contract impossible.

The executable search tries write offsets 0, 1 and 2. The allowed
self order at +3 already implies `k < 3`. `write_clock` proves that
the two self decisions force +2 even with both cuts open.
`resize` shows that widening the implementation span without moving a
call preserves both timing and native legality. `complete` proves the
two answers above are exhaustive for this operation template across
**every** implementation span. Shorter spans that omit +2 are infeasible.

With **both** publications open, `all_delays` exhibits infinitely many
solutions. A common delay leaves every mask unchanged
(`Placement.delay_mask`). `same_wires` in [PairInferred](PairInferred.lean)
shows why a completion promise still matters. With the same physical run
and the same rows, the delayed owner is visible after clock 2 under the
+2 contract and still pending under +3. A retained value, an observed
done pulse or the obligation to publish several calls together needs
its own timing evidence. A joint-order bit only checks the event order.

#### Run the inference pass

In the default prepared project after `make build`, the triples below
give the delayed write, delayed publication and immediate publication.

```sh
LEAN_PATH="$PWD/build" lean --stdin <<'LEAN'
import PairInferred
open Schedcheck.Multicycle.PairTiming
#eval choices (forward 3) 3
#eval choices rowSpec 3
#eval inferred floating 3
#eval inferred (contract 3) 3
#eval inferred (contract 1) 3
#eval inferred (spacing 2) 2
#eval g.forcedPlacement? candidates (spacing 3) (traffic 3) Fin.val
#eval g.forcedPublication? candidates (spacing 3) (traffic 3) true
def calls (d : Nat) :=
  (g.select candidates (spacing d) (traffic d)).map fun s =>
    (List.range (d+1)).map fun t =>
      (((g.schedule s.1).groupsAt (Schedcheck.Multicycle.GeneratedPair.two d) t).flatten.map
        fun c => (c.1.val,c.2))
#eval calls 3
#eval calls 2
LEAN
```

`choices` lists alternatives up to the displayed spacing. `inferred`
has no publication search limit. For the open table, the pinned +3
contract, the impossible +1 contract, and the faster spacing it prints
`[(2,2,0)]`, `[(2,3,0)]`, `[]` and `[(1,1,0)]` respectively.
The forced-clock queries give `some 2` and `none`. They consider all
solutions, including later cuts. Check feasibility first, since an
impossible request also has no forced clock.

The last two expressions print the issued method numbers and arguments.
In the emitted interface 0 is `total`, 1 is `copy` and 2 is `put`.

| First forward spacing | Clock 0 | Clock 1 | Clock 2 | Clock 3 |
|---|---|---|---|---|
| +3 | `total` | idle | `put(false)` | `copy`, `put(true)` |
| +2 | `total` | `put(false)` | `copy`, `put(true)` | idle |

Both schedules have the same input arguments. The second schedule
moves the first write and accepts the next operation one clock earlier.

#### What the solver checks

1. Enumerate the supplied placements. For each traffic scenario,
   `checkDrained` checks native legality at every tick and through the
   idle tail. These checks cover the supplied scenarios. A new stream
   needs its own native legality proof.
2. For each operation start at the latest event and any required
   release time. An event after the publication phase carries into
   the next cycle. With no other constraints this is the answer
   (`Placement.unconstrained`).
3. A request fixes one joint, forward or reverse decision at a signed
   lag. A full table fixes all of them. The [inverse horizon
   theorem](lib/PublicationHorizon.lean) checks one lag beyond the
   outermost event and finite row endpoint on each side, plus the
   limiting masks. Past those events the only remaining comparison is
   between publication times. It varies monotonically with lag, so
   agreement at the boundary and the limit gives the entire tail.
   Generating rows for a *known* schedule still uses the maximum of
   its event and publication clocks.
4. When an order bit depends on publication, it imposes a signed
   minimum separation between two cuts. [PublicationSolver](lib/PublicationSolver.lean)
   propagates those bounds and rechecks the original decisions and
   deadlines. [ClockBounds](lib/ClockBounds.lean) proves that one
   relaxation round per method suffices. For example, if A cannot
   publish before +3 and must publish before or with B accepted one
   clock later, B may have to publish at +2 even with all its events
   at +0. [TimingChecks](TimingChecks.lean) also covers phase ties,
   negative lags, missed deadlines and inconsistent cycles.
5. `infer` returns the componentwise least vector for each feasible
   placement. `select` takes the first in the caller's priority order.
   An empty result rules out all supplied candidates under the stated
   requirements. The selector makes no claim about omitted placements,
   new operation bodies or alternate resource bindings.

### Infer the minimum initiation interval

For repeated calls of **one method**, give each call a separate owner
in acceptance order. The initiation interval (II) is a positive number
of clocks between starts. For fixed event offsets,
[`Pattern.minII`](lib/Initiation.lean) computes the exact lower bound
imposed by the shared state. Take each interfering pair of sites
`a` in the earlier call and `b` in the later one. The first event
must be strictly earlier, including phase order within a clock.

```text
carry(a,b) = 0 if phase(a) < phase(b), otherwise 1
gap(a,b)   = max(0, cycle(a) + carry(a,b) - cycle(b))
minII      = max({1} ∪ {gap(a,b) for each interfering pair})
```

The two calls have the same publication offset, so it cancels.
No lag enumeration or publication deadline is needed.
`minII_iff` proves equivalence to the forward test at positive lags.
`minII_stream` covers all pairs in the infinite periodic stream.
`check_minII_iff` proves the generated row check accepts precisely
the histories meeting the bound, even with irregular gaps or idle slots.
`blockers` lists the site pairs that would fail at a proposed spacing.

* In [Acc](RowAccumulator.lean), a mac updates the forwarded state at
  acceptance. Writeback at +4 touches a different shared cell. The
  inferred II of 1 proves the public rows pass for every mac stream.
* In [MkPair](PairInitiation.lean), a delayed `put` at +2 must precede
  the next `total` at +0. They use phases 1 and 0, so a gap of 2
  puts them in the wrong order. The II is 3 whether the operation
  publishes at +2 or +3. The immediate operation has II 1.

#### Choose a period and a placement

`TimingProgram.fastestStream?` returns a solution and its least period
over the supplied placements. It keeps the earliest publication vector
per placement and uses candidate order for ties. `fastestStream_spec`
compares with **all** feasible cuts. `fastestStream_none` characterizes
failure. The additional inputs determine what the guarantee covers.

* Supply capacity-one uses relative to each child issue.
  [`reservations`](InitiationInference.lean) adds the selected issue
  clocks. [`minIIWith?`](lib/PeriodicInitiation.lean) starts at the
  state bound and tests distinct phases modulo each period. A duplicate
  slot within one call rules out every period. Otherwise a period past
  the last use always works. The proof covers grants by the live arbiter
  at every tick. Uses at +0 and +6 collide at period 2 **three**
  initiations apart.
* Supply the possible arguments for the repeated method.
  [`legalGrid_iff`](NativeInitiation.lean) checks idle, each call and
  every pair that could overlap within the implementation span. A
  rejected gap rules out every period dividing that gap. Native order
  and grouping are pairwise, and idle legality checks mandatory enables.
  This covers every finite sequence on that grid, including skipped
  launches and the idle tail. An empty alphabet tests idle only.
  Two reads of a shared argument wire at +0 and +3 illustrate the
  distinction. With one argument the minimum is 1. With two possible
  arguments it is 2, and period 3 still fails.

Use `checkStream` to test an exact period for a fixed placement.
`fastest?` checks native legality only on the extra traffic scenarios
and is useful when another proof covers repeated calls. The extra
scenarios in both searches are independent native checks. The II
guarantee concerns the selected method alone. Mixed traffic, a different
binding or an unlisted argument needs its own justification.

Run this in the default prepared project after `make build`.

```sh
LEAN_PATH="$PWD/build" lean --stdin <<'LEAN'
import InitiationChecks
open Schedcheck.Multicycle Schedcheck.Multicycle.PairTiming
#eval (RowFootprintExamples.AccHorizon.pattern true).minII .m_mac
#eval g.minII 2 true
#eval (g.pattern (choose 2 3)).blockers true 2
#eval (g.fastestStream? candidates.reverse (forward 3) (traffic 3) true
  [false,true] InitiationChecks.onePort).map fun (s,d) => (clocks s,d)
LEAN
```

The first three answers are `1`, `3` and `[(true, false)]`, the write
and next read. The last is `some ((1, 1, 0), 2)`. Sharing one issue
port between `total` and `put` excludes a write at acceptance.
The optimizer chooses a write and publication at +1 with II 2.
[`InitiationChecks.circuit`](InitiationChecks.lean) proves that choice
runs on the emitted circuit for every prefix length, with each result
explained at its own publication cut and matching final registers.

### Run the emitted MkPair methods through the bridge

[InferPair](InferPair.lean) pairs each register's read and write ports
with the same state key. `program_accesses` walks the monadic method
body in `MkPair.P`. For every argument, skipped value and sequence of
child replies, it finds exactly the accesses decoded from the table.
The internal rule has no sites. A conditional program in another
module might have different accesses on different paths.

`Valid` checks the read and write obligations at each program step.
A register read must have a known value. A write must be in the
declared write set and its unspecified return must be ignored. At
return, all advertised writes must have known final values.
`inferred_local` derives locality. `method_iff` connects this execution
to the actual `MkPair.modU.meth` relation on the two registers.

[PairFootprints](PairFootprints.lean) takes the selected timing.
`Timing.ofFits` derives the event deadlines from the inference proof.
Each site has a private result record. `scheduled` proves that the
timed event list gives the scheduled calls at each tick.
`issued` uses the generated `fpOk` to cover every actual child access
at that tick. The same emitted program permits a different placement,
as `InferPair.two_placements` demonstrates.

For any finite history passing the generated rows, owners must also
agree on the native publication times of their calls.
[PairFootprints.publishes](PairAtomic.lean) proves that each physical
prefix has an execution, and every execution agrees with a serial run
on all published results. After drain the complete stores agree,
including both registers. Both runs use the emitted method relation.
[PairNative](PairNative.lean) connects that theorem to hardware.
`Circuit.witness` drives the scheduled calls, feeds register pre-state
to the emitted `MkPair.comb` and advances both registers using their
native write semantics. It proves the wiring, readiness and assertion
premises of `PhaseSchedule.Run`. The fixture's disjointness table is
empty, so `built` discharges the premises of `MkPair.built` directly.

For each clock, `aligned` checks that the method names and arguments
in the supplied groups match the sorted event trace in order.
`PhaseSchedule.built_serial` uses the per-clock legality check to
obtain a native execution with the actual wire returns. The only
internal rule leaves both registers unchanged, and clock cleanup
preserves their values. `prefix_executes` joins the ticks. Given the
separate placement check and native publication, `hardware` identifies
each published result with the wire value at the site that produced it.
When all live calls are due, `hardware_drained` gives one serial run
that accounts for every wire result and both final register values.
The theorem concerns the two chosen operations. A different source
specification needs its own refinement proof.

[PairInferred.bridge](PairInferred.lean) takes the selected solution,
derives the row check from its forward bit, and proves that every
clock's arguments and method order match the physical inventory.
`inferred_circuit`, `faster_circuit`, `unanchored_circuit`, `rows_circuit`
and `held_circuit` run the five selections through both hardware theorems.
They quantify over operators, initial registers and initial result logs.

[PairExample](PairExample.lean) keeps the original `GeneratedPair.plan`
as a regression. Its delayed operation writes and publishes at +2.
It launches at zero and the immediate operation launches at clock
`d`, with distinct owners.

| d | Per-clock check | Generated rows |
|---|---|---|
| 1 | Pass | Neither serial order works |
| 2 | Fail, two puts coincide | Conflict |
| 3 | Pass | Delayed owner first |

`Example.forward_iff` proves the forward placement passes **exactly
when d ≥ 3**, including both the boundary and the entire unbounded
tail. `Example.verified_circuit` supplies a six-clock hardware run at
+3 and proves the serial explanation at all seven clock boundaries.
`Example.verified_drain` also proves the register and wire result for
that run. The per-cut theorem on method executions includes intra-clock cuts.

At +1, the delayed owner's `total` precedes the immediate owner's
`put`, but its own `put` follows that write. The table permits a
joint owner on chronological grounds. The two publication cuts differ,
so a joint owner cannot publish both calls at their native cuts.

The counterexample uses Boolean registers initially `(true,false)`,
xor for `total`, and put arguments `false` then `true` in launch order.
`Example.wire_values` checks `total` and the two final registers on
the actual generated circuit at both spacings. `Example.no_serial_drain`
proves that neither order matches those three observations at +1,
even with no pending calls.

| Execution at d = 1 | total | Register 0 | Register 1 |
|---|---|---|---|
| Physical | true | false | true |
| Delayed owner first | true | true | false |
| Immediate owner first | false | false | true |

## From an inventory to method rows

`MethodRows.lift` replaces occurrence names with a key consisting of
the two ordered method names and the second acceptance cycle minus the
first. It combines the restrictions from all witnesses of that key,
removes duplicates and emits ordinary unconditional rows at that lag.
`MethodRows.canonical` applies this operation to canonical footprint
rows. A supplier with an executable support test can use
`MethodRows.synthesize` directly. `synthesize_eq` proves that it produces
the same list as the mathematical construction, including duplicate
removal, without building the intermediate occurrence table.

`MethodRows.canonical_at` applies even to a different set of occurrences.
A position is forbidden exactly when some source witness of the same
key cannot support it. An unseen key contributes no restriction.
For a complete inventory this always covers unsupported positions.
`MethodRows.principal_iff` proves that any sound direct policy using
only this key must impose at least these bans.
`MethodRows.exact_iff` says that all three direct decisions are exact
precisely when support is constant within each key. If a guard, rank
or hidden address changes support, merging can rule out an otherwise
legal order. Expose the distinguishing information or accept that loss.

### When a finite inventory is complete

Let `d` be the second acceptance cycle minus the first. Suppose each
method has a fixed list of sites. Event times are the acceptance cycle
plus a nonnegative offset, with a fixed phase. The publication time
has the same form. The two sites determine interference between
distinct calls and which chronological directions a joint owner may
use. [Horizon.Pattern.Describes](lib/Horizon.lean) checks these facts
against a footprint model. `Access.conflicts_iff` justifies dropping
private records after checking ownership.

Take `L` to be the maximum event **or publication** offset.
For `d > L` even the latest event or publication of the first call
precedes the earliest of the second. The opposite holds for `d < -L`.
At either endpoint cycles can tie, so phases still matter. Each
dependent pair therefore needs just the signed window `[-L,L]` and two
fixed order comparisons. An independent pair retains every order.
`Pattern.horizon` proves the equivalence to `Supports` for joint,
forward and reverse placement.

The publication bound matters. If both events occur at acceptance
but only the first method delays publication by three clocks,
the forward order can fail at lag one and pass at lag three.
`SurfaceChecks.publication_horizon` checks this case. State-dependent
aliasing, guards or changing phases require a richer key or separate
evidence of uniformity.

[Horizon.probes](lib/HorizonInventory.lean) uses one call per method
at every clock from 0 through L and a second call per method at zero.
The extra identity witnesses a method paired with itself at lag zero.
Swapping occurrences supplies the negative lags. This inventory tests
pairs and need not be a legal simultaneous launch set.
`Pattern.fromInventory_eq` proves that reading any complete set of
such witnesses from `MethodRows.canonical` and deriving the two tails
gives exactly the full table. No observations beyond the window are
needed.

[Pattern.generate](lib/HorizonRows.lean) also computes the table
directly from the pattern. It merges adjacent intervals and uses the
opposite orientation for negative lags. `check_exact` validates all
three decisions in both orientations and disallows endpoints that
split the interior of a tail. If this check fails, the generator uses
the original signed table. `generate_exact` proves that a row ban is
equivalent to an unsupported position for every live, distinct pair.

### What the Acc contract adds

[AccHorizon](RowFootprintExamples.lean) evaluates the existing
`accEvents`, `accStamp`, `accR` and `accW` definitions at acceptance
zero and uses the method publication clocks. It computes L = 4.
The independent [Acc schedule](examples/Acc.sched) supplies the
comparison target. Its rows are never inputs to the generator.
`AccRows.table_eq` recovers the 44 cells from 12 probes, with four
ordered method pairs, nine signed lags and two tails per pair.
`AccRows.table_exact` transfers the result to other inventories.
`AccHorizon.exported` proves that the compact output with reset
separation is literally the parsed eight-row list. The accumulator
and Pipe atomicity proofs use this equality and the horizon theorem.

For `mac` at clock zero, let `d` be the signed lag to `clear`.
The launch and writeback touch the two cells reset by `clear` at
offsets zero and four. The original chronological model therefore gives
the following choices, proved by `AccRows.physical_iff`.

| Lag d | Allowed order for distinct owners | Same owner under chronological order |
|---|---|---|
| d < 0 | clear first | allowed |
| 0 | neither | excluded |
| 1 to 3 | neither | allowed |
| 4 | neither | excluded |
| d ≥ 5 | mac first | allowed |

`AccRows.contract_iff` proves that the [published rows](examples/Acc.sched)
are exactly the original canonical rows plus one condition. An owner
containing a `mac` cannot also contain a `clear`. With that policy in
the joint order, `AccRows.canonical_iff` gives agreement for every owner
grouping. Under native publication, a joint owner would need equal
publication times, forcing d = 4 and a write collision. So the original
model already agrees for any valid trace in `AccRows.native_trace_iff`.
`AccRows.mixed_at_five` checks why dropping both premises would be wrong.

`AccRows.reuse_iff` identifies the exact restriction to witnessed keys
when applying a finite projection to new traffic. The proof of the Acc
interval rows quantifies over arbitrary clocks, including both unbounded
tails. Sampling a few lags alone gives no such guarantee.

`AccRows.fromCalls` generates the finite table from named calls.
`AccRows.fromCalls_exact` proves that checking those calls against it
gives the same answer as using the interval table. With the default
reset policy this is the published contract. For example, a table
generated from `mac@0 clear@5` rejects the reversed order at clocks
8 and 13. It misses the conflict at clocks 8 and 12 because that
inventory has no lag-four pair. `AccRows.projected_examples` checks
both cases.

### Print the generated rows

Run this in the default prepared project after `make build`.
Use `AccRows.render false` for the chronological policy alone.

```sh
LEAN_PATH="$PWD/build" lean --stdin <<'LEAN'
import AccRows
import PairExample
open Schedcheck.Multicycle
#eval (AccRows.basis.ids.length, (AccRows.table true).length)
#eval IO.println ((AccRows.render true).getD "No compact spelling")
#eval IO.println (PairFootprints.render.getD "No compact spelling")
#reduce PairFootprints.Example.pins 1
#reduce PairFootprints.Example.pins 3
#eval [1,2,3].map fun d =>
  (d, checkTimedCalls (GeneratedPair.plan Bool).rows (GeneratedPair.two d) (d+3),
   PairFootprints.Example.accepts d [true,false])
LEAN
```

The counts are `(12, 44)`. The two circuit results are `(true, false, true)`
and `(true, true, false)`. The last expression prints the spacing,
per-clock verdict and forward owner verdict. The three results are
`(1, true, false)`, `(2, false, false)` and `(3, true, true)`.
Rendering is for inspection. The proofs use typed rows.

### Derive Pipe from both children

Each `step` calls `Acc.mac` at +0 and `Scale.apply` at +3. A `clear`
calls only `Acc.clear`. Renaming the Acc rows gives the full Pipe table.
The two +3 offsets cancel in the scaler's same-clock conflict, which
duplicates the first Pipe row. `PipeRows.exported` checks these identities
on the generated tables. `PipeRows.children_iff` proves that passing Pipe
is equivalent to passing both expanded children for any owner order.

The shared handoff needs a separate check. A scaler read can interfere
with a saved-value write only for the same call. Every interference
between distinct calls therefore belongs to one child. The parent rows
also preserve publication order, including the tie at `step@0 clear@5`.
`PipeRows.cover` discharges these obligations using
`enclose_two_children_rows_cover`.

## Why the physical result depends on atomicity

1. `RowAccumulator.checked` checks every prefix against the actual Acc
   rows. The supplier proves footprint coverage, identifies each launch
   and writeback, and proves what an isolated operation does to the sum.
2. `checked_row_result` uses `rows_publish_atomically` to move from the
   interleaved events to that isolated source step. At writeback four
   younger launches may already be present. The record belonging to the
   due owner must agree. The private forwarding state may have advanced.
3. `RowAccumulator.atomic` supplies the source argument of `refine`.
   The circuit separately establishes the pins and writeback. The resulting
   `Certified` child is used by `RowPipeline.scheduled` through
   `checked_schedule`, or by `RowPipeline.synthesized_iff` through
   `checked_target`. The scaler also proves its row obligations for every
   input stream with `RowPipeline.scale_rows`.
4. `RowSystem.mixed` combines the scheduled step circuit and the inferred
   controller. It exposes the old pins before resetting private state on
   an accepted clear. `RowSystem.retirement` proves the same outputs by
   adding each delta only when due, then applying a simultaneous clear.
   `RowSystem.traffic` recovers the actual grants from those outputs.
   `RowSystem.pipe` combines these facts with the declared clocks and
   proves progress for every stream.
5. `PipeRows.checked_prefix` turns each passing prefix of actual grants
   into a call inventory. `PipeRows.enclose` proves both child contracts,
   the canonical Acc rows and agreement between interleaved events and
   atomic calls at every cut. `RowSystem.result_at` proves the event
   record for a step at h equals the physical value pulse at h + 5.
   Later cuts retain that record in the proof store. The pin itself is
   valid for one clock.

With scale factor 7, `RowSystem.retry` launches 3 at clock 0 and refuses
a clear at 4. Clock 5 produces 21 and acknowledges the retry. A step of
2 at clock 6 produces 14 at clock 11.

The generated review checks theorem bodies for these dependencies with
`#audit_uses`. The generic schedule theorems still accept suppliers proved
by other means. The register machine has abstract state and an unbounded
natural sum. A bit-level implementation would need a representation and
arithmetic proof.

## Share a scaler

In [Shared](examples/Shared.sched) each accepted step needs the scaler
three clocks later. A direct call to either `applyA` or `applyB` needs
it now. Two steps accepted on consecutive ticks are fine. A direct
call can start beside a new step, even though a direct call three
ticks later must lose to the earlier reservation.

For each method, supply a list of resource and offset pairs. One
resource can start one use per tick. A resource occupied for several
ticks needs an entry for each occupied tick. A request containing the
same pair twice is impossible on its own. Check that locally because
pair rows compare distinct occurrences.

For two uses of the same resource at offsets `u` and `v`, the public
conflict has signed lag `u - v`. `Reservation.rows_exact` proves this
projection for a complete method inventory, including two calls inside
one owner. The generated rows can hide all resource names. For the
handwritten contract, `Shared.public_prefix` proves the same acceptance
test for chronological placements with one owner per call. This order
also meets the step precedence and separation obligations.

### Choose an interval and launch dates together

Repeat a batch of one step and one direct call at clocks 0, P, 2P, …
with P positive. If the step uses the scaler at +y, the two uses must
occupy distinct phases modulo P. With the +5 deadline, y is forced to 3.
Interval 2 works because direct calls take even slots and steps take odd
slots. Interval 3 fails at tick 3. Increasing a working interval can
introduce a new collision. `Reservation.minimumPeriod? Shared.plan Shared.batch`
returns `some 2`. With a floor of 3 it returns `some 4`.
`Shared.service` proves that every public
prefix passes exactly when `3 % P ≠ 0`.

| Result and publication | Interval | Feasible (accumulator, scaler) launch dates |
|---|---|---|
| +5 | 2 | (0, 3) |
| +5 | 3 | None |
| +5 | 4 | (0, 3) |
| +6 | 3 | (0, 4), (1, 4) |
| +6 with no interstage register | 3 | (1, 4) |

`Reservation.layouts` searches both dates up to the target result.
`layouts_iff` proves the list complete for this recipe and binding.
`can_schedule_iff` lets a caller test an extra requirement against all
surviving layouts. The +6 alternatives change the contract. Moving the
use to +4 moves the public conflict too.

### Arbitrate changing traffic

`Reservation.arbiter` scans offers in priority order each tick. Grant
an offer only if every required slot is free. Reserve all of them at
once. On refusal leave the calendar unchanged. After the tick discard
uses due now and decrement the other offsets. The state is exactly
the residual uses of prior grants (`outstanding`). With a maximum
offset D, only offsets below D survive between ticks (`bounded`).

The output keeps one decision per input position, even for identical
offers. `refused_iff` identifies a duplicate use, an earlier grant, or
a winning offer in this scan. `maximal` says that no rejected offer
can be added. Priority still matters. Taking one request for both
ports first can block two independent requests for one port each.
`checked` proves every granted prefix passes and all offers pass
unchanged exactly when every offered prefix was legal. None of these
capacity checks alone guarantees eventual service or correct values.

### How much arbitration state is necessary?

For this binding a step can always launch. No earlier step can have
reserved the slot three ticks ahead. The only outstanding uses are
steps accepted in the previous three ticks (`Shared.occupancy`). The
valid bit on the accumulator output already says whether a step owns
the scaler now. The selector can use that wire directly.

On an available tick the only freedom is how to break a tie. A lone
request must win, and a busy tick must refuse both. `Shared.choice_iff`
characterizes all such decisions. A refused client must retry. The
implementation has no input queue.

| Requirement | Policies in this family | Priority state |
|---|---|---|
| Use every available slot with a waiting client | Fixed A or B, rotating from A or B | Fixed priority can be wired as a constant |
| Request at two successive available slots and win at least one | Rotating from A or B | One bit, favor the other client after a grant |
| Also prefer B in the reset state | Rotating from B | Same bit, initialized to B |

With both clients continuously requesting, fixed priority can starve
one forever. More generally, two identical successive offers with a
free scaler look the same to **any** deterministic selector that sees
only those inputs. It cannot give one grant to each (`needs_history`).
Rotation holds its bit across busy or idle ticks. `two_slots` allows
arbitrary gaps between opportunities. There is no unconditional bound
in clocks. Continuous steps can occupy the scaler from clock 3 onward.

`Shared.policies_iff` proves that the search returns exactly the
qualifying policies in this family. Each uses one accumulator and one
scaler. The router forwards either an accumulator result or one direct
argument, with a method tag. The tag travels through two registers
alongside the scaler. This routes the answer even if the same method
is accepting another request or the next result has the same value.

`Shared.implements` proves progress for every offer stream and checks
each supplier's obligations. Every physical run has the selected
calendar's grants. The pins agree with a reference that updates the
sum only when a step publishes at +5. Direct calls return at +2 and
leave the sum unchanged. The proof of the forwarded value uses
`rows_publish_atomically` through the accumulator supplier.

In `Shared.retry`, scale by 7 and start with A preferred. A step and a
direct call can launch together. A direct call can also return while
the same port accepts its next input.

| Tick | Grants | Return |
|---|---|---|
| 0 | step 3, A 10 | — |
| 1 | B 7 | — |
| 2 | step 2, A 4 | A 70 |
| 3 | — | B 49 |
| 4 | B 5 | A 28 |
| 5 | — | step 21 |
| 6 | A 6 | B 35 |
| 7 | — | step 35 |
| 8 | — | A 42 |
| 9 | — | — |

## Try the search

Run this in the default prepared project after `make build`.

```sh
LEAN_PATH="$PWD/build" lean --stdin <<'LEAN'
import RowSystem
import SharedScale
import Contract_Reg
open Multicycle.Annotations Multicycle.ValueFlow.Composition
open Schedcheck.Multicycle
#eval inferOrder Contract_Reg.contract.rows [[(.m_write,0)],[(.m_read,0)]] (fun _ => false)
#eval (RowGate.infer Contract_Pipe.contract.rows (fun _ => false)).map (·.depth)
#eval ({} : SerialRecipe).infer RowAccumulator.timing RowPipeline.scaleTime
#eval RowPipeline.withClear {result := some 6} 5
#eval RowPipeline.withClear {right := some 4, maxGap := some 0} 6
#eval RowSystem.examplePins
#eval inferOrder (AccRows.fromCalls [[(.m_mac,0)],[(.m_clear,5)]]) [[(.m_clear,13)],[(.m_mac,8)]] (fun _ => false)
#eval [2,3,4].map fun p => Shared.dates (Shared.options 5 p)
#eval Shared.dates (Shared.options 6 3)
#eval Shared.dates (Shared.options 6 3 {maxGap := some 0})
#eval Shared.policies true
#eval Shared.policies true (some .b)
#eval Shared.examplePins
LEAN
```

The first five results are the permutation `[1, 0]`, depth 4, the tight
+5 layout, failure for a clear before publication, and the +6 layout
starting at +1. `RowSystem.examplePins` runs the constructed circuit and
prints the step pins and clear acknowledgment at clocks 4, 5 and 11.
The projected Acc rows put the second owner first, returning `some [1, 0]`.
The three layout queries reproduce the five rows of the shared scaler
table. The policy queries return both rotating policies, then just the
one starting with B. The final trace lists the step, A and B pins in order.

## Extending a compiler scheduler

Keep source owners, value uses, observable guards and service obligations
through elaboration. Solve clock differences for each candidate binding.
A child lag `k` seen at offsets `u` and `v` becomes parent lag `k + u - v`.
Recheck the resulting rows and publication order after moving a launch.
Where placements change resource conflicts, search the coupled choices.
An earliest layout need not solve that larger problem.

Separate priorities chosen at elaboration from arbitration at run time.
Before granting work, reserve later uses or prove downstream service for
all possible returned values. A hidden outcome cannot choose today's
grant. Keep diagnostic witnesses for a failed edge, a conflicting pair
or an impossible timing bound. Check the selected schedule independently,
then relate the implementation's wires and state to it.

When exporting a finite table for arbitrary traffic, prove coverage for
the missing keys as in [Acc](#what-the-acc-contract-adds). The
[language proposal](Annotations.md) describes the wider design.
