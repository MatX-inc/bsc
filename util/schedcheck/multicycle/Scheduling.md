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
introduce a new collision. `Shared.service` proves that every public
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

The canonical footprint rows characterize the weakest sound choices for
a fixed finite inventory. Producing reusable method rows across arbitrary
traffic still needs a proof that the exported guards and lags cover every
case. The [language proposal](Annotations.md) describes the wider design.
