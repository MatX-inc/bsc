# Scheduling Bluespec modules across cycles

A proposed annotation language for method contracts and rule schedules

**Write the restrictions that matter. Leave every other scheduling choice open.** A module advertises what callers may do and what service they can expect. A parent can choose a schedule, prove its own promises from the child contracts and publish the same kind of interface. Its caller never needs the child’s rule names or private schedule.

The notation below is proposed Bluespec syntax. The [annotation guide](Language.md) defines the runnable subset. The final section identifies the checks included in this extension. The examples use existing method and call names. No rule body or functional specification has to be copied into a scheduling annotation.

**What is a schedule?** A contract describes a set of choices. A recipe narrows the set. A supplied schedule binds the remaining static choices and gives the local decisions for each allowed observation. It fixes the work owed by each acceptance. It can still leave independent events unordered. A realization supplies the hardware or model and the evidence that it respects those choices.

## Let the schedule choose wires and registers

**Name the value once.** A use of that name means the same observation, however many clocks intervene. Here is an ordinary rule with one pure computation between two calls.

```
rule send;
  let x <- a.take;
  b.put(f(x));
endrule
```

Give the calls the local names `a` and `b`. A recipe can leave the delay D open until specialization.

```
recipe send(D)
  cycles(a.result, b.sample) in D..D
  a.result < b.sample
end
```

**D = 0.** Forward the result through f in the same clock. The producer must keep it valid for the path and use. The strict comparison puts the sample after the result. A zero clock difference alone would allow the wrong phase order. The parent still checks the whole signal path for cycles.

**D = 3.** The same rule can compute f immediately and carry its result for three clocks, carry x and compute f at the end, or split the delay around f. A one-clock pulse needs a timely capture. If the supplier already guarantees the right version throughout the use, that guarantee can suffice. Each overlapping invocation must get its own answer. The recipe says nothing about how many new registers to allocate.

D measures the distance from a result to a sample. It does not set the latency of the enclosing rule. Both choices need admission for b, valid inputs throughout use, compatible interference and a publication cut covering all child work. Physical storage cannot make a missing admission promise true.

**What if no writer fires?** Suppose the previous value was 7. A persistent cell still supplies 7. A fresh binding has no value. Its interface may report absence, disable the reader, supply a specified default, or require a writer. Selecting among those behaviors changes the contract. Define the lifetime by a logical event such as the next invocation. Inserting a pipeline clock must never start a new invocation.

The useful test is whether any allowed continuation could observe the incoming version before it is replaced. If every use gets a new definition first, a persistent cell can behave like a fresh binding. Conversely, a fresh binding may need storage across clocks. A private value can die after its last use. A value promised to a caller stays live for the promised lifetime, even after the local rule finishes.

For feedback such as `x <= x + 1`, the rule reads the prior logical version. A second use of x in that rule still denotes that version. A later, ordered owner may receive the updated version by forwarding. A rigid primitive keeps its declared sampling, validity, update and path constraints. All of these cases fit the same question at a use. Which version is owed, and when must it be available?

## A single-writer register

Here is the same-cycle part of the schedule for a register that reads the old value and has one write port.

```
schedule Reg
  read before write
  write conflicts write
end
```

The first line allows one rule to read and write. If different rules do both in this cycle, the reader comes first in the atomic explanation. The second line excludes two distinct writes in the cycle. There is no read/read row. A hundred independent methods need no pair declarations between them.

This is a deliberately single-writer example. The standard nonzero-width `mkReg` allows ordered writes by distinct rules in one clock under its self-SBR relation. In that case use `write separate write` for grouping and preserve the chosen writer order and its last-write effect. A physical port count alone does not decide which logical writes can be combined.

**Before constrains different owners.** An owner is one invocation of an atomic rule or externally invoked atomic operation. Inside one owner, the original operation determines the joint meaning. A rule that reads x, writes x + 1 and uses x again still has one observation of x. A later physical use cannot refresh that observation.

For a plain, unbuffered register used inside longer transactions, add the obligations that survive across clocks.

```
  read  before   write          @1..*
  write before   {read, write}  @1..*
  write separate read           @1..*
```

Here `@1..*` means the right invocation starts at least one clock after the left. An earlier read must precede a later overwrite in the logical history. An earlier write must precede a later read or overwrite. A later physical read of the unbuffered register cannot represent the old value inside the writer’s own rule. A captured old value can be used later with its original identity. A different primitive that supplies the old value directly can advertise a different restriction.

That distinction matters when a write happens in clock 1 of a five-clock rule. A read that would see the new value and publish at clock 3 is illegal. A reader that publishes at 6 may be legal if its other observations agree with the same order. The scheduler can choose how to enforce this. The annotation does not prescribe a lock or a shadow register.

## One FIFO source with a choice of delay

Keep the capacity C and the method bodies fixed. Enqueue appends a value if there is space. Dequeue removes and returns the oldest value if the queue is nonempty. Neither body mentions clocks. The scheduler decides when an offered call may run. The recipe below chooses order from D for convenience. Order and age can also be specified independently.

**D is the minimum age of the head.** An item enqueued at clock t becomes eligible for dequeue at t + D. If nobody asks, it stays queued. A younger item never overtakes an older one. The delay from an accepted dequeue to its returned result is a separate promise.

```
schedule FIFO(C, D)
  enq conflicts enq
  deq conflicts deq
  guarantee service fifo(C, D)
  case D
    0
      enq before deq, separate
      path enq.enable -> deq.ready
      path enq.arg    -> deq.result
    positive
      deq before enq, separate
      path deq.enable -> enq.ready
  endcase
end
```

Here `fifo(C, D)` names a proposed library clause. Start empty. Visit each offered port once in the chosen order. Accept an enqueue exactly when there is space at its turn. Accept a dequeue exactly when an eligible head exists at its turn. Update the queue of accepted enqueue times after each success. Refusals leave it alone. This public check needs neither payloads nor private storage names. The path declarations describe possible dependencies. Separate atomic callers perform the two operations.

**D = 0 gives bypass.** From empty, enqueue runs first. Dequeue can return that same value in the same clock, leaving the queue empty.

**D = 1 gives pipeline.** From full, dequeue runs first and makes space for a replacement. At the start of each clock, every queued value was enqueued in a previous clock. For this order an explicit one-clock age test is redundant. The same simplification would break bypass.

**D = n gives delayed availability.** For positive n, keep dequeue first and check the age of the oldest unmatched enqueue. With one slot, the original register program works for every n using a bounded scheduler countdown. Only an accepted enqueue starts a new delay.

**Same source, same capacity, same offers.** Start empty with capacity three. Offer a dequeue and the next input on each of six clocks. The inputs are 10, 20, 30, 40, 50, 60. A dash means that the dequeue was refused. These are the raw values selected at admission.

```
Clock             0   1   2   3   4   5    Remaining
D = 0            10  20  30  40  50  60    empty
D = 1             -  10  20  30  40  50    60
D = 3             -   -   -  10  20  30    40, 50, 60
```

**When is one transfer per clock possible?** For positive n, fill for n clocks, then offer one dequeue and one replacement every clock. Every request in every finite prefix of this workload succeeds exactly when C is at least n. Bypass needs only one slot. A one-slot queue can honor a three-clock minimum age, but it must turn down enqueues while full. Promising more sustained traffic changes the capacity requirement.

**What the example checks.** The executable FIFO annotation checks the two orders for different values of D. The [two-pass specialization example](Family.md) obtains slot precedence from the compiler, generates the public rows from an emitted Exchange method and checks the selected RTL for ages 0 through 3. The general capacity and delay case remains open here.

## A result at three, writeback at four, publication at five

A rigid stage returns the final value of a stateful operation a clock before it finishes its update. Its second port can clear the state. A downstream stage takes two cycles. The excerpts show the relevant clauses.

```
schedule Acc
  method mac sample +0 result +3 through +3.end publish +4
  method clear publish +0
  mac conflicts mac
  mac before mac @1..*
  mac conflicts clear @0..4
  mac separate clear @*
  mac before clear @5..*
  clear before mac @1..*
  clear conflicts clear
  clear before clear @1..*
  guarantee mac ii 1 under continuousMacOnly
end

schedule Scale
  method apply sample +0 result +2 publish +2
  apply conflicts apply
  guarantee ready apply always
end
```

The accumulator promise covers uninterrupted eligible mac requests from activation, including overlap with earlier mac updates and no competing clear or reset. The scale promise applies under the declared usage and input conditions. Only one actual request to its port is permitted per clock. The producer’s pulse lasts through the end of cycle 3. Its update hazard includes cycle 4.

The parent already has a body that calls `acc.mac` and passes its returned value to `scale.apply`. Give those call sites the local names `a` and `b`. A recipe constrains that existing body. It can leave unrelated rules and every unneeded phase comparison open.

```
recipe Pipe.step
  accept a at +0
  accept b at +3
  a.result < b.sample
  result = b.result
  publish at +5
end
```

The data dependency comes from the body. The parent directly exports the b result at the identical cut. A further physical stage would need its own time and validity argument. The earlier result must reach the later sample through a real causal connection, and its validity must cover every dependent use. The parent needs the scale admission guarantee at launch. The enclosure must finish no earlier than either child. These conditions allow +5. Waiting for the first child’s publication would cost one cycle.

Suppose the parent also exposes `clear` by direct delegation. Its public schedule can say the following, provided the supplier proves the stated service and visibility conditions.

```
schedule Pipe
  method step result +5 publish +5
  method clear publish +0
  step conflicts step
  step before step @1..*
  step conflicts clear @0..4
  step separate clear @*
  step before clear @5..*
  clear before step @1..*
  clear conflicts clear
  clear before clear @1..*
  guarantee step ii 1 under continuousStepOnly
end
```

No private call site appears. A clear four clocks after a step remains forbidden. At five clocks the step must come first, even if the two owners publish at the same cut. For the throughput promise, the parent must show that continuous step traffic induces exactly the permitted mac stream and one scale request per clock after fill, with no additional stalls. Its own resource and overlapping-state obligations remain. The executable example tests the placement of clear. Proving the accumulator’s full service law requires separate evidence.

## The language at a glance

A **schedule** is a contract family on an existing interface. A **recipe** is a partial specification of a realization on existing local rules and call sites. Both use the same timing and interaction clauses. A recipe can introduce local names. An export can mention only public occurrences, public observations, declared parameters and named protocol obligations.

```
method m [ready R] [sample S [through E]]
         [result V [through W | until event]] [publish P]
         [release obligation at T]

A before B [, separate] [@lag] [when guard]
A separate B            [@lag] [when guard]
A together B            [@lag] [when guard]
A conflicts B           [@lag] [when guard]

cut < cut       cut <= cut       cut = cut
cycles(cut, cut) in lo..hi
path signal -> signal [when guard]

require  obligation [when guard]
guarantee obligation [when guard]
```

Brackets mark optional syntax. A selector is one name, a group in braces, or an indexed family over a declared finite range. A pair clause applies to every matching ordered pair of distinct occurrences. For `A before B`, each member of A constrains each member of B. It introduces no ordering within a disjoint side. A quantifier such as `for i in lanes` binds one shared index. Two groups denote a Cartesian product. This distinction prevents accidentally connecting every tile to every other tile.

**Defaults.** Successful acceptance is the origin. An ordinary omitted method template is single-cycle. Applicable argument sampling defaults to the acceptance cycle, publication to that cycle, and a returned tuple to the publication cycle. A bare cycle fixes only the clock coordinate. Relevant phases still obey causal and semantic constraints. An unqualified result is available at its declared result cut, with no inferred later retention. A consumer needing a later cut needs an explicit validity window or a capture. An action has no fictitious result. A method with no arguments needs no argument-sampling event. Readiness is opaque unless promised otherwise.

**Offsets.** An omitted pair offset means `@0`. Write `@-2`, `@0..4`, `@1..*` or `@*` for a signed lag, a closed range, an unbounded tail or all lags. Lag is the cycle of right acceptance minus the cycle of left acceptance. A rank bound such as `phaseLag in -1..2` additionally constrains the signed difference between declared acceptance ranks in a shared rank coordinate. Prefer cut comparisons when only order matters. Exchanging the selectors negates the lag and reverses interval endpoints. A guard narrows applicability. All matching clauses accumulate. No later clause cancels an earlier one.

**Omission.** In a complete native export an omitted interaction adds no constraint of that kind. The provider owes the freedom this advertises, including the semantic independence needed wherever either order is allowed. Port usage, protocol obligations, causality and consequences of other rows still apply. A partial recipe that omits a decision leaves it open. Missing evidence in a supplier draft stays unresolved and cannot silently become a certified conflict-free export.

**Cuts.** A cut has an integer clock and a within-clock position. In `+3.end`, end is the last declared boundary of that clock. `<` orders cuts strictly, `<=` allows coincidence, and `=` equates both coordinates. A zero cycle gap allows either phase order. Windows may have open or closed endpoints. A signed upper bound on a clock difference suffices to express both bounds by reversing the arguments and negating the lower bound.

**Static choices and live conditions.** A family parameter or `case` selects a coherent specialization for the instance. A runtime `when` filters interactions or participation. An accepted call has a fixed completion offset, even if the family left it symbolic. A runtime guard cannot turn a fixed latency into an unpredictable delay. A fixed method order can be chosen by specialization. A dynamic choice may depend only on the observation declared for that scheduler. The availability of that observation must be justified.

## Why the short forms preserve freedom

For any two actual calls there are three possible placements in an atomic explanation. They may share one owner, the left owner may precede the right, or the right may precede the left. The following table covers every subset of these three possibilities.

| Clause for a and b | Same owner | a first | b first | Ordinary BVI |
|---|---|---|---|---|
| Omit | Yes | Yes | Yes | CF |
| a before b | Yes | Yes | No | SB |
| b before a | Yes | No | Yes | reversed SB |
| a separate b | No | Yes | Yes | |
| a before b, separate | No | Yes | No | SBR |
| b before a, separate | No | No | Yes | reversed SBR |
| a together b | Yes | No | No | |
| a conflicts b | No | No | No | C |

Only three independent removals are needed. `separate` removes joint use. Each direction of `before` removes one distinct-owner order. The two directions together give `together`. Adding `separate` gives `conflicts`. Neither `together` nor `before` requires a missing call to occur. A protocol that demands a matching call needs a service or participation obligation.

This table concerns pair placement. A set of individually legal comparisons can form a cycle. All selected owners must have one coherent logical order consistent with their publication cuts. A primitive may separately constrain its joint result, write priority, or ready path. A method that returns one value when called alone and another in a legal joint operation must state that meaning in its functional specification.

### Importing existing Bluespec

Resolve legacy defaults before removing redundant rows. In the audited compiler profile, omitted same-family BVI pairs default to CF for two values, SB from a non-ready value to an action, C for two actions, and CF between ready and an action. ActionValue counts as an action here. Other families and no-clock defaults must follow the importer. A global change of default on unprocessed BVI text would lose constraints.

For self-pairs at zero lag, self-CF and self-SB add no placement restriction, self-SBR requires separate owners, and self-C excludes coexistence. Explicit `m SBR m` permits distinct callers in their selected order subject to primitive resolution. Writing `m before m` at zero lag matches both orientations and forces joint use. Adding `separate` would ban those callers. Use `m separate m` for the placement part and retain the primitive’s ordering, port and resolution obligations. A native `m before m @1..*` is directional because the lag distinguishes the two calls.

The historical P, ME and EXT forms must keep their actual compiler interpretation or be diagnosed. Their historical descriptions alone do not authorize new schedules. Likewise preserve multiplicity, shared argument agreement, conditional paths, ready and enable conventions, clock binding, reset behavior and internal-order requirements imposed by the selected backend. No textual import of an unsupported case should grant permission by omission.

Pair placement alone cannot justify an ordered flattening of a joint operation. For example, three SB declarations a before b, b before c and c before a each permit one joint caller. An ordered list of those three operations cannot satisfy all three directions. This is a test for an importer that requires such a list. It is a hypothetical input, with no claim that a working compiler design exhibits it.

### Local rule constraints

An execution order constrains co-firing owners. An urgency order selects among competing enabled rules. Use `prefer r over s` for urgency, and `preempt r over s` for preference with exclusion. Neither follows from `r before s`. An assertion that guards are mutually exclusive needs proof or a checked environmental premise. A conflict-free assertion needs evidence that the actual calls can coexist. Keep scheduling assertions such as fire-when-enabled, no-implicit-conditions and can-schedule-first as separate obligations. They do not reduce to pair order.

```
recipe Tile
  for i in lanes
    issue[i] before retire[i]
    prefer drain[i] over issue[i]
  endfor
  {drain, flush} conflicts resetState
end
```

The first comparison is per lane. The final comparison uses groups. An independent rule is free to interleave. If indices are symbolic, preserve the indexed body and the generator’s domain through elaboration. A proof can quantify over sizes and latency parameters even if the resulting hardware is emitted for one concrete size.

## What the checker must keep separate

**Admission.** An offer becomes an invocation only upon successful admission. A ready observation now gives no right to assume readiness later. A parent that has already accepted must have support for every possible remaining branch. An input-known guard can remove a call. A later guard computed from an early final result must be decided before the guarded acceptance. It cannot justify an earlier irrevocable decision by hindsight.

```
guarantee ready send always
guarantee ready take persists until use under noClobber
guarantee accepted req(i) implies ready resp(i) at +3
```

The second promise is conditional on a ready observation and the declared interference discipline. The third names a prospective response opportunity for the same invocation identity. It allows launches at 0, 1, 2 to have targets at 3, 4, 5 if the supplier proves capacity, matching and noninterference. A target is neither a call nor an effect. This clause alone says nothing about returned data or whether request and response can share one owner. Reserve can be an additional protocol operation when needed. It is unnecessary for unconditional or otherwise guaranteed future service.

**Protocol obligations.** A named obligation has a public signature, trigger, permitted traffic, matching identity, discharge condition and reset behavior. It can come from a separately verified protocol library. The caller establishes every applicable `require`. The supplier establishes every applicable `guarantee` for all permitted environments. An unknown obligation cannot be assumed true. The language must preserve an explicit typed protocol declaration when the short forms are insufficient. A definition that merely assumes the desired atomicity result is inadmissible as a scheduling check.

**Throughput.** Readiness suffices to decline a new launch safely. It does not prove progress. An II promise names a stream, initial conditions, offered traffic and allowed competition. For example, `continuousStepOnly` means a qualified step is offered every cycle after activation, with no clear request or reset. Under that condition II one requires acceptance every cycle. The weakest child rate alone cannot establish the parent rate.

**Physical validity.** In the atomic profile all required work is within acceptance and native publication, including empty and action-only methods. Arguments must remain stable through their required use. A final result can arrive before publication and remain valid after it. A superseding event can shorten the usable window. Check every dependent use, including the part of a connection before the consumer’s first sample. A saved value starts a new lifetime and retains its original producer identity. Two equal payloads never prove that the same invocation produced them.

**Visibility.** An enclosing owner publishes no earlier than every participating child’s native publication. A child may constrain the enclosing cut from above or pin it exactly. Reabstracting child completions at 2 and 4 into one owner at 5 is legal only when both permit it and all observations agree. A third owner seeing the new value of the first and the old value of the second would force contradictory orders. A release ends a named resource or retention obligation. It never moves the logical update.

**Ports.** One owner uses each concrete endpoint at most once across all its cycles. Repeated references to the same argument-free value can share one observation. Argument-bearing references can share only when the source and port contract justify one invocation with identical arguments and the same logical observation. Two distinct reads at different addresses require distinct endpoints or a different operation. Mutually exclusive branches may share an endpoint when at most one use actually occurs. Aliases propagate pairwise exclusions, which need not be transitive. If a uses p, b uses p and q, and c uses q, export `a separate b @*` and `b separate c @*`. Leave a and c free. For a physically exclusive port, also exclude collisions across owners at the translated lag. Different owners can overlap subject to the stated service, timing and capacity restrictions.

**Initialization and independent work.** Use a distinguished initialization boundary, an initial abstract-state relation and activation conditions. A method invoking a child at offset d with fixed activation h needs a launch no earlier than max(0, h − d) after initialization, taking the maximum over required calls. Condition-based activation needs a guarantee at the required target. Reset quiescence includes relied-upon retention and service promises still outstanding after publication. Independent autonomous effects need a public event or an abstraction law that justifies hiding them. A delegated child completion is part of the enclosing owner.

### Naming the obligations that outlive a call

The following independent fragments use the same public event vocabulary. The first leaves latency L free for specialization. The second constrains enclosure. The third describes a retained return and a reset condition. The last two lines show optional private evidence for one physical realization. The source binding alone identifies the value to be carried.

```
schedule PipeStage(L)
  require L >= 1
  method run result +L publish +L
end

require run.publish <= owner(run).publish
require cycles(run.publish, owner(run).publish) in 0..2

method peek result +1 until next(peek.result) publish +2
require quiescent(retained, linkedReady) at reset

capture a.result as saved at +3
use saved for b.arg through b.sample_end
```

Here `next` means the earliest superseding event in the declared stream, with an exclusive upper bound. A capture must itself occur in the source window, and a supplier must prove that the saved copy survives until the final use. A named `release` can discharge a storage or port obligation later. No new atomic read is created.

### Where to put choices

Write `case mode` for a specialization, `when granted` for a conditional row and `order by view` to declare what can distinguish legal tie priorities. The last form chooses one priority per observation of the declared view. Use a constant view for static order. A mode can be kept entirely private when its public consequences can be summarized without that mode. Ports that can autonomously change public observations may name an independent `auto` event. Initialization has its own `init` boundary. An example activation clause is `require cycles(init, run.accept) >= 2`.

A wrapper library owns flattening, packing, naming, static wiring, pin polarity, protocol adaptation and typeclass selection. It supplies a checked mapping back to the same events, including value-only observations with no enable pin. A missing ready test requires a declared or established always-ready fact. Obligations to enable every cycle or whenever ready are stronger and must be retained. A scheduler library may select a recipe and introduce tracking state, registers or forwarding paths. The checker takes the selected realization and its evidence. It need not trust the search algorithm.

## Two module types and a partial recipe

**What can a caller rely on?** `ModuleAnnotations` is the public contract family. It names the existing typed interface, the parameters left open for specialization and the restrictions and promises that hold at each choice. It can mention public methods, autonomous events and initialization. A parent can use it without knowing any private rule, call site, arbitration state or physical storage choice. The separate functional specification still determines what a successful call means.

**What schedule did we select?** `ModuleSchedule` refers to the original body and one selected export. It records the selected contract of each child, owner and call timing, guarded participation, value dependencies, signal paths and a local policy. An owner is an atomic operation. A call site is a place in the source. A live call is an occurrence of that site associated with a particular owner. At clock 3, a new operation can enter the first stage while the owner from clock 0 starts the second stage.

**What can the designer leave open?** A `ScheduleRecipe` is a private input to specialization. It may constrain just the order of two rules or the distance between a result and a sample. Omitting a choice here leaves it to the scheduler. In a complete public contract, omitting a pair restriction promises the corresponding freedom. A supplied schedule must account for every required decision, even when a library supplies it.

The public contract and the recipe share four kinds of clauses. The names in a public clause must resolve entirely at the public boundary.

```
PlacementOf  left right lag allowedPlacements
Time         first relation second
Path         sourceSignal destinationSignal
Oblige       requireOrGuarantee protocolObligation
```

A static choice selects a whole group of clauses together. A runtime guard filters a clause for participating occurrences. A stateful controller can vary admission while retaining a fixed tie order. Allowing tie choices to vary too requires a declared observation that justifies each choice. A trace assembled after seeing future requests is insufficient.

**What stays separate?** The realization and its evidence connect a supplied schedule to actual behavior. A scheduler may introduce storage for outstanding invocations. Whether a one-slot FIFO may accept three outstanding enqueues is a question about the advertised admission and publication guarantees and their relation to the original operation. The representation can express the question without assuming the answer.

A standalone Haskell draft type-checks and exercises these distinctions. It remains a proposal for the compiler. The existing Lean theorems cover specified mathematical translations and examples. A complete translation of the new types and its soundness proof remain open.

## What crosses a hierarchy

### Retiming changes the offset, not the vocabulary

If parent A reaches a child at offset u and parent B reaches it at v, the child sees the parent lag plus v − u. A collision at child lag k therefore becomes parent lag k + u − v.

```
  step conflicts probe @3
  a conflicts b @-2
```

The first row describes a shared port used by step at +3 and by probe at +0. Delaying step’s internal use by one clock changes +3 to +4. The second describes a at +0 and b at +2. Both rows hide the port. A same-owner alias restriction can also apply at all lags. The two restrictions answer different questions.

### A child can know more than its parent

Suppose one local mode needs A before private rule H. Another needs H before B. Both permit the same public order B then A. The first mode can use B A H and the second H B A. A child forced to use one private priority for both modes would instead require A before B. That loses a public choice without changing any method.

Collect constraints across samples that really share a local priority. Check private feasibility, follow paths through hidden owners, and only then combine the public consequences for modes the parent cannot distinguish. Repeat at the next boundary. An earlier publication settles an order. Only equal cuts need a tie priority. Preserve same-owner exclusions before dropping any redundant owner-order edges.

The supplier’s exported rows must account for every possible call at its declared public observation. A caller may choose a permissible priority once per observation. A proof admitting different orders after seeing all inputs does not by itself give a causal scheduler. Static priority is the case with a single observation.

### Why groups belong in the basic syntax

A private rule between 1,024 sources and 1,024 sinks needs 2,048 internal comparisons. Hiding it forces 1,048,576 public pairs, even after removing every transitively redundant comparison. One row preserves exactly the same public priorities.

```
  sources before sinks
```

This example uses distinct owner slots. If callers can merge endpoints across that private rule, export `sources before sinks, separate` to preserve the barrier. A separate rule about a hidden endpoint may also survive. Grouping compresses real cases. It does not give a linear worst-case bound. Dense membership lists, many modes and many offsets still cost space.

## What is proved and what remains a proposal

**Placement.** The reader emits Lean declarations for the public timing and ordering rows. The Lean occurrence checker relates the candidate ordering to the row semantics given a complete list of live identities. The examples exercise grouping, conflicts, guards, signed offsets and FIFO specialization. The Pair example compares the selected rows against the emitted method table.

**Calls across clocks.** The checked prefix and drain theorems relate the supplied phase schedule to schedcheck’s legal calls on each tick. The caller must account for required calls and phase coverage. The timing example checks that a result at +3 can be used before native completion at +4 when a second stage takes two cycles and the parent publishes at +5.

**From calls to behavior.** A run must also meet the physical, admission and refinement premises. An external schedule can be checked without an atomic source. The row-to-footprint theorem supplies a way to prove atomicity. Prove that the rows exclude every unsupported placement, that the physical events implement the selected calls and that an isolated owner implements the source step. The [MkPair example](Scheduling.md#run-the-emitted-mkpair-methods-through-the-bridge) derives register accesses from emitted method programs and checks a supplied placement. For fixed site, interference and joint-order descriptions, the [horizon theorem](Scheduling.md#when-a-finite-inventory-is-complete) derives the full row table from signed lags between −L and L, where L bounds both event and publication offsets. The [Acc example](Scheduling.md#what-the-acc-contract-adds) generates all eight rows with the supplier's reset grouping rule.

**Schedule search.** The [scheduler guide](Scheduling.md) describes the executable Lean procedures for owner order, partial two-stage recipes and admission with a bounded history. Each procedure has a completeness theorem for its stated inputs. The selected implementation still needs to meet the public obligations.

**Fixed resource uses.** [Shared](Scheduling.md#share-a-scaler) covers resource and offset lists with one use per resource per tick. The checked procedures project conflicts, arbitrate requests and enumerate layouts for a repeating batch. Choosing a binding and specifying stronger service requirements remain separate decisions.

**Still proposed.** The complete textual grammar, a compiler importer, uniform generation of public guards from arbitrary hidden implementations, and a single checker for every protocol library are unfinished. The new syntax has not been run through the entire compiler corpus. The existing compiler evidence does not transfer by renaming its fields. General resource scheduling, hardware generation and multiple clock domains are separate projects.

There are four questions to ask in a review. Are the primitive calls legal? Does the richer implementation meet its advertised schedule? Does every externally observed behavior have an explanation in the original atomic rules? Which proved implication connects those claims? A correct two-cycle service can lack an atomic interpretation. An atomic implementation can miss its two-cycle deadline.

**The review test.** Pick an existing primitive or a desired specialization. Write its public restrictions and one caller that should pass and one that should fail. Look for a lost order, an unjustified new permission, a hidden name that leaked through, or a distinction that can safely disappear. Preserve the full set of legal choices when simplifying the notation.
