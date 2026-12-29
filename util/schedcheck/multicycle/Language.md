# Writing a multicycle method contract

Start with the restrictions a caller needs to know. Keep the implementation's rule names, registers and pipeline stages private. A **schedule** describes the promises at a module boundary. A **recipe** constrains choices inside the module. A **selected schedule** fixes enough of those choices to check a particular realization.

Read [the full language proposal](Annotations.md) for protocols, paths, captures, symbolic families, rule recipes and hierarchy. See [the resolved types](ModuleSchedule.hs) for the public interface, recipe and selected schedule. The examples below run in the companion reader.

## Try one

An accumulator returns its final answer at clock 3, finishes updating at clock 4 and feeds a two-clock second stage. The parent promises an answer at clock 5. A client can start another step while an earlier one is in flight. Clearing the accumulator still conflicts through clock 4.

```
schedule Pipe
  method step sample +0 result +5 publish +5
  method clear publish +0

  step conflicts step
  step before step @1..*
  step conflicts clear @0..4
  step separate clear @*
  step before clear @5..*
  clear before step @1..*
  clear conflicts clear
  clear before clear @1..*
end

expect allow  [step@0] [step@1] [step@2]
expect reject [step@0] [clear@4]
expect allow  [step@0] [clear@5]
expect reject [clear@5] [step@0]
expect reject [step@0 clear@5]
```

Run `python3 surface.py examples/Pipe.sched`. The reader identifies the first violated row. For example, the second check reports `step conflicts clear @0..4`, the calls `step@0` and `clear@4`, and the signed lag `+4`.

Each bracket is one atomic owner. Brackets appear in the proposed **logical order**. The number after a method is its **physical acceptance clock**. Thus the last two lines test different mistakes. One reverses two owners that could otherwise share the publication clock. The other puts both calls inside one owner despite the separation rule. A repeated occurrence always has its own identity.

These examples check placements. They do not assume that the supplier is ready or that accepting three requests is implementable. Those are additional claims about the supplier. The [accumulator](examples/Acc.sched) and [scaler](examples/Scale.sched) supply the public clocks used by the timing test. The separate two-memory proof uses its own bank admission law.

## Read the rows

| Clause | What happens if both calls participate |
|---|---|
| Omitted | No extra pair restriction. In a complete native contract the supplier owes that freedom. |
| `a before b` | If owners differ, a's owner goes first. A joint owner remains possible. |
| `a before b, separate` | The owners differ and a's owner goes first. |
| `a separate b` | The owners differ. Either order remains possible. |
| `a together b` | Both calls must belong to one owner. Neither call forces the other to occur. |
| `a conflicts b` | This combination is forbidden. |

Reversing the two directed forms gives the other two of the eight possible placement sets. Rows accumulate. `a before {b, c}` orders a against each of b and c, leaving b versus c open. Within an owner every use of an observation has its original value. A physical delay cannot make a second use a new read.

**Lag** is right acceptance minus left acceptance. Omission means `@0`. Use `@-2`, `@0..4`, `@1..*` or `@*`. A same-clock self-SBR port can use `write separate write` for placement. `write conflicts write` is stricter. The native import must preserve argument sharing, grouping, method defaults and physical requirements.

**Timing** starts at successful acceptance. Use `method mac sample +0 result +3 through +3.end publish +4`. The final result can feed another call at +3 if its validity and the signal path permit the use. State hazards remain in force. Publication covers all updates. A retained output can last longer. The surface checks cycle bounds only. Unspecified sample and return roles depend on the original typed signature. Their default clocks are acceptance and publication respectively. Publication defaults to +0.

For an open publication clock use the [timing inference API](Scheduling.md#infer-issue-and-publication-clocks). The reader resolves a concrete contract. In [PairPlan](examples/PairPlan.sched), the parameter `D` specifies an observable completion requirement. The inference example can also take just the rows and derive the earliest feasible clocks.

## Specialize once, test many orders

[The FIFO](examples/FIFO.sched) selects one order for each value of D. The core of its declaration is

```
case D
  0
    enq before deq, separate
  positive
    deq before enq, separate
endcase
```

Try `expect allow D=0 [enq@0] [deq@0]` and `expect allow D=1 [deq@0] [enq@0]`. D selects a specialization. A `when shared` clause instead refers to a live Boolean supplied to an example as `shared=true` or `shared=false`. See [signed lag and guards](examples/Ports.sched). The full FIFO contract also has a head-age and capacity service law. The pair rows alone cannot tell whether the queue was empty.

## A private recipe

The following is design notation for the full proposal. Inside the parent, a names the existing accumulator call and b the scaler call.

```
recipe Pipe.step
  accept a at +0
  accept b at +3
  a.result < b.sample
  result = b.result
  publish at +5
end
```

The recipe leaves unrelated choices open. A parent still owes admission for b, protection against interference, valid data and a causal path at +3. It exports only the public Pipe contract. The [scheduler guide](Scheduling.md) shows how the Lean API infers both launches from the +5 requirement, derives the clear policy from the rows and proves the resulting circuit implements the atomic operations. The text reader rejects recipes and other unsupported clauses.

## What runs today

* A file contains one `schedule Name` or `schedule Name(D)`, method declarations, pair rows, `end` and optional `expect allow` or `expect reject` examples. Declare the methods before using them. Use `--` for comments. Clock offsets are nonnegative integers or the one natural parameter. Lag limits are signed integer literals. A static case has a zero arm and a positive arm. Each runtime guard has one Boolean value throughout a sample.
* `python3 surface.py examples/Pair.sched --lean pair-source` writes a readable Lean module. It preserves all rows and generates a theorem for each example. In the extension source directory, use `python3 prepare.py --schedule examples/Pair.sched --out pair-check` and then `make -C pair-check -j4 check` to verify it. The default project includes all examples. A prepared project is a source snapshot. Regenerate it after editing a .sched file.
* A custom Lean proof can import `Contract_Pair` and refer to `Schedcheck.Multicycle.Contract_Pair.contract`. The name comes from the schedule header. [The Pair example](examples/Pair.sched) uses the actual method names from schedcheck's fixture. Its placement comparison uses one common argument and admits a joint owner when at least one internal ordering works.
* The Python reader provides diagnostics and emits Lean. Lean checks the emitted clocks and example verdicts against the existing occurrence semantics. The reader itself has no translation proof. Checking the native contract, the actual implementation, and its atomicity requires additional evidence. The full language includes indexed families, paths, arbitrary guards, validity, readiness and protocol laws that this reader does not parse.
