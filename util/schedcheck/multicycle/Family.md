# Specializing two FIFO instances

[Exchange.bsv](family/Exchange.bsv) has two rules. Rule `ab` takes a token
from A and puts the token plus a runtime amount into B. Rule `ba` takes
from B and puts the bitwise complement into A. Both slots start empty.
The first clock after synchronous reset puts one token in the slot named
by `--seed`. The two transfers must commit together on an accepted offer.

The client specifies service and composition requirements. The search
returns every supported static binding. A build selects one of them,
specializes [the same FIFO body](family/Slots.bsv) twice and compiles the
original rules again. This is a standalone experiment using ordinary
Bluespec, Bluetcl, Python and Lean. It adds no compiler flag.

## Try it

Run from this directory with Python 3.10 or newer, matching `bsc` and
`bluetcl` on PATH, and Lean as specified in [lean-toolchain](lean-toolchain).
The default hardware checks use Yosys. The optional native proof needs
this branch’s `schedcheck`. The regression also needs Icarus Verilog and
`vvp`. Each output directory must be new.

```sh
work=$(mktemp -d)
python3 -B specialize.py --out "$work/options" --explore
python3 -B specialize.py --out "$work/ring" --ii 1 --cut-response
python3 -B specialize.py --out "$work/mirror" --seed b --width 13 --payload UInt \
    --value 19 --ii 1 --latency 0 --no-data-ready
python3 -B specialize.py --out "$work/slow" --age-a 3 --ii 3
python3 -B specialize.py --out "$work/inline" --native --ii 1 --latency 0
```

The default seed is A. The open problem has six solutions. The second
command forces A to age 1 and B to age 0, with `ab` first and one response
register. The third reverses the directions. The fourth command permits two
response latencies. In a tie the driver takes the first binding in the
reported enumeration. No optimization criterion is implied.

| Input | Meaning |
| --- | --- |
| `--payload Bit\|UInt`, `--width N` | Ordinary payload type and positive numeric width. |
| `--seed a\|b`, `--value N` | Static initial destination and representable payload. |
| `--age-a D`, `--age-b D` | Pin the minimum age of each stored item at dequeue. The finite family offers 0 through 3. |
| `--first ab\|ba` | Pin the logical order of the two co-firing owners. |
| `--ii K` | Require acceptance on every offer at least K clocks after priming or the preceding offer in that workload, including equality. K must be positive. |
| `--latency L` | Require both results exactly L clocks after acceptance. L is 0 or 1. |
| `--cut-response` | Forbid combinational input paths to the two response values and their valid pulses. The grant remains immediate. |
| `--storage packed\|split` | Bind both private representations, either one tagged register or separate payload and valid registers. |
| `--no-data-ready` | Require the compiler to report no path from a child's enqueue data to a ready output. This selects split storage by default. A pinned provider still needs a path check. |

An offer is a Boolean and an amount presented together. Only `accepted`
commits work. Refused offers leave the token in place while its age advances.
The outputs `firedAB` and `firedBA` mark valid responses, which may appear
on a later clock. Reset discards the token and any pending response.
II measures service under the stated workload. The design may also
serve denser traffic when the token is eligible.

### Why the order is forced

With A full, the first transfer must take from A. A positive age puts
dequeue before enqueue in [FIFO.sched](examples/FIFO.sched). This allows
A to accept its replacement after `ab` frees the slot. B must receive and
forward in this same clock, so B needs age 0 and enqueue before dequeue.
After `ba`, A holds the new token and B is empty again. A delay of D in A
costs D clocks between successful pairs. A response register can cut the
output path without slowing that recurrence.

Pinning both ages to 1 forces opposite edges between the two owners.
Pinning A to age 3 with II 1 admits an order but fails service. Both
commands below return exit status 1.

```sh
python3 -B specialize.py --out "$work/cycle" --age-a 1 --age-b 1
python3 -B specialize.py --out "$work/traffic" --age-a 3 --ii 1
```

An infeasible report applies only to this one-token workload, these
orders, the one-slot family and the two response layouts. It includes
a subset-minimal conflict with the initializer and co-firing requirement
held fixed. A direct cycle involving both pins can coexist with a smaller
conflict because the initial state already fixes the first move. Failure
to compile or certify a binding gives `unverified` and status 2. A missing
proof says nothing about the existence of another implementation.

## What is checked

1. **Discovery.** The first build imports [Proxy.bsv](family/Proxy.bsv).
   Bluetcl reads the actual instance, rule, action and ready uses from
   `open/mkTop.ba`. The proxy permits both calls to survive compilation.
   Its scheduling decisions, paths and Verilog are disposable. The driver
   recognizes this particular unconditionally paired caller and rejects
   unfamiliar use graphs. It cannot recover general guarded call semantics
   or aliases from a method-use summary.
2. **Family.** The Python search applies the same parsed rows used for Lean
   generation. There are 64 candidates before checking rows, priming, timing
   and pins. [ExchangeFamily.lean](ExchangeFamily.lean) proves the independent
   enumeration exact for the stated contract. Each run writes and replays
   `proof/Selection.lean`, checking the entire list. For a conflict it also
   checks emptiness and every single deletion from the reported subset.
3. **Composition.** [ExchangeRows.lean](ExchangeRows.lean) relates the
   positive and zero branches of the generated rows to the order test for
   all ages. Its `build` theorem uses the abstract [service
   proof](ExchangeService.lean). For any payloads, transfer functions and
   conforming providers, every finite reply history after priming has a
   serial explanation. Every offer in a properly spaced history succeeds.
   For a nonempty request type, `grants_iff` proves the converse as well.
   A single offer after K − 1 idle clocks witnesses failure when the seeded
   slot's age exceeds K. The provider replacement theorem allows different
   private state types.
   This is the logical grant history before response buffering.
4. **Realization.** The second build imports the selected providers and
   repeats the call query. The driver checks the call graph, owner order,
   method relations and reported path bounds. Use `closed/mkTop.v`,
   `closed/mkA.v` and `closed/mkB.v` together. The manifest records choices,
   dependencies and file hashes. `--emit-only` stops before RTL proofs.
5. **RTL.** [The Yosys scripts](check_exchange.py) expose state witnesses
   on an in-memory copy. They prove the invariant after an active-low reset
   edge and from any clock satisfying it to the next. Inputs are arbitrary.
   Each FIFO is checked against [SlotLaw.v](family/SlotLaw.v) for legal
   enables, including idle readiness and results when ready. The original
   parent is checked first with those laws substituted, then with both
   concrete children. [Check.v](family/Check.v) checks the token, clocks
   remaining, enables, arguments, readiness at use, grants and both timed
   responses. These are synchronous two-state proofs for the emitted width,
   reset convention and selected instance. The simulator additionally
   exercises uninitialized invalid payloads.

6. **Native witness.** With `--native` the second pass also inlines both
   providers behind plain input ports and emits `closed/mkFlat.ba`. The
   driver compares the named execution order, runs `schedcheck --check`
   on that file and checks the inline Verilog against the same token
   recurrence. It also tests that priming and transfer guards require
   opposite values of the live bit, even in unreachable states. The
   generated `MkFlat.top` theorem takes operator and disjointness hypotheses.
   This proof covers the inline witness. The native checker on this branch
   cannot close the separate method-driven paths and returned-value uses
   across these FIFO boundaries.

The Lean and Verilog service descriptions are independently written.
Agreement of those descriptions, faithful extraction of the original
rules, compiler correctness and translation into the SAT problem remain
outside the Lean theorem. A successful RTL check applies to one binding.
The fixed caller, known method names and private register taps make this
an experiment in specialization, with no general open-module evaluator.

## Regression

```sh
python3 -B -m unittest test_surface test_specialize.Solver
python3 -B test_specialize.py --rtl -v
# Include the inline hardware and native proof for every binding.
python3 -B test_specialize.py --native -v
python3 -B verify.py --receipt "$work/replay.json"
```

The hardware regression checks both orientations, each positive age, both
response latencies and both storage layouts. It compares inferred and
pinned elaborations, replaces both providers under one compiled parent,
and runs a timestamped queue scoreboard. Increasing the seeded age from
1 to 3 leaves the parent Verilog and the Bluetcl facts unchanged. The
scoreboard and the original II-1 proof both reject the slower child under
the old service requirement. Fault injections cover a lost
grant, a spurious combinational path and an incomplete solution list.
The full Lean replay separately audits the dependencies of the generic
composition theorem. The temporary example outputs can be removed once
the results have been inspected.
