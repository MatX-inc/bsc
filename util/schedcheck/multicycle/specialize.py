#!/usr/bin/env python3
"""Discover the two-slot exchange with bsc, select a family member and rebuild."""
import argparse
from dataclasses import asdict, dataclass
from hashlib import sha256
from itertools import product
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

from surface import parse_schedule

HERE = Path(__file__).resolve().parent
FAMILY = HERE / "family"
FIFO = HERE / "examples/FIFO.sched"
CHILDREN = ("a", "b")
ORDERS = (("ab", "ba"), ("ba", "ab"))
PREFIX = "RL_result_"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def run(cwd, command, log):
    with (cwd / log).open("w") as output:
        result = subprocess.run(command, cwd=cwd, stdout=output, stderr=subprocess.STDOUT,
                                env={**os.environ, "LEAN_PATH": "."})
    if result.returncode:
        raise ValueError(f"{command[0]} failed, see {cwd / log}")


def read_facts(text):
    """Keep the observed graph. Reject any use outside the supported fragment."""
    facts = {kind: [] for kind in
             ("child", "use", "relation", "path", "rule", "execution", "blocker", "inline")}
    for line in text.splitlines():
        kind, *fields = line.split("\t")
        require(kind in facts, f"Unexpected Bluetcl output {line!r}")
        facts[kind].append(fields)
    require(len(facts["child"]) == 2 and set(dict(facts["child"])) == set(CHILDREN),
            "Expected two distinct slot occurrences")
    require(not facts["blocker"], "Unexpected arbitration")
    actions, guards = [], []
    for name, method, kind, owner in facts["use"]:
        require(name in CHILDREN and owner.startswith(PREFIX), "Unrecognized slot user")
        if kind == "action" and method in ("enq", "deq"):
            actions.append((name, method, owner[len(PREFIX):]))
        elif kind == "guard" and method in ("RDY_enq", "RDY_deq"):
            guards.append((name, method[4:], owner[len(PREFIX):]))
        else:
            raise ValueError(f"Unsupported use of {name}.{method} by {owner}")
    require(sorted(actions) == sorted(guards), "Readiness and action sites differ")
    seed = [q for q, method, owner in actions if owner == "prime" and method == "enq"]
    require(len(seed) == 1, "Expected exactly one initial enqueue")
    calls = {q: {} for q in CHILDREN}
    for q, method, owner in actions:
        if owner != "prime":
            calls[q][method] = owner
    require(len(actions) == 5 and calls == {"a": {"deq": "ab", "enq": "ba"},
                                           "b": {"deq": "ba", "enq": "ab"}},
            "Expected two opposing transfers with distinct owners")
    return facts, {"seed": seed[0], "calls": calls}


@dataclass(frozen=True)
class Binding:
    a: int
    b: int
    first: str
    latency: int

    def period(self):
        # After each accepted pair only the seeded slot holds a token.
        return max(self.a, self.b)


def domain():
    for a, b, order, latency in product(range(4), range(4), ORDERS, range(2)):
        yield Binding(a, b, order[0], latency)


def orders(graph):
    """Project each public row onto the two actual owners of a slot."""
    title, param, methods, rows, _, clock_param = parse_schedule(FIFO.read_text(), str(FIFO))
    require((title, param) == ("FIFO", "D") and set(methods) == {"enq", "deq"}
            and not clock_param and not any(r.guard for r in rows), "Unsupported FIFO contract")
    allowed = {}
    for q, sites in graph["calls"].items():
        for age in range(4):
            mode = "positive" if age else "0"
            allowed[q, age] = set()
            for order in ORDERS:
                calls = [(method, 0, order.index(owner)) for method, owner in sites.items()]
                if not any(row.violation(calls, mode, {}) for row in rows):
                    allowed[q, age].add(order[0])
    return allowed


def admits_pair(graph, binding):
    """Replay one pair from the primed occupancy. The pair restores it."""
    initial = {q: q == graph["seed"] for q in CHILDREN}
    full = initial.copy()
    order = next(order for order in ORDERS if order[0] == binding.first)
    for owner in order:
        for q, methods in graph["calls"].items():
            taking = methods["deq"] == owner
            if full[q] != taking:
                return False
            full[q] = not taking
    return full == initial


def matches(binding, requirements):
    fields = {**asdict(binding), "cut_response": binding.latency == 1}
    return all(binding.period() <= value if key == "ii" else fields[key] == value
               for key, value in requirements.items())


def explain(graph, allowed, legal, core, requested):
    # A cycle can involve both pins even if the initializer already rules
    # out one of them. Show the direct conflict as well as the minimal set.
    if all(q in requested and (q, requested[q]) in allowed for q in CHILDREN):
        a, b = (allowed[q, requested[q]] for q in CHILDREN)
        if len(a) == len(b) == 1 and a != b:
            x, y = next(iter(a)), next(iter(b))
            return f"Cycle: a requires {x} before {y}, b requires {y} before {x}"
    if "ii" in core:
        others = {k: v for k, v in core.items() if k != "ii"}
        period = min(b.period() for b in legal if matches(b, others))
        return f"The seeded slot needs {period} clocks before another accepted pair"
    if any(core.get(q, 0) > 3 for q in CHILDREN):
        return "The one-slot family offers minimum ages 0 through 3"
    if core.get("latency", 0) > 1:
        return "The caller offers response latencies 0 and 1"
    if "cut_response" in core:
        return "The zero-latency caller has input paths to responses. Cutting them requires 1."
    seed = graph["seed"]
    owner = graph["calls"][seed]["deq"]
    return (f"Prime fills {seed}, so {owner} must go first. The full slot needs "
            "dequeue first and the empty slot needs enqueue first.")


def solve(graph, requirements):
    allowed = orders(graph)
    legal = [b for b in domain()
             if all(b.first in allowed[q, getattr(b, q)] for q in CHILDREN)
             and admits_pair(graph, b)]
    choices = [b for b in legal if matches(b, requirements)]
    if choices:
        return choices, {}
    # Deletion gives a subset-minimal conflict, not necessarily the smallest.
    core = requirements.copy()
    for key in requirements:
        smaller = {k: v for k, v in core.items() if k != key}
        if not any(matches(b, smaller) for b in legal):
            core = smaller
    reason = explain(graph, allowed, legal, core, requirements)
    return [], {"conflict": core, "reasons": [reason]}


def top_source(args, binding=None, storage=None):
    """The discovery wrapper has no dependency on either provider body."""
    source = ["package Top;", "import Exchange::*;",
              "import Slots::*;" if binding else "import Proxy::*;",
              f"typedef {args.payload}#({args.width}) Payload;"]
    if binding:
        for q in CHILDREN:
            source += ["(* synthesize *)", f"module mk{q.upper()}(Slot#(Payload));",
                       f"    let slot <- mkSlot({getattr(binding, q)}, {storage == 'split'});",
                       "    return slot;", "endmodule"]
    source += ["(* synthesize *)", "module mkTop(Exchange#(Payload));"]
    for q in CHILDREN:
        provider = "mk" + q.upper() if binding else "mkOpenSlot"
        source.append(f"    Slot#(Payload) {q} <- {provider};")
    delay = binding.latency if binding else 0
    source += [f"    let result <- mkExchange(a, b, {args.seed == 'a'}, {args.value}, {delay});",
               "    return result;", "endmodule"]
    if binding and args.native:
        source += ["(* synthesize *)",
                   "module mkFlat#(Bool drive_offer, Payload drive_amount)(Results#(Payload));",
                   f"    let f <- mkInline(drive_offer, drive_amount, {binding.a}, {binding.b},",
                   f"                      {storage == 'split'}, {args.seed == 'a'}, {args.value}, {delay});",
                   "    return f;", "endmodule"]
    return "\n".join([*source, "endpackage", ""])


def elaborate(path, args, binding=None, storage=None):
    path.mkdir()
    for source in ("Exchange.bsv", "Slots.bsv" if binding else "Proxy.bsv"):
        shutil.copyfile(FAMILY / source, path / source)
    (path / "Top.bsv").write_text(top_source(args, binding, storage))
    run(path, ["bsc", "-u", "-verilog", "-elab", "-keep-fires", "-show-schedule",
               "-no-show-timestamps",
               "-g", "mkTop", "Top.bsv"], "compile.log")
    run(path, ["bluetcl", str(FAMILY / "inspect.tcl")], "facts.tsv")
    facts, graph = read_facts((path / "facts.tsv").read_text())
    require(graph["seed"] == args.seed, "Wrong initial enqueue")
    expected = {q: "mk" + q.upper() if binding else "OpenSlot" for q in CHILDREN}
    require(dict(facts["child"]) == expected, "Unexpected provider binding")
    rules = {"prime", "ab", "ba"}
    if binding and binding.latency:
        rules.add("capture")
    require(set(dict(facts["rule"])) == {PREFIX + r for r in rules}, "Unexpected rule set")
    return facts, graph


def check_realization(facts, graph, binding, args):
    execution = [owner.removeprefix(PREFIX) for owner, in facts["execution"]
                 if owner.startswith(PREFIX) and owner.removeprefix(PREFIX) in ORDERS[0]]
    require(tuple(execution) in ORDERS and execution[0] == binding.first,
            f"Compiler execution order differs from selected order: {execution}")
    if args.native:
        names = [owner for owner, in facts["inline"]]
        transfers = [owner.removeprefix("RL_f_result_") for owner in names
                     if owner in ("RL_f_result_ab", "RL_f_result_ba")]
        require(transfers == execution and names.count("RL_f_result_prime") == 1,
                "Inlined implementation changed the selected order")
    for q, methods in graph["calls"].items():
        order = sorted(methods, key=lambda m: execution.index(methods[m]))
        early, late = order
        expected = {(early, early, "C"), (late, late, "C"),
                    (early, late, "<R"), (late, early, ">R")}
        actual = {tuple(row) for name, *row in facts["relation"] if name == q}
        require(actual == expected, f"Method relations changed at {q}: {sorted(actual)}")
        paths = {(src, dst) for mod, src, dst in facts["path"] if mod == "mk" + q.upper()}
        allowed = {("EN_" + early, "RDY_" + late)}
        if early == "enq":
            allowed.update({("enq_x", "deq"), ("EN_enq", "deq")})
            if not args.no_data_ready:
                allowed.add(("enq_x", "RDY_deq"))
        require(paths and paths <= allowed,
                f"{q} cannot certify the requested path contract: {sorted(paths - allowed)}")
    if binding.latency:
        require(not any(mod == "mkTop" and target != "accepted" for mod, _, target in facts["path"]),
                "Registered responses have an input path")


def selection_proof(seed, request, choices, conflict):
    def flag(value):
        return str(value).lower()

    def recipe(pins):
        def optional(key):
            if key not in pins:
                return "none"
            value = pins[key] == "ab" if key == "first" else pins[key]
            return "some " + flag(value)

        values = [optional(key) for key in ("a", "b", "first", "latency", "ii")]
        values.append(flag(pins.get("cut_response", False)))
        return "⟨" + ", ".join(values) + "⟩"

    members = ", ".join(f"⟨{b.a}, {b.b}, {flag(b.first == 'ab')}, {b.latency}⟩" for b in choices)
    proof = f"""import ExchangeFamily
open Schedcheck.Multicycle.Exchange

def seedA := {flag(seed == 'a')}
def requested : Request := {recipe(request)}
def reported : List Binding := [{members}]

theorem complete : solutions seedA requested = reported := by decide

theorem checked (p : Binding) : p ∈ reported ↔ Meets seedA requested p := by
  rw [← complete, solutions_iff]
"""


    if not choices:
        core = conflict["conflict"]
        proof += f"""
def conflict : Request := {recipe(core)}
theorem impossible : ¬ ∃ p, Meets seedA requested p :=
  (impossible_iff _ _).mp complete
theorem conflict_empty : solutions seedA conflict = [] := by decide
"""
        for key in core:
            smaller = {k: v for k, v in core.items() if k != key}
            proof += f"theorem drop_{key} : solutions seedA {recipe(smaller)} ≠ [] := by decide\n"
    return proof


def check_selection(path, seed, request, choices, conflict):
    path.mkdir()
    for filename in ("ExchangeFamily.lean", "lean-toolchain"):
        shutil.copyfile(HERE / filename, path / filename)
    (path / "Selection.lean").write_text(selection_proof(seed, request, choices, conflict))
    for name in ("ExchangeFamily", "Selection"):
        run(path, ["lean", "-j1", "-DwarningAsError=true", "-o", name + ".olean",
                   name + ".lean"], name + ".log")
    run(path, ["leanchecker", "--verbose", "ExchangeFamily", "Selection"], "replay.log")


def arguments():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--out", required=True, type=Path, help="new output directory")
    p.add_argument("--payload", choices=("Bit", "UInt"), default="Bit")
    p.add_argument("--width", type=int, default=8)
    p.add_argument("--seed", choices=CHILDREN, default="a", help="initial destination")
    p.add_argument("--value", type=int, default=1, help="initial payload")
    p.add_argument("--age-a", dest="a", type=int, help="pin the minimum age in A")
    p.add_argument("--age-b", dest="b", type=int, help="pin the minimum age in B")
    p.add_argument("--first", choices=ORDERS[0], help="pin the first owner in each pair")
    p.add_argument("--ii", type=int, help="must serve offers this many clocks apart or farther")
    p.add_argument("--latency", type=int, help="exact clocks from grant to both results")
    p.add_argument("--cut-response", action="store_true", help="isolate responses from inputs")
    p.add_argument("--storage", choices=("packed", "split"), help="pin private storage")
    p.add_argument("--no-data-ready", action="store_true",
                   help="require no reported child enqueue data to ready path")
    mode = p.add_mutually_exclusive_group()
    mode.add_argument("--explore", action="store_true", help="retain every choice, stop before RTL")
    mode.add_argument("--emit-only", action="store_true", help="emit RTL without Yosys proof")
    mode.add_argument("--native", action="store_true",
                      help="also emit the inlined witness and check its .ba with schedcheck")
    args = p.parse_args()
    if args.width < 1 or args.value < 0 or args.value.bit_length() > args.width:
        p.error("positive width and a representable unsigned initial value required")
    for key in ("a", "b", "latency"):
        if getattr(args, key) is not None and getattr(args, key) < 0:
            p.error("ages and latency must be natural numbers")
    if args.ii is not None and args.ii < 1:
        p.error("II must be positive")
    return args


def specialize(args, out, report):
    requirements = {key: getattr(args, key) for key in ("a", "b", "first", "ii", "latency")
                    if getattr(args, key) is not None}
    if args.cut_response:
        requirements["cut_response"] = True
    report.update(parameters={k: getattr(args, k) for k in ("payload", "width", "seed", "value")},
                  requirements=requirements, no_data_ready=args.no_data_ready,
                  storage_pin=args.storage, domain={"ages": [0, 1, 2, 3], "latencies": [0, 1]})
    report["compiler"] = subprocess.check_output(["bsc", "-v"], text=True).splitlines()[0]
    opened, graph = elaborate(out / "open", args)
    report["graph"] = graph
    report["guards"] = dict(opened["rule"])
    choices, conflict = solve(graph, requirements)
    report.update(choices=list(map(asdict, choices)), **conflict)
    check_selection(out / "proof", graph["seed"], requirements, choices, conflict)
    report["selection_replayed"] = True
    if not choices:
        report["status"] = "infeasible-in-family"
        return 1
    if args.explore:
        report["status"] = "residual"
        return 0
    # Keep tie-breaking out of the contract. Only the chosen binding builds hardware.
    binding = choices[0]
    storage = args.storage or ("split" if args.no_data_ready else "packed")
    report.update(selected=asdict(binding), storage=storage)
    closed, actual = elaborate(out / "closed", args, binding, storage)
    require(actual == graph, "The selected elaboration changed the original calls")
    check_realization(closed, actual, binding, args)
    report["paths"] = closed["path"]
    report["execution"] = [x for x, in closed["execution"]]
    if args.emit_only:
        report["status"] = "emitted"
    else:
        from check_exchange import prove
        report["rtl_checks"] = prove(out / "closed", binding, storage, args, run)
        if args.native:
            shutil.copyfile(HERE / "lean-toolchain", out / "closed/lean-toolchain")
            run(out / "closed", ["schedcheck", "--check", "mkFlat.ba"], "native.log")
            report["native"] = "mkFlat"
            report["native_execution"] = [x for x, in closed["inline"]]
        report["status"] = "verified"
    return 0


def main():
    args = arguments()
    out = args.out.resolve()
    try:
        out.mkdir(parents=True, exist_ok=False)
    except OSError as error:
        print(f"Cannot create output directory: {error}", file=sys.stderr)
        return 2
    report = {}
    try:
        status = specialize(args, out, report)
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        report.update(status="unverified", error=str(error))
        status = 2
    inputs = [HERE / "specialize.py", HERE / "surface.py", FIFO, HERE / "ExchangeFamily.lean",
              HERE / "lean-toolchain", *sorted(FAMILY.glob("*.bsv")), FAMILY / "inspect.tcl"]
    if "rtl_checks" in report:
        inputs += [HERE / "check_exchange.py", FAMILY / "Check.v", FAMILY / "SlotLaw.v"]
    report["sources"] = {str(p.relative_to(HERE)): sha256(p.read_bytes()).hexdigest() for p in inputs}
    report["artifacts"] = {str(p.relative_to(out)): sha256(p.read_bytes()).hexdigest()
                           for p in sorted(out.rglob("*")) if p.suffix in (".v", ".bsv", ".ba",
                                                                          ".lean", ".tsv", ".ys")}
    (out / "manifest.json").write_text(json.dumps(report, indent=2, sort_keys=True) + "\n")
    print(report["status"], out / "manifest.json")
    for key in ("selected", "conflict", "reasons", "error"):
        if key in report:
            print(key, json.dumps(report[key], sort_keys=True))
    if args.explore:
        for choice in report.get("choices", []):
            print(json.dumps(choice, sort_keys=True))
    return status


if __name__ == "__main__":
    sys.exit(main())
