"""Connect register-only, synthesized schedcheck children to the method contract."""
from hashlib import sha256
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
TEMPLATE = HERE / "RegisterAdapter.lean.in"


def interface(module, source):
    """Use the exported method order, including the compiler's permutation."""
    if not re.fullmatch(r"Mk[A-Za-z0-9_]+", module) or f"namespace {module}\n" not in source:
        raise ValueError(f"unexpected emitted module {module!r}")
    match = re.search(r"as a synthesized child [^\n]+in order: ([^\n]+)\.\n", source)
    if not match:
        raise ValueError(f"{module} requires a synthesized child with exported method names")
    names = match.group(1).split(", ")
    if len(set(names)) != len(names) or any(
            not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", name) for name in names):
        raise ValueError(f"unsupported exported names for {module}")
    if f"abbrev nM : Nat := {len(names)}\n" not in source:
        raise ValueError(f"inconsistent method count for {module}")
    return names


def adapter(module, source):
    names = interface(module, source)
    cases = " ∨ ".join(f"m = {i}" for i in range(len(names)))
    branches = " | ".join(["rfl"] * len(names))
    proof = (f"have all : {cases} := by revert m; decide\n"
             f"  rcases all with {branches}")
    return (TEMPLATE.read_text().replace("@MODULE@", module)
            .replace("@CASES@", proof).replace("@CASES2@", proof.replace("\n", "\n    ")))


def run(path, command, log, library=None):
    env = {**os.environ, "LEAN_NUM_THREADS": "1"}
    if library is not None:
        env["LEAN_PATH"] = os.pathsep.join([".", str(library)])
    with (path / log).open("w") as output:
        job = subprocess.run(command, cwd=path, env=env, stdout=output, stderr=subprocess.STDOUT)
    if job.returncode:
        detail = (path / log).read_text().strip().splitlines()
        raise ValueError(f"{command[0]} failed, see {path / log}: " + " ".join(detail[:3]))
    return (path / log).read_text()


def proof_library(path):
    """Build just the transitive imports of the method checker, once per input digest."""
    import prepare
    modules = {}

    def add(name):
        if name in modules or name.split(".")[0] in {"Init", "Lean", "Std"}:
            return
        file = Path(name.replace(".", "/") + ".lean")
        places = [HERE / file, prepare.LIB / file, prepare.ROOT / prepare.THEORY / file]
        sources = [p for p in places if p.is_file()]
        if len(sources) != 1:
            raise ValueError(f"expected one source for Lean module {name}")
        raw = sources[0].read_bytes()
        for dep in sorted(set(prepare.IMPORT.findall(raw.decode()))):
            add(dep)
        modules[name] = raw

    for root in (*sorted(prepare.NATIVE), "MethodRigid", "RegisterBody", "ExchangeFamily"):
        add(root)
    version = subprocess.check_output(["lean", "--version"], cwd=HERE)
    manifest = "".join(f"{sha256(buf).hexdigest()}  {name.replace('.', '/')}.lean\n"
                       for name, buf in modules.items())
    key = sha256(version + manifest.encode()).hexdigest()
    root = Path(os.environ.get("SCHEDCHECK_CACHE", Path.home() / ".cache" / "schedcheck"))
    root = root.expanduser().resolve() / "method-proofs"
    root.mkdir(parents=True, exist_ok=True)
    lib = root / key
    if not lib.is_dir():
        with tempfile.TemporaryDirectory(dir=root) as work:
            stage = Path(work) / "build"
            stage.mkdir()
            shutil.copyfile(HERE / "lean-toolchain", stage / "lean-toolchain")
            for name, buf in modules.items():
                base = name.replace(".", "/")
                source = stage / (base + ".lean")
                source.parent.mkdir(parents=True, exist_ok=True)
                source.write_bytes(buf)
                flags = [] if name in prepare.NATIVE else ["-DwarningAsError=true"]
                run(stage, ["lean", "-j1", *flags, "-o", base + ".olean", base + ".lean"],
                    name + ".log", stage)
            run(stage, ["leanchecker", "--verbose", *modules], "replay.log", stage)
            try:
                stage.rename(lib)
            except OSError:
                if not lib.is_dir():
                    raise
    (path / "library.sha256").write_text(manifest)
    return lib


def check(path, name, library, *, generated=False):
    flags = [] if generated else ["-DwarningAsError=true"]
    run(path, ["lean", "-j1", *flags, "-o", name + ".olean", name + ".lean"],
        name + ".log", library)


def extract(path, module):
    """Check the synthesized child, with no assumptions about its method order."""
    run(path, ["bsc", "-u", "-verilog", "-elab", "-no-show-timestamps", "Client.bsv"],
        "compile.log")
    run(path, ["schedcheck", "-o", "MkClient.lean", "mkClient.ba"], "extract.log")
    source = (path / (module + ".lean")).read_text()
    names = interface(module, source)
    child = module[0].lower() + module[1:]
    hierarchy = (path / "extract.log").read_text()
    if f" {child} path A" not in hierarchy or "assumed leaf" in hierarchy:
        raise ValueError(f"{module} requires a checked synthesized child")
    (path / (module + "Methods.lean")).write_text(adapter(module, source))
    shutil.copyfile(HERE / "lean-toolchain", path / "lean-toolchain")
    library = proof_library(path)
    check(path, module, library, generated=True)
    try:
        check(path, module + "Methods", library)
    except ValueError as exc:
        raise ValueError(f"{module} has no verified register adapter. This pass requires total, "
                         f"straight-line register methods and no autonomous state changes. {exc}") from exc
    return names, library


def option(n):
    return "none" if n is None else f"some {n}"


def setup(module, names, timing, requests):
    """Elaboration picks implementation clocks. Uses only supply optional pins."""
    if set(timing) != set(names) or not set(requests) <= set(names):
        raise ValueError(f"method names do not match the emitted interface {names}")
    times, pins = [], []
    for name in names:
        w, l, f = timing[name]
        q = requests.get(name, {})
        if not set(q) <= {"publish", "latency", "ii"} or any(
                type(n) is not int or n < 0 for n in [w, l, *q.values(), *([] if f is None else [f])]):
            raise ValueError(f"invalid timing for {name}")
        times.append(f"⟨{w}, {l}, {option(f)}⟩")
        pins.append("⟨" + ", ".join(option(q.get(k)) for k in ("publish", "latency", "ii")) + "⟩")
    return f"""import {module}Methods
open Schedcheck.Multicycle.MethodBody Schedcheck.Multicycle.{module}Methods

def timing (m : Name) : Timing := ([{', '.join(times)}] : List Timing).getD m.val {{}}
def pins (m : Name) : Request := ([{', '.join(pins)}] : List Request).getD m.val {{}}
def useContract := contract timing pins
"""


# The executable pass proposes data. A second file checks the complete gate
# image or an actual failing method by kernel reduction before exporting RTL.
DISPLAY = """
def reason : Option Refusal → List Nat
  | none => []
  | some (.beforeWriteback a b) => [1,a,b]
  | some (.fixedPublication a b) => [2,a,b]
  | some (.wrongLatency a b) => [3,a,b]
  | some (.shortInterval a b) => [4,a,b]

def bound : Option Int → String
  | none => "null"
  | some n => toString n

def code : Multicycle.Annotations.Restriction → Nat
  | .separate => 0
  | .before => 1
  | .after => 2

def main : IO Unit := do
  let c := useContract
  for m in c.names do
    IO.println [(c.timing m).writeback, c.publication m, c.latency m, c.interval m, c.pattern.minII m]
    IO.println ((c.access m).reads.map Fin.val)
    IO.println ((c.access m).writes.map Fin.val)
    IO.println (reason (c.failure m))
  if c.accepts then
    IO.println c.rows.length
    for row in c.rows do
      let some l := Multicycle.Annotations.Horizon.Line.read? row
        | throw (IO.userError "unsupported row shape")
      IO.println s!"[{l.lhs.val},{l.rhs.val},{bound l.lag.lo},{bound l.lag.hi},{l.bans.map code}]"
    match c.hardware with
    | none => IO.println "unbounded"
    | some rom =>
      IO.println rom.depth
      IO.println (rom.disabled.map Fin.val)
      IO.println (rom.bans.map fun (d,x,y) => [d,x.val,y.val])
"""


def _decode(lines, names):
    methods = {}
    failures = []
    for i, name in enumerate(names):
        writeback, pub, latency, ii, minimum = json.loads(next(lines))
        reads, writes, failure = [json.loads(next(lines)) for _ in range(3)]
        methods[name] = dict(index=i, reads=reads, writes=writes, writeback=writeback,
                             publish=pub, latency=latency, ii=ii, minimum_ii=minimum)
        if failure:
            failures.append((name, *failure))
    report = {"methods": methods}
    if not failures:
        rows = []
        for _ in range(int(next(lines))):
            lhs, rhs, lo, hi, codes = json.loads(next(lines))
            rows.append(dict(lhs=names[lhs], rhs=names[rhs], lo=lo, hi=hi,
                             restrictions=[("separate", "before", "after")[k] for k in codes]))
        report["rows"] = rows
        depth = next(lines)
        if depth == "unbounded":
            raise ValueError("the generated bans have no finite ready history")
        report.update(depth=int(depth), disabled=json.loads(next(lines)), bans=json.loads(next(lines)))
    if next(lines, None) is not None:
        raise ValueError("unexpected output after the method report")
    return report, failures


def inspect(path, code, names, library):
    (path / "Inspect.lean").write_text(code + DISPLAY)
    result = run(path, ["lean", "-j1", "--run", "Inspect.lean"], "Inspect.log", library)
    try:
        return _decode(iter(result.splitlines()), names)
    except (StopIteration, IndexError, TypeError, ValueError) as error:
        raise ValueError(f"invalid method report in {path / 'Inspect.log'}") from error


def explanation(name, tag, ask, actual, method=None):
    reason = f"{name}: " + {
        1: f"publish +{ask} precedes writeback at +{actual}",
        2: f"publish +{ask} conflicts with the fixed publication at +{actual}",
        3: f"latency {ask} requested, this implementation responds at +{actual}",
        4: f"II {ask} requested, the emitted footprint requires at least {actual} clock"
           + ("s" if actual != 1 else ""),
    }[tag]
    if tag == 4 and ask > 0:
        cell = "the token" if method is None else "register " + str(method["witness"])
        writeback = actual - 1 if method is None else method["writeback"]
        if ask == writeback:
            reason += f". At +{ask} the next issue reads {cell} before writeback in the same clock"
        else:
            reason += f". The next issue reads {cell} at +{ask} before writeback at +{writeback}"
    return reason


def row_literal(row, methods):
    lhs = methods[row["lhs"]]["index"]
    rhs = methods[row["rhs"]]["index"]
    lo, hi = (("none" if n is None else f"some ({n})") for n in (row["lo"], row["hi"]))
    bans = ", ".join("." + x for x in row["restrictions"])
    return f"some ⟨{lhs},{rhs},⟨{lo},{hi}⟩,[{bans}]⟩"


def certificate(module, report, failures):
    proof = "\nset_option maxHeartbeats 4000000\n"
    for m in report["methods"].values():
        i = m["index"]
        proof += f"""
theorem facts_{i} :
    (useContract.access {i}).reads.map Fin.val = {m['reads']} ∧
    (useContract.access {i}).writes.map Fin.val = {m['writes']} ∧
    (useContract.timing {i}).writeback = {m['writeback']} ∧
    useContract.publication {i} = {m['publish']} ∧ useContract.latency {i} = {m['latency']} ∧
    useContract.interval {i} = {m['ii']} ∧ useContract.pattern.minII {i} = {m['minimum_ii']} := by decide
"""
    if failures:
        tags = ["", "beforeWriteback", "fixedPublication", "wrongLatency", "shortInterval"]
        for name, tag, ask, actual in failures:
            i = report["methods"][name]["index"]
            proof += f"""
theorem why_{i} : useContract.failure {i} = some (.{tags[tag]} {ask} {actual}) := by decide
theorem refused_{i} : ¬ useContract.Meets {i} := useContract.refused why_{i}
theorem no_gate_{i} {{V : Type}} (ops : {module}.Ops V) (E : Modular.EqC V)
    (u : {module}.St → Nat → V) (arg : Nat → V) :
    ¬ ∃ g, useContract.gate = some g ∧
      useContract.Verified (bodies ops E u timing pins) arg g :=
  useContract.no_implementation (bodies ops E u timing pins) arg {i} why_{i}
"""
            if tag == 4 and ask > 0:
                method = report["methods"][name]
                cell = min(set(method["reads"]) & set(method["writes"]))
                method["witness"] = cell
                proof += f"""
theorem conflict_{i} :
    {ask} ≤ (useContract.timing {i}).writeback ∧
    ({cell} : Cell) ∈ (useContract.access {i}).writes ∧
    ({cell} : Cell) ∈ (useContract.access {i}).reads := by decide
theorem too_close_{i} : {ask} < useContract.pattern.minII {i} :=
  (useContract.short_iff {i} {ask} (by decide)).mpr
    ⟨conflict_{i}.1,{cell},conflict_{i}.2⟩
theorem blocked_{i} : Multicycle.Annotations.RowGate.passes useContract.rows (fun _ => false)
    useContract.idle (twoOffers {i} {ask}) ({ask}+1) = false := by decide
theorem no_scheduler_{i} : ¬ useContract.CanServe {i} {ask} :=
  useContract.refute_pair {i} {ask} blocked_{i}
"""
        return proof + "theorem impossible : useContract.accepts ≠ true := by decide\n"
    rows = ",\n    ".join(row_literal(r, report["methods"]) for r in report["rows"])
    bans = ", ".join(f"({d},{x},{y})" for d, x, y in report["bans"])
    return proof + f"""
def rom : Image Name := ⟨{report['depth']}, {report['disabled']}, [{bans}]⟩
theorem accepted : useContract.accepts = true := by decide
theorem exact_rows : useContract.rows.map Multicycle.Annotations.Horizon.Line.read? =
    [{rows}] := by decide
theorem exact_table : useContract.hardware = some rom := by decide

theorem checked {{V : Type}} [Inhabited V] (ops : {module}.Ops V) (E : Modular.EqC V)
    (u : {module}.St → Nat → V) (lv : {module}.Leaves V ops.toB) (sub : {module}.Subs V)
    (sk : (j : {module}.I) → ({module}.implK ops lv sub j).U) (hy : {module}.Hyps ops E)
    (arg : Nat → V) : Bound ops E u lv sub sk timing pins arg rom :=
  certified ops E u lv sub sk hy timing pins arg accepted exact_table
"""


def verify(path, module, names, library, timing, requests, *, binding=None, extra=""):
    code = binding if binding is not None else setup(module, names, timing, requests)
    report, failures = inspect(path, code, names, library)
    proof = certificate(module, report, failures)
    (path / "Use.lean").write_text(code + proof + ("" if failures else extra))
    check(path, "Use", library)
    modules = [module, module + "Methods"]
    if binding is not None:
        modules += ["Selection", "ExchangeRows"]
    run(path, ["leanchecker", "--verbose", *modules, "Use"], "replay.log", library)
    report["replayed"] = True
    if failures:
        report["reasons"] = [explanation(*f, report["methods"][f[0]]) for f in failures]
    return report


def guard(report):
    """One request port. Bit (d-1)*N+x records a grant of x at age d."""
    n = len(report["methods"])
    width = max(1, (n - 1).bit_length())
    depth = report["depth"]
    bits = max(1, depth * n)
    lines = [
        "// Generated from Use.lean, theorem exact_table.",
        "module MethodGuard(input CLK, RST_N, valid,",
        f"                   input [{width-1}:0] method_id,",
        "                   output ready, grant,",
        f"                   output {'reg ' if depth else ''}[{bits-1}:0] history);",
        f"   wire [{n-1}:0] allowed, grants;",
    ]
    for i in range(n):
        vetoes = [f"history[{(age-1)*n+x}]" for age, x, y in report["bans"] if y == i]
        condition = "1'b0" if i in report["disabled"] else (
            "~(" + " | ".join(vetoes) + ")" if vetoes else "1'b1")
        lines += [f"   assign allowed[{i}] = (method_id == {width}'d{i}) && {condition};"]
    lines += ["   assign ready = RST_N && |allowed;",
              "   assign grant = valid && ready;",
              f"   assign grants = allowed & {{{n}{{grant}}}};"]
    if depth:
        shift = "grants" if depth == 1 else f"{{history[{bits-n-1}:0], grants}}"
        lines += ["   always @(posedge CLK)",
                  "     if (!RST_N) history <= 0;", f"     else history <= {shift};"]
    else:
        lines.append("   assign history = 0;")
    return "\n".join([*lines, "endmodule", ""])
