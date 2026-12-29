"""Read a public .sched example, explain each order and emit Lean checks."""
import argparse
from dataclasses import dataclass
from pathlib import Path
import re

NAME = r"[A-Za-z][A-Za-z0-9_]*"
CLOCK = rf"\+([0-9]+|{NAME})"
SELECT = rf"(?:{NAME}|\{{{NAME}(?:\s*,\s*{NAME})*\}})"
METHOD = re.compile(rf"method ({NAME})(?: sample {CLOCK})?(?: result {CLOCK}"
                    rf"(?: through {CLOCK}\.end)?)?(?: publish {CLOCK})?")
PAIR = re.compile(rf"({SELECT}) (before|conflicts|separate|together) ({SELECT})(,\s*separate)?"
                  rf"(?: @(\*|[+-]?\d+(?:\.\.(?:[+-]?\d+|\*))?))?(?: when ({NAME}))?")
MASK = {"before": ("before",), "before, separate": ("before", "separate"),
        "together": ("before", "after"), "separate": ("separate",),
        "conflicts": ("before", "after", "separate")}


def need(test, reason):
    if not test:
        raise ValueError(reason)


def bounds(text):
    if text == "*":
        return None, None
    lo, _, hi = (text or "0").partition("..")
    lower = int(lo)
    upper = None if hi == "*" else int(hi) if hi else lower
    need(upper is None or lower <= upper, "empty lag range")
    return lower, upper


def option(value):
    return "none" if value is None else f"some ({value})"


def array(items):
    return "[" + ", ".join(items) + "]"


@dataclass
class Rule:
    source: str
    lhs: list
    rhs: list
    restrictions: tuple
    lo: int | None
    hi: int | None
    guard: str | None
    branch: str | None

    def lean(self):
        def ports(names):
            return array(".m_" + n for n in names)

        guard = f'.signal "{self.guard}"' if self.guard else ".always"
        return ("{ lhs := " + ports(self.lhs) + ", rhs := " + ports(self.rhs) +
                ", restrictions := " + array("." + k for k in self.restrictions) +
                ", lag := ⟨" + option(self.lo) + ", " + option(self.hi) +
                "⟩, guard := " + guard + " }")

    def violation(self, calls, mode, view):
        if self.branch and self.branch != mode or self.guard and not view[self.guard]:
            return None
        for i, (a, start, left) in enumerate(calls):
            for j, (b, end, right) in enumerate(calls):
                if i == j or a not in self.lhs or b not in self.rhs:
                    continue
                lag = end - start
                if self.lo is not None and lag < self.lo or self.hi is not None and lag > self.hi:
                    continue
                forbidden = "separate" if left == right else "before" if left > right else "after"
                if forbidden in self.restrictions:
                    return f"{self.source}  ({a}@{start}, {b}@{end}, lag {lag:+d})"
        return None


def parse_schedule(text, label="<input>"):
    """Parse public rows once for specialization and Lean generation."""
    methods, rules, probes = {}, [], []
    clock_param = False
    title = param = branch = None
    phase = "header"
    for number, raw in enumerate(text.splitlines(), 1):
        line = " ".join(raw.split("--", 1)[0].split())
        if not line:
            continue
        try:
            if phase == "header":
                header = re.fullmatch(rf"schedule ({NAME})(?:\(({NAME})\))?", line)
                need(header, "expected schedule Name or schedule Name(D)")
                title, param = header.groups()
                phase = "body"
                continue
            if phase == "tests":
                need(line.startswith("expect "), "expected an order example after end")
                probes.append((number, line))
                continue
            if line == "end":
                need(branch is None, "missing endcase")
                need(methods, "declare all public methods, including independent ones")
                phase = "tests"
                continue
            if param and line == f"case {param}":
                need(branch is None, "nested case is unsupported")
                branch = "waiting"
                continue
            if line == "0" and branch == "waiting":
                branch = "0"
                continue
            if line == "positive" and branch == "0":
                branch = "positive"
                continue
            if line == "endcase" and branch == "positive":
                branch = None
                continue
            need(branch != "waiting", "expected 0 then positive arms")
            m = METHOD.fullmatch(line)
            if m:
                need(branch is None, "declare method clocks outside the case")
                name, sample, result, end, publish = m.groups()
                need(name not in methods, f"duplicate method {name}")
                if param and param in (sample, result, end, publish):
                    clock_param = True

                def clock(x):
                    if x is None:
                        return None
                    if x == param:
                        return "d"
                    need(x.isdigit(), f"unbound clock {x}")
                    return str(int(x))

                a, r, e, p = (clock(v) for v in (sample, result, end, publish or "0"))
                for x, y in ((a, p), (r, p), (r, e)):
                    if x is not None and y is not None and "d" not in (x, y):
                        need(int(x) <= int(y), f"inconsistent method clocks for {name}")
                methods[name] = f"⟨{option(a)}, {option(r)}, {option(e)}, {p}⟩"
                continue
            pair = PAIR.fullmatch(line)
            need(pair, f"unsupported or malformed clause '{line}'")
            left, op, right, sep, lag, guard = pair.groups()
            need(not sep or op == "before", "only before takes the ', separate' modifier")
            lhs, rhs = re.findall(NAME, left), re.findall(NAME, right)
            for key in lhs + rhs:
                need(key in methods, f"undeclared method {key}")
            need(not guard or guard != param, "static parameter used as a runtime guard")
            lo, hi = bounds(lag)
            rules.append(Rule(line, lhs, rhs, MASK[op + (", separate" if sep else "")],
                              lo, hi, guard, branch))
        except ValueError as err:
            raise ValueError(f"{label}:{number}: {err}") from err
    need(phase == "tests", f"{label}: missing schedule or end")
    return title, param, methods, rules, probes, clock_param


def compile_text(text, label="<input>", explain=False):
    """Return an auditable Lean module. Unknown clauses fail closed."""
    title, param, methods, rules, probes, clock_param = parse_schedule(text, label)
    name = "Contract_" + title
    binder, arg = (" (d : Nat)", " d") if param else ("", "")
    cb, ca = (binder, arg) if clock_param else ("", "")
    out = ["import PublicSchedule", "", "namespace Schedcheck.Multicycle." + name, "",
           "inductive Method where", *["  | m_" + n for n in methods], "  deriving DecidableEq", "",
           f"def clock{cb} : Method → MethodClock"]
    out += [f"  | .m_{key} => {v}" for key, v in methods.items()]
    out += ["", f"theorem valid{cb} (m : Method) : (clock{ca} m).WellFormed := by",
            "  cases m <;> simp [clock, MethodClock.WellFormed]", "",
            f"def contract{binder} : PublicSchedule Method String where",
            "  clock := clock" + ca, "  wellFormed := valid" + ca]

    def arm(mode):
        return "[" + ",\n     ".join(r.lean() for r in rules if r.branch in (None, mode)) + "]"

    if any(r.branch for r in rules):
        out += ["  rows := if d = 0 then", "    " + arm("0"), "  else", "    " + arm("positive")]
    else:
        need(not param or clock_param, f"{label}: unused parameter {param}")
        out.append("  rows := " + arm(None))
    for number, line in probes:
        try:
            out.extend(probe(number, line, methods, rules, param, explain))
        except ValueError as err:
            raise ValueError(f"{label}:{number}: {err}") from err
    out += ["", "end Schedcheck.Multicycle." + name, ""]
    return name, "\n".join(out)


def probe(number, line, methods, rules, param, explain):
    head, sep, tail = line.partition("[")
    need(sep, "give each owner a bracketed group of calls")
    fields = head.split()
    need(len(fields) >= 2 and fields[1] in {"allow", "reject"}, "expected allow or reject")
    options = {}
    for field in fields[2:]:
        key, _, value = field.partition("=")
        need(key not in options and value, f"invalid or duplicate binding {field}")
        options[key] = value
    arg, mode = "", None
    if param:
        value = options.pop(param, "")
        need(value.isdigit(), f"bind {param} to a natural number")
        arg, mode = " " + str(int(value)), "0" if int(value) == 0 else "positive"
    guards = {r.guard for r in rules if r.guard}
    need(set(options) == guards and all(v in ("true", "false") for v in options.values()),
         f"bind exactly these Boolean guards to true or false: {sorted(guards)}")
    tail = "[" + tail
    groups, calls = [], []
    while tail:
        group = re.match(r"\[([^\[\]]+)\]", tail)
        need(group, "expected [method@clock ...] per owner, in logical order")
        entries = []
        for item in group[1].split():
            port, _, time = item.partition("@")
            need(port in methods and time.isdigit(), f"unknown call or invalid clock: {item}")
            calls.append((port, int(time), len(groups)))
            entries.append(f"(.m_{port}, {int(time)})")
        need(entries, "empty owner")
        groups.append(array(entries))
        tail = tail[group.end():].strip()
    view = {k: v == "true" for k, v in options.items()}
    reason = next((hit for r in rules if (hit := r.violation(calls, mode, view))), None)
    if explain:
        print(f"line {number}: {line}  →  " + ("reject by " + reason if reason else "allow"))
    need((fields[1] == "reject") == bool(reason), "unexpected order verdict: " + (reason or "allowed"))
    pred = " || ".join('g == "' + g + '"' for g in sorted(view) if view[g])
    test = f"(fun g => {pred})" if pred else "(fun _ => false)"
    truth = "true" if fields[1] == "allow" else "false"
    return ["", "-- " + line, f"theorem order_{number} : checkOrder (contract{arg}).rows",
            f"    {array(groups)} {test} = {truth} := by decide"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("schedule", type=Path)
    parser.add_argument("--lean", type=Path, help="output directory for the Lean module")
    args = parser.parse_args()
    try:
        name, code = compile_text(args.schedule.read_text(), str(args.schedule), True)
        if args.lean:
            args.lean.mkdir(exist_ok=True, parents=True)
            with (args.lean / (name + ".lean")).open("x") as stream:
                stream.write(code)
        else:
            print("Preview only. Run the Lean build to verify the elaborated contract.")
    except (OSError, ValueError) as err:
        parser.error(str(err))


if __name__ == "__main__":
    main()
