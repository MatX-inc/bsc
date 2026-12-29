#!/usr/bin/env python3
"""Build and check ready-only uses of the meter or fixed counter."""
import argparse
from hashlib import sha256
import json
from pathlib import Path
import re
import shutil
import subprocess
import sys

import emitted

SOURCES = Path(__file__).resolve().parent / "methods"
# Supplier implementation facts, one method at a time. Each tuple is
# (writeback, response delay, optional immutable publication offset).
SUBJECTS = {
    "meter": ("MkMeter", "add", {"add": (2, 1, None), "peek": (0, 0, None)}),
    "fixed": ("MkFixedBody", "step", {"step": (2, 1, 2)}),
}


def parse_pins(args):
    _, main, timing = SUBJECTS[args.module]
    pins = {}
    for field in ("publish", "latency", "ii"):
        value = getattr(args, field)
        if value is not None:
            pins.setdefault(main, {})[field] = value
    for text in args.pin:
        match = re.fullmatch(r"([a-zA-Z0-9_]+)\.(publish|latency|ii)=([0-9]+)", text)
        if not match or match[1] not in timing:
            raise ValueError(f"expected METHOD.FIELD=N for {', '.join(timing)}, got {text!r}")
        method, field, n = match.groups()
        if field in pins.setdefault(method, {}):
            raise ValueError(f"duplicate constraint on {method}.{field}")
        pins[method][field] = int(n)
    if any(n < 0 for fields in pins.values() for n in fields.values()):
        raise ValueError("clocks must be natural numbers")
    return pins


def meter_sources(out, use):
    def enable(i):
        if i in use["disabled"]:
            return "1'b0"
        taps = [f"!log[{2*(d-1)+x}]" for d, x, y in use["bans"] if y == i]
        return " && ".join(taps) or "1'b1"

    names = use["methods"]
    values = {"BITS": 2 * use["depth"]}
    for name in ("peek", "add"):
        i = names[name]["index"]
        key = name.upper()
        values.update({key: i, key + "_MASK": 1 << i, "ALLOW_" + key: enable(i)})
    for name in ("mkMeterReady.v", "CheckMeter.v"):
        template = (SOURCES / (name + ".in")).read_text()
        for key, value in values.items():
            template = template.replace("@" + key + "@", str(value))
        (out / name).write_text(template)


def comparison(subject):
    if subject == "meter":
        top, files = "mkMeterReady", "mkMeter.v MethodGuard.v mkMeterReady.v"
        spec, harness = "CheckMeter", "CheckMeter.v"
        probes = ["rename body.count tapState", "rename gate.history tapPast",
                  "expose tapState tapPast can_add can_peek pending operand"]
    else:
        top, files = "FixedCounter", "FixedCounter.v"
        spec, harness = "CheckFixed", "MethodGuard.v mkFixedBody.v CheckFixed.v"
        probes = ["expose count buffered busy"]
    sat = "sat -verify -seq 2 -prove-skip 1 -prove ok 1 -show-ports"
    return "\n".join([f"read_verilog -DBSV_NO_INITIAL_BLOCKS {files}",
                      f"hierarchy -check -top {top}", "proc", "flatten",
                      f"select -module {top}", *probes, "select -clear",
                      f"read_verilog -DBSV_NO_INITIAL_BLOCKS {harness}",
                      f"prep -top {spec} -flatten", "check -assert",
                      sat + " -set-at 1 RST_N 0", sat + " -set-at 1 ok 1", ""])


# The fixed block has one busy counter and accepts again three clocks
# after a grant. This is an independent description of the controller
# under test. The public rows and guard still come from the emitted body.
FIXED_PROOF = """
open Multicycle.ValueFlow.Composition

def controller : Gate Name := ⟨fun _ => true, 2, fun _ _ _ => true⟩
theorem native_image : image useContract.names controller = rom := by decide
theorem supported : useContract.rigidOK controller = true := by decide

theorem retain {V : Type} (ops : MkFixedBody.Ops V) (E : Modular.EqC V)
    (u : MkFixedBody.St → Nat → V) (arg : Nat → V) (xs : Multicycle.ValueFlow.Delay.Stream Name)
    (n : Nat) : useContract.Published (bodies ops E u timing pins) arg (grant controller xs) n :=
  ((useContract.rigid controller (bodies ops E u timing pins) arg supported).2 xs n).1
"""


def build(out, subject, requests, report):
    module, _, timing = SUBJECTS[subject]
    for filename in ("Client.bsv", "Bodies.bsv"):
        shutil.copyfile(SOURCES / filename, out / filename)
    names, library = emitted.extract(out, module)
    use = emitted.verify(out, module, names, library, timing, requests,
                         extra=FIXED_PROOF if subject == "fixed" else "")
    report["contract"] = use
    if "reasons" in use:
        report.update(status="refused", reasons=use["reasons"])
        return 1
    (out / "MethodGuard.v").write_text(emitted.guard(use))
    if subject == "meter":
        meter_sources(out, use)
    else:
        for filename in ("FixedCounter.v", "CheckFixed.v"):
            shutil.copyfile(SOURCES / filename, out / filename)
    (out / "compare.ys").write_text(comparison(subject))
    emitted.run(out, ["yosys", "-Q", "-s", "compare.ys"], "compare.log")
    report.update(status="verified", rtl_checks=["reset", "step"])
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--module", choices=SUBJECTS, required=True)
    parser.add_argument("--out", type=Path, required=True, help="new output directory")
    for field in ("publish", "latency", "ii"):
        parser.add_argument("--" + field, type=int, help="pin on add (meter) or step (fixed)")
    parser.add_argument("--pin", action="append", default=[], help="METHOD.FIELD=N")
    args = parser.parse_args()
    out = args.out.resolve()
    try:
        requests = parse_pins(args)
        out.mkdir(parents=True)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    report = dict(module=args.module, requested=requests)
    try:
        code = build(out, args.module, requests, report)
    except (OSError, ValueError, subprocess.CalledProcessError) as exc:
        report.update(status="unverified", error=str(exc))
        code = 2
    report["artifacts"] = {p.name: sha256(p.read_bytes()).hexdigest() for p in sorted(out.iterdir())
                           if p.suffix in (".bsv", ".ba", ".v", ".lean", ".ys", ".sha256")}
    (out / "manifest.json").write_text(json.dumps(report, indent=2, sort_keys=True) + "\n")
    print(report["status"], out / "manifest.json")
    for name, method in report.get("contract", {}).get("methods", {}).items():
        print(name, json.dumps(method, sort_keys=True))
    for reason in report.get("reasons", []):
        print(reason)
    if "error" in report:
        print(report["error"], file=sys.stderr)
    return code


if __name__ == "__main__":
    sys.exit(main())
