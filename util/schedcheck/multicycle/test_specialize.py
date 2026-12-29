"""Run the solver tests, or add --rtl for the complete toolchain regression."""
from itertools import product
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest

import emitted
from specialize import Binding, FAMILY, HERE, Provider, read_facts, solve as solve_with_profiles

NATIVE = "--native" in sys.argv
RTL = NATIVE or "--rtl" in sys.argv
for flag in ("--native", "--rtl"):
    if flag in sys.argv:
        sys.argv.remove(flag)


def graph(seed):
    return {"seed": seed, "calls": {"a": {"deq": "ab", "enq": "ba"},
                                   "b": {"deq": "ba", "enq": "ab"}}}


def solve(clients, pins):
    # Synthetic per-provider facts for the tool-free search tests. The live
    # tests obtain these from Bluetcl and the verified footprint pass.
    profiles = [Provider(d > 0, max(d-1, 0), max(d, 1)) for d in range(4)]
    return solve_with_profiles(clients, pins, profiles)


class Solver(unittest.TestCase):
    def test_choices(self):
        for seed in ("a", "b"):
            for gap in (1, 2, 3, 4):
                choices, _ = solve(graph(seed), {"ii": gap})
                expected = [Binding(age, 0, "ab", delay) if seed == "a"
                            else Binding(0, age, "ba", delay)
                            for age in range(1, min(gap, 3) + 1) for delay in range(2)]
                self.assertEqual(choices, expected)
            choices, _ = solve(graph(seed), {"ii": 1, "cut_response": True})
            self.assertEqual(choices, [expected[1]])

    def test_publication(self):
        chosen, _ = solve(graph("b"), {"b": 3, "publish": 4, "latency": 0, "ii": 3})
        self.assertEqual(chosen, [Binding(0, 3, "ba", 0)])
        _, bad = solve(graph("b"), {"b": 3, "publish": 1})
        self.assertEqual(bad["conflict"], {"b": 3, "publish": 1})
        self.assertIn("writeback at +2", bad["reasons"][0])

    def test_conflicts(self):
        for pins in [{"a": 1, "b": 1}, {"a": 0, "b": 0}, {"b": 2}, {"first": "ba"},
                     {"a": 2, "ii": 1}, {"cut_response": True, "latency": 0},
                     {"a": 4}, {"latency": 2}]:
            choices, explanation = solve(graph("a"), pins)
            self.assertFalse(choices)
            core = explanation["conflict"]
            self.assertTrue(core.items() <= pins.items())
            self.assertFalse(solve(graph("a"), core)[0])
            for key in core:
                self.assertTrue(solve(graph("a"), {k: v for k, v in core.items() if k != key})[0])
        self.assertIn("Cycle", solve(graph("a"), {"a": 1, "b": 1})[1]["reasons"][0])

    def test_discovery_requires_guards(self):
        with self.assertRaisesRegex(ValueError, "Readiness"):
            read_facts("child\ta\tOpenSlot\nchild\tb\tOpenSlot\nuse\ta\tdeq\taction\tRL_result_ab\n")


def simulate(path, report):
    """Independent timestamped queue scoreboard, including idle clocks."""
    params, selected = report["parameters"], report["selected"]
    n, seed = params["width"], params["seed"]
    mask = (1 << n) - 1
    subprocess.run(["iverilog", "-g2012", "-DBSV_NO_INITIAL_BLOCKS", f"-DW={n}",
                    "-s", "Bench", "-o", "sim", FAMILY / "Bench.v",
                    "mkTop.v", "mkA.v", "mkB.v"], check=True, cwd=path)
    text = subprocess.check_output(["vvp", "sim"], text=True, cwd=path)
    clocks = [line.split() for line in text.splitlines() if re.match(r"^\d+ ", line)]
    if len(clocks) != 64:
        raise AssertionError(text)
    for row in clocks:
        t, rst, offer, delta = map(int, row[:4])
        if not rst:
            live, previous = False, (0, 0, 0, 0)
            queues = {"a": [], "b": []}
            continue
        accepted, values = False, {"a": 0, "b": 0}
        if not live:
            queues[seed].append((t, params["value"]))
        elif offer and t - queues[seed][0][0] >= selected[seed]:
            accepted = True
            for q in (seed, "b" if seed == "a" else "a"):
                time, x = queues[q].pop()
                target = "b" if q == "a" else "a"
                if queues[target] or t - time < selected[q]:
                    raise AssertionError("illegal transfer")
                values[q] = x
                y = x + delta if q == "a" else ~x
                queues[target].append((t, y & mask))
        now = (accepted, accepted, values["a"], values["b"])
        expected = (live, accepted, *(previous if selected["latency"] else now))
        if tuple(map(int, row[4:])) != expected:
            raise AssertionError(f"clock {t}: {row[4:]} vs {expected}")
        live, previous = True, now


@unittest.skipUnless(RTL, "use --rtl for compiler, proof and simulation tests")
class Hardware(unittest.TestCase):
    def setUp(self):
        workspace = tempfile.TemporaryDirectory(prefix="exchange-")
        self.addCleanup(workspace.cleanup)
        self.work = Path(workspace.name)

    def build(self, name, *args, code=0):
        path = self.work / name
        job = subprocess.run([sys.executable, "-B", HERE / "specialize.py", "--out", path, *args],
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        self.assertEqual(job.returncode, code, job.stdout)
        report = json.loads((path / "manifest.json").read_text())
        self.assertTrue(report["selection_replayed"])
        return path, report

    def test_matrix(self):
        for seed, age, latency, layout in product("ab", (1, 2, 3), (0, 1), ("packed", "split")):
            name = f"{seed}-{age}-{latency}-{layout}"
            with self.subTest(binding=name):
                pins = ["--ii", str(age), "--seed", seed, "--storage", layout,
                        "--width", str((1, 5, 13)[age - 1]),
                        "--payload", "UInt" if seed == "b" else "Bit"]
                pins += ["--cut-response"] if latency else ["--latency", "0"]
                if age > 1:
                    pins += ["--age-" + seed, str(age), "--value", "19"]
                if NATIVE:
                    pins.append("--native")
                path, report = self.build(name, *pins)
                self.assertEqual(report["status"], "verified")
                checked = ["a", "b", "parent", "linked"]
                if NATIVE:
                    self.assertEqual(report["native"], "mkFlat")
                    checked.append("inline")
                self.assertEqual(report["rtl_checks"], [*checked, "ready"])
                method = report["contract"]["methods"]["exchange"]
                self.assertEqual((method["minimum_ii"], method["publish"]), (age, age - 1))
                self.assertTrue(report["contract"]["replayed"])
                self.assertEqual(len(report["choices"]), 1)
                self.assertEqual(report["graph"], graph(seed))
                simulate(path / "closed", report)
                print("checked", name, flush=True)

    def test_replay_and_replacement(self):
        inferred, report = self.build("inferred", "--ii", "1", "--cut-response")
        pinned, _ = self.build("pinned", "--first", "ab", "--age-a", "1",
                               "--age-b", "0", "--latency", "1")
        replacement, other = self.build("replacement", "--ii", "1", "--cut-response",
                                        "--no-data-ready")
        self.assertEqual(report["selected"], other["selected"])
        self.assertNotEqual(report["storage"], other["storage"])
        for file in ("mkA.v", "mkB.v", "mkTop.v", "facts.tsv"):
            self.assertEqual((inferred / "closed" / file).read_bytes(),
                             (pinned / "closed" / file).read_bytes())
        # A more restrictive buyer may rely on the absence of a path.
        # The compiler can conservatively report one for packed storage.
        if ["mkB", "enq_x", "RDY_deq"] in report["paths"]:
            _, restricted = self.build("restricted", "--ii", "1", "--no-data-ready",
                                       "--storage", "packed", code=2)
            self.assertEqual(restricted["status"], "unverified")
            self.assertIn("RDY_deq", restricted["error"])
        # Bind different providers beneath the original compiled parent.
        alt = replacement / "closed"
        self.assertNotEqual((inferred / "closed/mkB.v").read_bytes(), (alt / "mkB.v").read_bytes())
        shutil.copyfile(inferred / "closed/mkTop.v", alt / "mkTop.v")
        subprocess.run(["yosys", "-q", "-s", "check-linked.ys"], cwd=alt, check=True)
        subprocess.run(["yosys", "-q", "-s", "check-ready.ys"], cwd=alt, check=True)
        simulate(alt, other)

    def test_same_order_different_service(self):
        fast, offer_each_clock = self.build("fast", "--ii", "1", "--latency", "0")
        slow, offer_every_third = self.build("slow", "--age-a", "3", "--ii", "3",
                                             "--latency", "0", "--publish", "4")
        self.assertEqual(offer_every_third["contract"]["methods"]["exchange"]["publish"], 4)
        old, new = fast / "closed", slow / "closed"
        for file in ("facts.tsv", "mkTop.v", "mkB.v"):
            self.assertEqual((old / file).read_bytes(), (new / file).read_bytes())
        # The wiring and order still work. Reusing the grant guarantee is unsound.
        shutil.copyfile(new / "mkA.v", old / "mkA.v")
        simulate(old, offer_every_third)
        with self.assertRaisesRegex(AssertionError, "clock 2:"):
            simulate(old, offer_each_clock)
        job = subprocess.run(["yosys", "-s", "check-linked.ys"], cwd=old, capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn(b"proof did fail", job.stderr)

    def test_infeasible_and_residual(self):
        residual, report = self.build("residual", "--explore")
        self.assertEqual(len(report["choices"]), 6)
        self.assertFalse((residual / "closed").exists())
        failed, report = self.build("failed", "--age-a", "3", "--ii", "1", code=1)
        self.assertEqual(report["conflict"], {"a": 3, "ii": 1})
        self.assertEqual(report["status"], "infeasible-in-family")
        self.assertFalse((failed / "closed").exists())
        _, late = self.build("early", "--age-b", "3", "--seed", "b", "--publish", "1", code=1)
        self.assertEqual(late["conflict"], {"b": 3, "publish": 1})
        self.assertIn("writeback at +2", late["reasons"][0])
        # Reject an incomplete enumeration and an incorrect clock report independently.
        proof = residual / "proof/Selection.lean"
        library = emitted.proof_library(proof.parent)
        for target, replacement in [
                (r"def reported .*", "def reported : List Binding := []"),
                (r"theorem provider_facts .*",
                 "theorem provider_facts : (List.range 4).map providerClocks = [] := by decide")]:
            with self.subTest(target=target):
                source, count = re.subn(target, replacement, proof.read_text())
                self.assertEqual(count, 1)
                (proof.parent / "Mutated.lean").write_text(source)
                job = subprocess.run(["lean", "-j1", "Mutated.lean"], cwd=proof.parent,
                                     env={**os.environ, "LEAN_PATH": os.pathsep.join([".", str(library)])},
                                     capture_output=True, text=True)
                self.assertNotEqual(job.returncode, 0)
                self.assertIn("decide", job.stdout)

    def test_faults(self):
        path, _ = self.build("faults", "--ii", "1")
        rtl = path / "closed"
        top = rtl / "mkTop.v"
        source = top.read_text()
        faulty, count = re.subn(r"assign accepted\s*=[^;]*;", "assign accepted = 1'b0;", source)
        self.assertEqual(count, 1)
        top.write_text(faulty)
        job = subprocess.run(["yosys", "-s", "check-linked.ys"], cwd=rtl, capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn(b"proof did fail", job.stderr)
        top.write_text(source)
        gate = rtl / "MethodGuard.v"
        original = gate.read_text()
        disabled, changed = re.subn(r"assign allowed\[0\] = [^;]*;", "assign allowed[0] = 1'b0;",
                                    original)
        self.assertEqual(changed, 1)
        gate.write_text(disabled)
        job = subprocess.run(["yosys", "-s", "check-ready.ys"], cwd=rtl, capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn(b"proof did fail", job.stderr)
        gate.write_text(original)
        law = rtl / "SlotLaw.v"
        law.write_text(law.read_text().replace("(AGE == 0 && !full)", "!full"))
        job = subprocess.run(["yosys", "-s", "check-parent.ys"], cwd=rtl, capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn(b"logic loop", job.stdout + job.stderr)


if __name__ == "__main__":
    unittest.main()
