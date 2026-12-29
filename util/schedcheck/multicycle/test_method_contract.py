"""Unit tests, plus real bsc / Lean / Yosys regression with --rtl."""
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
from types import SimpleNamespace
import unittest

import emitted
from method_contract import SOURCES, parse_pins

RTL = "--rtl" in sys.argv
if RTL:
    sys.argv.remove("--rtl")


class Input(unittest.TestCase):
    def test_pins(self):
        args = SimpleNamespace(module="meter", publish=3, latency=None, ii=None,
                               pin=["peek.latency=0", "add.ii=3"])
        self.assertEqual(parse_pins(args), {"peek": {"latency": 0}, "add": {"ii": 3, "publish": 3}})
        for invalid in ("peek.width=4", "clear.ii=3", "add.publish=2", "peek.ii=-1"):
            args.pin = [invalid]
            with self.assertRaises(ValueError):
                parse_pins(args)

    def test_emitted_order(self):
        text = ("namespace MkTest\nabbrev nM : Nat := 2\n"
                "/-- exported as a synthesized child (test), in order: z, a.\n")
        self.assertEqual(emitted.interface("MkTest", text), ["z", "a"])
        for bad in (text.replace("z, a", "a, a"), text.replace("2", "1"), text.replace("in order", "")):
            with self.assertRaises(ValueError):
                emitted.interface("MkTest", bad)


@unittest.skipUnless(RTL, "requires --rtl")
class Hardware(unittest.TestCase):
    def setUp(self):
        area = tempfile.TemporaryDirectory(prefix="method-check-")
        self.addCleanup(area.cleanup)
        self.work = Path(area.name)

    def build(self, name, subject, *params, expect="verified"):
        path = self.work / name
        job = subprocess.run([sys.executable, "-B", SOURCES.parent / "method_contract.py",
                              "--out", path, "--module", subject, *params], text=True,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.assertEqual(job.returncode, 0 if expect == "verified" else 1, job.stdout)
        info = json.loads((path / "manifest.json").read_text())
        self.assertEqual(info["status"], expect)
        self.assertTrue(info["contract"]["replayed"])
        if expect == "verified":
            self.assertEqual(info["rtl_checks"], ["reset", "step"])
        else:
            self.assertFalse((path / "MethodGuard.v").exists())
        return path, info["contract"]

    def test_meter(self):
        path, free = self.build("default", "meter")
        pinned, late = self.build("pinned", "meter", "--publish", "4", "--latency", "1",
                                  "--ii", "3", "--pin", "peek.ii=1")
        self.assertEqual((path / "MkMeter.lean").read_bytes(), (pinned / "MkMeter.lean").read_bytes())
        add, peek = (free["methods"][k] for k in ("add", "peek"))
        self.assertEqual((add["minimum_ii"], peek["minimum_ii"]), (3, 1))
        self.assertEqual(add["reads"], peek["reads"])
        self.assertEqual(peek["writes"], [])
        self.assertEqual(add["writes"], add["reads"])
        self.assertNotEqual(free["rows"], late["rows"])
        extra = [3, add["index"], peek["index"]]
        self.assertEqual(late["bans"], [*free["bans"], extra])
        # A different public row fails in the kernel, even if no RTL is touched.
        proof = path / "Use.lean"
        changed, count = re.subn(r"theorem exact_rows : .*? := by decide",
                                 "theorem exact_rows : useContract.rows.length = 0 := by decide",
                                 proof.read_text(), flags=re.S)
        self.assertEqual(count, 1)
        (path / "Mutated.lean").write_text(changed)
        lib = emitted.proof_library(path)
        job = subprocess.run(["lean", "-j1", "Mutated.lean"], cwd=path, text=True,
                             env={**os.environ, "LEAN_PATH": os.pathsep.join([".", str(lib)])},
                             capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn("decide", job.stdout)

    def change_peek(self, name, replacement):
        path = self.work / name
        path.mkdir()
        (path / "Client.bsv").write_bytes((SOURCES / "Client.bsv").read_bytes())
        original = (SOURCES / "Bodies.bsv").read_text()
        target = "peek;\n        return count;"
        self.assertEqual(original.count(target), 1)
        (path / "Bodies.bsv").write_text(original.replace(target, replacement))
        return path

    def test_guarded_body(self):
        # This compiles, but a row-only gate cannot promise this guard.
        path = self.change_peek("guarded", "peek if (count != 0);\n        return count;")
        with self.assertRaisesRegex(ValueError, "MkMeter has no verified register adapter"):
            emitted.extract(path, "MkMeter")
        self.assertTrue((path / "MkMeter.olean").is_file())
        self.assertIn("walk decode", (path / "MkMeterMethods.log").read_text())
        self.assertFalse((path / "MethodGuard.v").exists())

    def test_changed_body(self):
        # Keep both methods and all clocks. A constant peek has zero
        # sites, so the padded table key must not create an add/peek veto.
        path = self.change_peek("stateless-read", "peek;\n        return 17;")
        names, library = emitted.extract(path, "MkMeter")
        timing = {"add": (2, 1, None), "peek": (0, 0, None)}
        use = emitted.verify(path, "MkMeter", names, library, timing, {})
        self.assertEqual(use["methods"]["peek"]["reads"], [])
        update = use["methods"]["add"]["index"]
        self.assertEqual(use["bans"], [[1, update, update], [2, update, update]])

    def test_rigid(self):
        path, free = self.build("default", "fixed")
        _, same = self.build("matching", "fixed", "--ii", "3", "--publish", "2", "--latency", "1")
        self.assertEqual(free, same)
        self.assertIn("theorem native_image", (path / "Use.lean").read_text())
        self.assertEqual((path / "FixedCounter.v").read_bytes(), (SOURCES / "FixedCounter.v").read_bytes())
        # An earlier physical ready pulse must invalidate the inferred gate.
        rtl = path / "FixedCounter.v"
        rtl.write_text(rtl.read_text().replace("busy <= 2;", "busy <= 1;"))
        job = subprocess.run(["yosys", "-s", "compare.ys"], cwd=path, capture_output=True)
        self.assertNotEqual(job.returncode, 0)
        self.assertIn(b"proof did fail", job.stderr)

    def test_independent_refusals(self):
        path, report = self.build("two", "meter", "--ii", "2", "--pin", "peek.latency=1",
                                  expect="refused")
        self.assertEqual({r.split(":")[0] for r in report["reasons"]}, {"peek", "add"})
        proof = (path / "Use.lean").read_text()
        add = report["methods"]["add"]["index"]
        peek = report["methods"]["peek"]["index"]
        self.assertIn(f"theorem no_scheduler_{add}", proof)
        self.assertIn(f"theorem refused_{peek}", proof)

    def test_refusals(self):
        cases = [("fixed", "--publish", "3", "fixed publication at +2"),
                 ("fixed", "--ii", "2", "at least 3 clocks"),
                 ("meter", "--publish", "1", "precedes writeback at +2"),
                 ("meter", "--pin", "peek.latency=1", "peek: latency 1"),
                 ("meter", "--pin", "peek.ii=0", "at least 1 clock")]
        for i, (subject, flag, value, reason) in enumerate(cases):
            with self.subTest(subject=subject, pin=value):
                path, report = self.build(f"bad{i}", subject, flag, value, expect="refused")
                self.assertIn(reason, report["reasons"][0])
                proof = (path / "Use.lean").read_text()
                self.assertIn("theorem no_gate_", proof)
                if flag == "--ii":
                    self.assertIn("theorem too_close_", proof)
                    self.assertIn("theorem blocked_", proof)
                    self.assertIn("theorem no_scheduler_", proof)
                    self.assertIn("same clock", report["reasons"][0])
                    self.assertEqual(report["methods"]["step"]["witness"], 0)


if __name__ == "__main__":
    unittest.main()
