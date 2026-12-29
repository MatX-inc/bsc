"""Regressions for the reader. The emitted Lean examples are tested by make check."""
from pathlib import Path
import unittest

from surface import compile_text

EXAMPLES = Path(__file__).resolve().parent / "examples"
REG = """schedule R
method rd
method wr
rd before wr
end
expect allow [rd@0] [wr@0]
"""


class Reader(unittest.TestCase):
    def test_no_silent_defaults(self):
        for old, new, message in [
            ("before wr", "before typo", "undeclared"),
            ("before wr", "before wr @+3..-1", "empty lag"),
            ("method rd", "method rd result +3 publish +2", "inconsistent"),
            ("method rd", "method rd result +1 through +0.end publish +2", "inconsistent"),
            ("method rd", "method wr", "duplicate"),
            ("before", "unknown", "unsupported"),
            ("allow", "reject", "unexpected order"),
            ("before wr", "before wr when busy", "bind exactly"),
            ("rd before wr", "guarantee ready wr always", "unsupported"),
            ("method rd", "method rd publish +D", "unbound"),
            ("before wr", "before wr @-2..-1 when flag", "bind exactly"),
        ]:
            with self.subTest(new=new), self.assertRaisesRegex(ValueError, message):
                compile_text(REG.replace(old, new))

    def test_both_orientations_and_omission(self):
        for op, joint, forward, reverse in [
            ("", True, True, True), ("before", True, True, False),
            ("before copy, separate", False, True, False),
            ("separate", False, True, True), ("conflicts", False, False, False),
            ("together", True, False, False)
        ]:
            row = "" if not op else "rd " + op.replace("copy", "wr") + ("" if "," in op else " wr")
            for sample, yes in zip(("[rd@0 wr@0]", "[rd@0] [wr@0]", "[wr@0] [rd@0]"),
                                   (joint, forward, reverse)):
                probe = "expect " + ("allow " if yes else "reject ") + sample
                _, code = compile_text(REG.split("rd before")[0] + row + "\nend\n" + probe)
                self.assertIn("theorem order_", code)

    def test_all_examples_emit(self):
        files = sorted(EXAMPLES.glob("*.sched"))
        self.assertGreaterEqual(len(files), 7)
        for path in files:
            with self.subTest(path=path.name):
                name, code = compile_text(path.read_text())
                self.assertEqual(name, "Contract_" + path.stem)
                self.assertEqual(code.count("theorem order_"), path.read_text().count("expect "))


if __name__ == "__main__":
    unittest.main()
