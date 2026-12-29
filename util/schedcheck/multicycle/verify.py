#!/usr/bin/env python3
"""Build and independently replay the standalone extension in a fresh directory."""
import argparse
from datetime import datetime, timezone
import json
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--receipt", type=Path, required=True, help="new JSON report")
    args = parser.parse_args()
    receipt = args.receipt.resolve()
    report = {"status": "RUNNING", "started": datetime.now(timezone.utc).isoformat()}
    with receipt.open("x") as out:
        json.dump(report, out, indent=2)
    try:
        with tempfile.TemporaryDirectory(prefix="schedcheck-multicycle-") as parent:
            work = Path(parent) / "project"
            subprocess.run([sys.executable, HERE / "prepare.py", "--out", work],
                           check=True)
            report["lean"] = subprocess.check_output(["lean", "--version"], cwd=work, text=True).strip()
            files = (work / "SOURCES.sha256").read_text().splitlines()
            report["sources"] = {file: digest for digest, file in (s.split("  ", 1) for s in files)}
            surface = (work / "SURFACE.sha256").read_text().splitlines()
            report["annotations"] = {file: digest for digest, file in (s.split("  ", 1) for s in surface)}
            expected = {name[:-5].replace("/", ".") for name in report["sources"]}
            run = subprocess.run(["make", "-j4", "check"], cwd=work, stdout=subprocess.PIPE,
                                 stderr=subprocess.STDOUT, text=True)
            lines = run.stdout.splitlines()
            if run.returncode:
                errors = [s for s in lines if "error" in s.lower()]
                raise RuntimeError("\n".join(errors[:12] + lines[-24:]))
            subprocess.run(["sha256sum", "--quiet", "-c", "SOURCES.sha256"], cwd=work, check=True)
            replayed = {s.removeprefix("replaying ") for s in lines if s.startswith("replaying ")}
            if replayed != expected:
                raise RuntimeError(f"Replay mismatch: {sorted(replayed ^ expected)}")
            report["replayed"] = sorted(replayed)
            report["audits"] = [s for s in lines if s.startswith("Audited ")]
            if not any(s.endswith("under Schedcheck.Multicycle") for s in report["audits"]):
                raise RuntimeError("Missing extension audit")
            report["status"] = "PASS"
            print(f"PASS: {len(expected)} modules compiled and replayed")
    except BaseException as exc:
        report.update(status="FAIL", error=str(exc))
        raise
    finally:
        report["finished"] = datetime.now(timezone.utc).isoformat()
        with tempfile.NamedTemporaryFile(dir=receipt.parent, mode="w", delete=False) as out:
            json.dump(report, out, indent=2)
            out.write("\n")
        Path(out.name).replace(receipt)


if __name__ == "__main__":
    main()
