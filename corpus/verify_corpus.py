#!/usr/bin/env python3
"""Verify all examples in corpus/golden_examples.jsonl against the kcats interpreter and corpus/lint.kcats."""

import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
KCATS_BIN = ROOT / "target" / "debug" / "kcats"
CORPUS_FILE = ROOT / "corpus" / "golden_examples.jsonl"
LINT_FILE = ROOT / "corpus" / "lint.kcats"


def run_lint(target_file: Path) -> str | None:
    prog = f"{json.dumps(str(target_file))} file-out slurp read\n{json.dumps(str(LINT_FILE))} file-out slurp read ▶️"
    res = subprocess.run(
        [str(KCATS_BIN), "-p", prog],
        capture_output=True,
        text=True,
        timeout=5,
    )
    if res.returncode != 0:
        return f"Linter crashed:\n{res.stderr}"
    out = res.stdout.strip()
    return None if out == "🔳" else out


def main() -> int:
    if not KCATS_BIN.exists():
        print(f"Error: kcats binary not found at {KCATS_BIN}", file=sys.stderr)
        return 1

    if LINT_FILE.exists():
        self_lint = run_lint(LINT_FILE)
        if self_lint:
            print(f"[FAIL] lint.kcats self-check:\n{self_lint}")
            return 1
        print("[PASS] lint.kcats (self-lint)")

    lines = [line.strip() for line in CORPUS_FILE.read_text().splitlines() if line.strip()]
    passed = 0
    failed = 0

    for line in lines:
        entry = json.loads(line)
        ex_id = entry["id"]
        code = entry["code"]
        expected = entry["output"].strip()

        res = subprocess.run(
            [str(KCATS_BIN), "-p", code],
            capture_output=True,
            text=True,
            timeout=5,
        )
        actual = res.stdout.strip()

        lint_issues = None
        if LINT_FILE.exists():
            with tempfile.NamedTemporaryFile("w", suffix=".kcats", delete=True) as tf:
                tf.write(code)
                tf.flush()
                lint_issues = run_lint(Path(tf.name))

        if actual == expected and res.returncode == 0 and lint_issues is None:
            print(f"[PASS] {ex_id}")
            passed += 1
        else:
            print(f"[FAIL] {ex_id}")
            if actual != expected or res.returncode != 0:
                print(f"  Expected: {expected!r}")
                print(f"  Actual  : {actual!r}")
            if lint_issues is not None:
                print(f"  Lint    :\n{lint_issues}")
            failed += 1

    print(f"\nSummary: {passed}/{passed + failed} passed (execution + idiom lint).")
    return 0 if failed == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
