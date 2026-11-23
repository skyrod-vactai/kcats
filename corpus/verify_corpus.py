#!/usr/bin/env python3
"""Verify all examples in corpus/golden_examples.jsonl against the kcats interpreter."""

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
KCATS_BIN = ROOT / "target" / "debug" / "kcats"
CORPUS_FILE = ROOT / "corpus" / "golden_examples.jsonl"


def main() -> int:
    if not KCATS_BIN.exists():
        print(f"Error: kcats binary not found at {KCATS_BIN}", file=sys.stderr)
        return 1

    lines = [line.strip() for line in CORPUS_FILE.read_text().splitlines() if line.strip()]
    passed = 0
    failed = 0

    for idx, line in enumerate(lines, 1):
        entry = json.loads(line)
        ex_id = entry["id"]
        code = entry["code"]
        expected = entry["output"].strip()

        res = subprocess.run(
            [str(KCATS_BIN), "-p", code],
            capture_output=True,
            text=True,
            timeout=15,
        )
        actual = res.stdout.strip()
        if actual == expected and res.returncode == 0:
            print(f"[PASS] {ex_id}")
            passed += 1
        else:
            print(f"[FAIL] {ex_id}")
            print(f"  Expected: {expected!r}")
            print(f"  Actual  : {actual!r}")
            failed += 1

    print(f"\nSummary: {passed}/{passed + failed} passed.")
    return 0 if failed == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
