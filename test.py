#!/usr/bin/env python3
"""End-to-end test runner for latc_llvm.

* "good" programs must compile, link with the runtime and print exactly the
  contents of the matching .output file (stdin is fed from .input if present);
* "bad" programs must be rejected by the compiler (stderr starts with ERROR).

Run from the repository root after `make`. Exits with status 1 if any test fails.
"""
import os
import subprocess
import sys

GOOD_DIRS = [
    "examples/good", "examples/good/basic", "examples/good/arrays",
    "examples/good/virtual", "examples/extensions/arrays1",
    "examples/extensions/objects1", "examples/extensions/objects2",
    "examples/extensions/struct",
]
BAD_DIRS = ["examples/bad", "examples/bad/semantic"]
PROGRAM = "./program"


def cleanup(file_path):
    for ext in (".ll", ".bc"):
        path = file_path[: -len(".lat")] + ext
        if os.path.exists(path):
            os.remove(path)


def run_good(file_path):
    """Return None on success, or a short failure reason."""
    compile_process = subprocess.run(["./latc_llvm", file_path], capture_output=True, text=True)
    if not compile_process.stderr.startswith("OK"):
        return "compiler rejected a valid program:\n" + compile_process.stderr.strip()

    bc_file_path = file_path[: -len(".lat")] + ".bc"
    clang_process = subprocess.run(["clang", bc_file_path, "-o", PROGRAM], capture_output=True, text=True)
    if clang_process.returncode != 0:
        return "clang failed:\n" + clang_process.stderr.strip()

    input_file_path = file_path[: -len(".lat")] + ".input"
    input_data = None
    if os.path.exists(input_file_path):
        with open(input_file_path) as f:
            input_data = f.read()

    run_process = subprocess.run([PROGRAM], input=input_data, capture_output=True, text=True, timeout=30)
    with open(file_path[: -len(".lat")] + ".output") as f:
        expected_output = f.read()
    if run_process.stdout != expected_output:
        return "wrong output"
    return None


def run_bad(file_path):
    compile_process = subprocess.run(["./latc_llvm", file_path], capture_output=True, text=True)
    if not compile_process.stderr.startswith("ERROR"):
        return "compiler accepted an invalid program"
    return None


def collect(dirs):
    return [os.path.join(d, f) for d in dirs for f in sorted(os.listdir(d)) if f.endswith(".lat")]


def main():
    failures = []
    tests = [(p, run_good) for p in collect(GOOD_DIRS)] + [(p, run_bad) for p in collect(BAD_DIRS)]
    for file_path, check in tests:
        cleanup(file_path)
        try:
            reason = check(file_path)
        except subprocess.TimeoutExpired:
            reason = "timeout"
        finally:
            if os.path.exists(PROGRAM):
                os.remove(PROGRAM)
        status = "PASS" if reason is None else "FAIL"
        print(f"[{status}] {file_path}")
        if reason is not None:
            failures.append((file_path, reason))

    print(f"\n{len(tests) - len(failures)}/{len(tests)} tests passed")
    for file_path, reason in failures:
        print(f"\n--- {file_path}: {reason}")
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
