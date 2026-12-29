#!/usr/bin/env python3
"""Regression tests for S18-C1-6a: pure-C zero-parameter `(void)` printing.

DeclPrinter::VisitFunctionDecl must print `(void)` for non-variadic
prototyped (`FunctionProtoType`) C functions with zero parameters, matching
TypePrinter's `UseVoidForZeroParams` spelling. It must keep `()` for
zero-fixed-parameter variadic declarations (`declare i64 @varfn(...)`),
which are printed as unprototyped declarations so mixed 0/1-argument call
sites stay accepted by Clang.

Each generated .c file is additionally checked with `clang -fsyntax-only`.
Only an explicit `--clang` argument, the `NOTDEC_TEST_CLANG` environment
variable, or a local `llvm-22.1.0.obj/bin/clang` is accepted (system
`clang` is never used); the selected binary must report `clang version
22.1.`. Empty generated output is a hard failure.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path


def find_clang(explicit: str | None = None) -> Path | None:
    explicit_or_env = explicit or os.environ.get("NOTDEC_TEST_CLANG")
    if explicit_or_env:
        cand = Path(explicit_or_env)
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
        return None
    candidates = []
    here = Path(__file__).resolve()
    for parent in here.parents:
        candidates.append(parent / "llvm-22.1.0.obj" / "bin" / "clang")
    for cand in candidates:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def validate_clang(clang: Path) -> str | None:
    try:
        proc = subprocess.run(
            [str(clang), "--version"], text=True,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    except OSError as exc:
        return f"cannot run clang {clang}: {exc}"
    if proc.returncode != 0:
        return f"clang --version failed for {clang}\n{proc.stdout}"
    if "clang version 22.1." not in proc.stdout:
        return (f"expected local LLVM 22.1 clang at {clang}\n"
                f"{proc.stdout}")
    return None


def expect(cond: bool, case: str, what: str, failures: list[str]) -> None:
    if not cond:
        failures.append(f"{case}: expected {what}")


def run_case(exe: Path, clang: Path, work: Path, name: str, ir: str,
             failures: list[str]) -> str:
    ll_path = work / f"{name}.ll"
    c_path = work / f"{name}.c"
    ll_path.write_text(ir.strip() + "\n")
    proc = subprocess.run(
        [str(exe), str(ll_path), "-o", str(c_path),
         "--algo=structured-phoenix"],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if proc.returncode != 0:
        failures.append(f"{name}: notdec-llvm2c failed\n{proc.stdout}")
        return ""
    if not c_path.exists():
        failures.append(f"{name}: missing output .c\n{proc.stdout}")
        return ""
    output = c_path.read_text()
    if not output.strip():
        failures.append(f"{name}: empty output .c\n{proc.stdout}")
        return ""
    proc = subprocess.run(
        [str(clang), "-fsyntax-only", "-x", "c", str(c_path)],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if proc.returncode != 0:
        failures.append(
            f"{name}: clang -fsyntax-only failed\n{proc.stdout}")
    return output


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--notdec-llvm2c", required=True, type=Path)
    parser.add_argument("--clang", type=str, default=None,
                        help="explicit local LLVM 22 clang binary (default: "
                             "NOTDEC_TEST_CLANG or auto-detect "
                             "llvm-22.1.0.obj/bin/clang)")
    parser.add_argument("--work-dir", type=Path, default=None)
    args = parser.parse_args()

    exe = args.notdec_llvm2c
    if not exe.exists():
        print(f"missing executable: {exe}", file=sys.stderr)
        return 2
    clang = find_clang(args.clang)
    if clang is None:
        print("clang not found: pass --clang or provide a local "
              "llvm-22.1.0.obj/bin/clang (system clang is not used)",
              file=sys.stderr)
        return 2
    clang_error = validate_clang(clang)
    if clang_error is not None:
        print(clang_error, file=sys.stderr)
        return 2

    work = args.work_dir
    cleanup = False
    if work is None:
        import tempfile
        work = Path(tempfile.mkdtemp(prefix="cgen-zero-param-void-"))
        cleanup = True
    failures: list[str] = []
    try:
        work.mkdir(parents=True, exist_ok=True)

        # --- Case 1: zero-param non-variadic external declarations -------
        out = run_case(exe, clang, work, "zero_param_proto_decls", r"""
target triple = "x86_64-unknown-linux-gnu"

declare void @abort()
declare ptr @__errno_location()

define i32 @main() {
entry:
  ret i32 0
}
""", failures)
        case = "zero_param_proto_decls"
        expect(re.search(r"\bextern\s+void\s+abort\s*\(\s*void\s*\)\s*;",
                         out) is not None,
               case, "`extern void abort(void);`", failures)
        expect(re.search(
            r"\bextern\s+void\s*\*\s*__errno_location\s*\(\s*void\s*\)\s*;",
            out) is not None,
               case, "`extern void *__errno_location(void);`", failures)
        expect(re.search(r"\bint\s+main\s*\(\s*void\s*\)\s*\{",
                         out) is not None,
               case, "`int main(void)` definition", failures)
        expect(re.search(r"\babort\s*\(\s*\)\s*;", out) is None,
               case, "no unprototyped `abort();` declaration", failures)
        expect(re.search(r"__errno_location\s*\(\s*\)\s*;", out) is None,
               case, "no unprototyped `__errno_location();` declaration",
               failures)
        expect(re.search(r"\bmain\s*\(\s*\)", out) is None,
               case, "no zero-param `main()` spelling", failures)

        # --- Case 2: zero-param non-variadic definitions -----------------
        out = run_case(exe, clang, work, "zero_param_proto_defs", r"""
target triple = "x86_64-unknown-linux-gnu"

define internal void @foo() {
entry:
  ret void
}

define i32 @main() {
entry:
  ret i32 0
}
""", failures)
        case = "zero_param_proto_defs"
        expect(re.search(r"\bstatic\s+void\s+foo\s*\(\s*void\s*\)\s*;",
                         out) is not None,
               case, "`static void foo(void);` forward declaration",
               failures)
        expect(re.search(r"\bstatic\s+void\s+foo\s*\(\s*void\s*\)\s*\{",
                         out) is not None,
               case, "`static void foo(void)` definition", failures)
        expect(re.search(r"\bint\s+main\s*\(\s*void\s*\)\s*\{",
                         out) is not None,
               case, "`int main(void)` definition", failures)
        expect(re.search(r"\bfoo\s*\(\s*\)\s*[;{]", out) is None,
               case, "no zero-param `foo()` declaration or definition",
               failures)
        expect(re.search(r"\bmain\s*\(\s*\)\s*[;{]", out) is None,
               case, "no zero-param `main()` declaration or definition",
               failures)

        # --- Case 3: variadic zero-fixed-param external declaration ------
        # Mixed 0- and 1-argument calls must compile: keep unprototyped `()`.
        out = run_case(exe, clang, work, "zero_fixed_variadic_mixed_calls", r"""
target triple = "x86_64-unknown-linux-gnu"

declare i64 @varfn(...)

define i32 @main() {
entry:
  %a = call i64 (...) @varfn()
  %b = call i64 (...) @varfn(i64 7)
  ret i32 0
}
""", failures)
        case = "zero_fixed_variadic_mixed_calls"
        expect(re.search(
            r"\bextern\s+(?:long|long long|int64_t)\s+varfn\s*\(\s*\)\s*;",
            out) is not None,
               case, "unprototyped `varfn();` declaration", failures)
        expect(re.search(r"\bvarfn\s*\(\s*void\s*\)", out) is None,
               case, "no `varfn(void)` spelling", failures)
        expect(re.search(r"(?m)^\s*varfn\s*\(\s*\)\s*;", out) is not None,
               case, "zero-argument call `varfn();` preserved", failures)
        expect(re.search(r"\bvarfn\s*\(\s*7L*\s*\)", out) is not None,
               case, "one-argument call `varfn(7...)` preserved", failures)
    finally:
        if cleanup:
            shutil.rmtree(work, ignore_errors=True)

    if failures:
        print("FAILURES:")
        for f in failures:
            print(f"  - {f}")
        return 1
    print("cgen-zero-param-void: all cases passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
