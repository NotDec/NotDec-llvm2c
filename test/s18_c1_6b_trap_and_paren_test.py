#!/usr/bin/env python3
"""Focused regression tests for S18-C1-6b: llvm.trap and redundant addr parens.

1. `call void @llvm.trap()` must lower to Clang/GCC builtin
   `__builtin_trap();`: no `extern void llvm_trap(void);` declaration, no
   `llvm_trap()` call, no `unhandled intrinsic` diagnostic warning, and the
   generated C must pass local LLVM 22 `clang -fsyntax-only -Wall -Wextra`
   with zero errors and zero warnings.
2. Address-of expressions on packed struct/union members must print normalized
   parentheses (`&buf0`, `((char *)&buf0 + N)`) instead of the old redundant
   `(&(buf0))` / `((char *)(&(buf0)) + N)`.  Complex precedence contexts such
   as `*(int *)((char *)&buf0 + 8L)` and `&((struct S *)p)->field` must remain
   equivalent and compile cleanly under local LLVM 22 Clang with `-Wall
   -Wextra`.

Only an explicit `--clang` argument, the `NOTDEC_TEST_CLANG` environment
variable, or a local `llvm-22.1.0.obj/bin/clang` is accepted (system `clang`
is never used); the selected binary must report `clang version 22.1.`.
"""

import argparse
import json
import os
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


def run_tool(cmd: list[str], case: str, failures: list[str]) -> str:
    proc = subprocess.run(
        cmd, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if proc.returncode != 0:
        failures.append(f"{case}: command failed (rc={proc.returncode})\n"
                        f"{' '.join(cmd)}\n{proc.stdout}")
    return proc.stdout


def check_diag_no_trap(diag_path: Path, case: str,
                       failures: list[str],
                       require_zero_warnings: bool = False) -> None:
    if not diag_path.exists():
        failures.append(f"{case}: missing diagnostics JSON {diag_path}")
        return
    try:
        doc = json.loads(diag_path.read_text())
    except json.JSONDecodeError as exc:
        failures.append(f"{case}: invalid diagnostics JSON: {exc}")
        return
    if not isinstance(doc, dict):
        failures.append(f"{case}: diagnostics JSON root must be an object")
        return
    entries = doc.get("entries")
    summary = doc.get("summary")
    if not isinstance(entries, list):
        failures.append(f"{case}: diagnostics JSON 'entries' must be a list")
        entries = []
    if not isinstance(summary, dict):
        failures.append(f"{case}: diagnostics JSON 'summary' must be an object")
        summary = {}
    for entry in entries:
        if not isinstance(entry, dict):
            failures.append(
                f"{case}: diagnostics entry must be an object: {entry!r}")
            continue
        message = str(entry.get("message", ""))
        example = str(entry.get("example", ""))
        if "unhandled intrinsic" in message or "llvm.trap" in example:
            failures.append(
                f"{case}: unexpected trap diagnostic entry: {entry}")
    if "errors" not in summary:
        failures.append(f"{case}: diagnostics summary missing 'errors'")
    elif summary["errors"] != 0:
        failures.append(
            f"{case}: expected zero codegen diagnostic errors, "
            f"got {summary['errors']}: {entries}")
    if "warnings" not in summary:
        failures.append(f"{case}: diagnostics summary missing 'warnings'")
    elif require_zero_warnings and summary["warnings"] != 0:
        failures.append(
            f"{case}: expected zero codegen diagnostic warnings, "
            f"got {summary['warnings']}: {entries}")


def check_clang_clean(clang: Path, c_path: Path, case: str,
                      failures: list[str]) -> None:
    proc = subprocess.run(
        [str(clang), "-std=c11", "-fsyntax-only", "-Wall", "-Wextra",
         str(c_path)],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    combined = (proc.stderr or "") + (proc.stdout or "")
    if proc.returncode != 0 or " error:" in combined:
        failures.append(
            f"{case}: clang -fsyntax-only failed (rc={proc.returncode})\n"
            f"{combined}")
    if " warning:" in combined:
        failures.append(f"{case}: clang emitted warnings\n{combined}")


def check_output_no_llvm_trap(out: str, case: str,
                              failures: list[str]) -> None:
    expect(out.count("__builtin_trap();") == 1, case,
           "exactly one `__builtin_trap();` call", failures)
    expect("llvm_trap" not in out, case,
           "no `llvm_trap` identifier / extern declaration", failures)
    expect("llvm.trap" not in out, case,
           "no escaped `llvm.trap` call or declaration", failures)
    expect("extern void llvm_trap" not in out, case,
           "no `extern void llvm_trap(void);` declaration", failures)


TRAP_BACKEND_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @llvm.trap()

define void @f() {
entry:
  call void @llvm.trap()
  unreachable
}

define i32 @main() {
entry:
  call void @f()
  ret i32 0
}
"""

# Full-pipeline probe: tr-level=2 recovers a packed local stack frame named
# buf0 with a pointer field at offset 4 and an i32 field at offset 12, while
# the unaligned i32 load at offset 8 stays byte-pointer arithmetic.
PACKED_BUF0_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @__sink(ptr)
declare void @llvm.trap()

define i32 @probe() {
entry:
  %notdec_stack.native = alloca [64 x i8], align 1
  %p4 = getelementptr inbounds i8, ptr %notdec_stack.native, i64 4
  store i64 123, ptr %p4, align 1
  %p12 = getelementptr inbounds i8, ptr %notdec_stack.native, i64 12
  store i32 7, ptr %p12, align 1
  call void @__sink(ptr %p4)
  call void @__sink(ptr %p12)
  %p8 = getelementptr inbounds i8, ptr %notdec_stack.native, i64 8
  %v = load i32, ptr %p8, align 1
  %c = icmp eq i32 %v, 42
  br i1 %c, label %ok, label %bad

ok:
  ret i32 %v

bad:
  call void @llvm.trap()
  unreachable
}
"""

MEMBER_ADDR_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @__sink(ptr)

define void @f(ptr %p) {
entry:
  %q = getelementptr inbounds { i32, i8 }, ptr %p, i64 0, i32 1
  call void @__sink(ptr %q)
  ret void
}
"""


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--notdec-llvm2c", required=True, type=Path)
    parser.add_argument("--notdec", required=True, type=Path)
    parser.add_argument("--clang", type=str, default=None,
                        help="explicit local LLVM 22 clang binary (default: "
                             "NOTDEC_TEST_CLANG or auto-detect "
                             "llvm-22.1.0.obj/bin/clang)")
    parser.add_argument("--work-dir", type=Path, default=None)
    args = parser.parse_args()

    for label, exe in (("notdec-llvm2c", args.notdec_llvm2c),
                       ("notdec", args.notdec)):
        if not exe.exists():
            print(f"missing executable {label}: {exe}", file=sys.stderr)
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
        work = Path(tempfile.mkdtemp(prefix="s18-c1-6b-trap-paren-"))
        cleanup = True
    failures: list[str] = []
    try:
        work.mkdir(parents=True, exist_ok=True)

        # --- Case 1: backend-only llvm.trap lowering -------------------
        case = "trap_backend"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(TRAP_BACKEND_IR.strip() + "\n")
        run_tool([
            str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
            "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            check_output_no_llvm_trap(out, case, failures)
            expect("extern void llvm_trap" not in out, case,
                   "no synthesized trap extern", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag_no_trap(diag_path, case, failures,
                           require_zero_warnings=True)

        # --- Case 2: full pipeline trap + normalized buf0 parens ------
        case = "trap_and_buf0_parens"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(PACKED_BUF0_IR.strip() + "\n")
        run_tool([
            str(args.notdec), str(ll_path), "-o", str(c_path),
            "--tr-level=2", f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            check_output_no_llvm_trap(out, case, failures)
            expect("&buf0" in out, case,
                   "normalized `&buf0` address expression", failures)
            expect("(&(buf0))" not in out, case,
                   "no `(&(buf0))` redundant double parens", failures)
            expect("(&(" not in out, case,
                   "no `(&(...))` redundant address parens", failures)
            expect("((char *)&buf0 + 4UL)" in out, case,
                   "normalized `((char *)&buf0 + 4UL)` expression", failures)
            expect("((char *)&buf0 + 12UL)" in out, case,
                   "normalized `((char *)&buf0 + 12UL)` expression", failures)
            expect("*(int *)((char *)&buf0 + 8L)" in out, case,
                   "precedence-preserving `*(int *)((char *)&buf0 + 8L)`",
                   failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag_no_trap(diag_path, case, failures)

        # --- Case 3: non-packed member address keeps legal form -------
        case = "member_address_precedence"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(MEMBER_ADDR_IR.strip() + "\n")
        run_tool([
            str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
            "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect("&((struct struct_0 *)p)->field_1" in out, case,
                   "`&...->field` address expression kept intact", failures)
            expect("(&(buf0))" not in out, case,
                   "no redundant `(&(buf0))` parens", failures)
            expect("(char *)(&(" not in out, case,
                   "no redundant `(char *)(&(...))` cast operand parens",
                   failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag_no_trap(diag_path, case, failures)
    finally:
        if cleanup:
            shutil.rmtree(work, ignore_errors=True)

    if failures:
        print("FAILURES:")
        for failure in failures:
            print(f"  - {failure}")
        return 1
    print("s18-c1-6b-trap-and-paren: all cases passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
