#!/usr/bin/env python3
"""Focused regression tests for S19-C1-2 (pure C lowering/readability).

1. Scalar i16/i32/i64 `llvm.bswap` must lower to `__builtin_bswap16/32/64`
   with no `extern llvm_bswap_*` declaration and no `unhandled intrinsic`
   diagnostic.  Unsupported i128/vector `llvm.bswap` keeps the existing
   fallback path without crashing.
2. `printDeclComments` must not emit a redundant space before the terminating
   semicolon (`field /* at offset: N */;`), while struct field and global
   variable comments keep their normal spacing.
3. Pointer `==` / `!=` comparisons against a C-style zero-pointer literal cast
   (`(T *)0` / `(T *)0L`) must simplify to `0`; ternaries, call arguments
   (including variadic arguments), assignments, returns, nonzero address
   casts and integer comparisons must keep their casts unchanged.

Only an explicit `--clang` argument, the `NOTDEC_TEST_CLANG` environment
variable, or a local `llvm-22.1.0.obj/bin/clang` is accepted (system `clang`
is never used); the selected binary must report `clang version 22.1.`.
"""

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def find_clang(explicit: str | None = None) -> Path | None:
    explicit_or_env = explicit or os.environ.get("NOTDEC_TEST_CLANG")
    if explicit_or_env:
        cand = Path(explicit_or_env)
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
        return None
    here = Path(__file__).resolve()
    for parent in here.parents:
        cand = parent / "llvm-22.1.0.obj" / "bin" / "clang"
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


def check_diag(path: Path, case: str, failures: list[str],
               forbid: tuple[str, ...] = (),
               require_zero_warnings: bool = False) -> None:
    if not path.exists():
        failures.append(f"{case}: missing diagnostics JSON {path}")
        return
    try:
        doc = json.loads(path.read_text())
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
        for needle in forbid:
            if needle in message or needle in example:
                failures.append(
                    f"{case}: unexpected diagnostic entry: {entry}")
    if "errors" not in summary:
        failures.append(f"{case}: diagnostics summary missing 'errors'")
    elif summary["errors"] != 0:
        failures.append(
            f"{case}: expected zero codegen diagnostic errors, "
            f"got {summary['errors']}: {entries}")
    if require_zero_warnings:
        if "warnings" not in summary:
            failures.append(f"{case}: diagnostics summary missing 'warnings'")
        elif summary["warnings"] != 0:
            failures.append(
                f"{case}: expected zero codegen diagnostic warnings, "
                f"got {summary['warnings']}: {entries}")


def check_clang_clean(clang: Path, c_path: Path, case: str,
                      failures: list[str]) -> None:
    for std in ("c11", "c23"):
        proc = subprocess.run(
            [str(clang), f"-std={std}", "-fsyntax-only", "-Wall", "-Wextra",
             str(c_path)],
            text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        combined = (proc.stderr or "") + (proc.stdout or "")
        if proc.returncode != 0 or " error:" in combined:
            failures.append(
                f"{case}: clang -std={std} -fsyntax-only failed "
                f"(rc={proc.returncode})\n{combined}")
        if " warning:" in combined:
            failures.append(
                f"{case}: clang -std={std} emitted warnings\n{combined}")
        if "discarded-qualifiers" in combined:
            failures.append(
                f"{case}: clang -std={std} emitted discarded-qualifiers\n"
                f"{combined}")


BSWAP_SCALAR_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare i16 @llvm.bswap.i16(i16)
declare i32 @llvm.bswap.i32(i32)
declare i64 @llvm.bswap.i64(i64)

define i16 @b16(i16 %x) {
entry:
  %r = call i16 @llvm.bswap.i16(i16 %x)
  ret i16 %r
}

define i32 @b32(i32 %x) {
entry:
  %r = call i32 @llvm.bswap.i32(i32 %x)
  ret i32 %r
}

define i64 @b64(i64 %x) {
entry:
  %r = call i64 @llvm.bswap.i64(i64 %x)
  ret i64 %r
}
"""

BSWAP_FALLBACK_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare i128 @llvm.bswap.i128(i128)
declare <4 x i32> @llvm.bswap.v4i32(<4 x i32>)

define i128 @b128(i128 %x) {
entry:
  %r = call i128 @llvm.bswap.i128(i128 %x)
  ret i128 %r
}

define <4 x i32> @bv4(<4 x i32> %x) {
entry:
  %r = call <4 x i32> @llvm.bswap.v4i32(<4 x i32> %x)
  ret <4 x i32> %r
}
"""

PTR_CMP_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @foo(ptr)

define i32 @cmp_eq_null(ptr %p) {
entry:
  %c = icmp eq ptr %p, null
  %r = zext i1 %c to i32
  ret i32 %r
}

define i32 @cmp_ne_inttoptr0(ptr %p) {
entry:
  %z = inttoptr i64 0 to ptr
  %c = icmp ne ptr %p, %z
  %r = zext i1 %c to i32
  ret i32 %r
}

define i32 @cmp_eq_null_lhs(ptr %p) {
entry:
  %c = icmp eq ptr null, %p
  %r = zext i1 %c to i32
  ret i32 %r
}

define i32 @cmp_nonzero(ptr %p) {
entry:
  %z = inttoptr i64 4096 to ptr
  %c = icmp eq ptr %p, %z
  %r = zext i1 %c to i32
  ret i32 %r
}

define ptr @ternary(i1 %cond, ptr %p) {
entry:
  %q = select i1 %cond, ptr %p, ptr null
  ret ptr %q
}

define ptr @assign_local(ptr %p) {
entry:
  %slot = alloca ptr, align 8
  store ptr %p, ptr %slot, align 8
  store ptr null, ptr %slot, align 8
  %q = load ptr, ptr %slot, align 8
  ret ptr %q
}

define void @call_arg() {
entry:
  call void @foo(ptr null)
  ret void
}
"""

COMMENTS_IR = r"""
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @__sink(ptr)

define i32 @probe(i32 %x) {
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
  %g1 = inttoptr i64 4096 to ptr
  store i32 7, ptr %g1, align 4
  %gv = load i32, ptr %g1, align 4
  %g2 = inttoptr i64 4104 to ptr
  store i32 9, ptr %g2, align 4
  %gw = load i32, ptr %g2, align 4
  %r1 = add i32 %v, %gv
  %r2 = add i32 %r1, %gw
  %r3 = add i32 %r2, %x
  ret i32 %r3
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
        work = Path(tempfile.mkdtemp(prefix="s19-c1-2-bswap-readability-"))
        cleanup = True
    failures: list[str] = []
    try:
        work.mkdir(parents=True, exist_ok=True)

        # --- Case 1: scalar i16/i32/i64 bswap -> builtins ---------------
        case = "bswap_scalar"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(BSWAP_SCALAR_IR.strip() + "\n")
        run_tool([
            str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
            "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect(out.count("__builtin_bswap16(") == 1, case,
                   "exactly one `__builtin_bswap16(` call", failures)
            expect(out.count("__builtin_bswap32(") == 1, case,
                   "exactly one `__builtin_bswap32(` call", failures)
            expect(out.count("__builtin_bswap64(") == 1, case,
                   "exactly one `__builtin_bswap64(` call", failures)
            expect("llvm_bswap_" not in out, case,
                   "no `llvm_bswap_*` declaration or call", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag(diag_path, case, failures,
                   forbid=("unhandled intrinsic", "llvm_bswap"),
                   require_zero_warnings=True)

        # --- Case 2: i128 / vector bswap fallback does not crash --------
        case = "bswap_fallback"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(BSWAP_FALLBACK_IR.strip() + "\n")
        run_tool([
            str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
            "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect("llvm_bswap_i128" in out, case,
                   "i128 bswap fallback declaration retained", failures)
            expect("__builtin_bswap128" not in out, case,
                   "no unsupported __builtin_bswap128 emitted", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag(diag_path, case, failures,
                   forbid=("unhandled intrinsic",))

        # --- Case 3: pointer ==/!= null-literal-cast simplification -----
        case = "ptr_null_compare"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(PTR_CMP_IR.strip() + "\n")
        run_tool([
            str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
            "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect("return p == 0;" in out, case,
                   "`p == (void *)0` simplified to `p == 0`", failures)
            expect("return p != 0;" in out, case,
                   "`p != (void *)0L` simplified to `p != 0`", failures)
            expect("return 0 == p;" in out, case,
                   "`(void *)0 == p` simplified to `0 == p`", failures)
            expect("p == 0" in out and "(void *)0 == p" not in out, case,
                   "lhs null cast simplified and rhs cast gone", failures)
            expect("return p == (void *)4096L;" in out, case,
                   "nonzero address cast retained", failures)
            expect("cond ? p : (void *)0" in out, case,
                   "ternary null-pointer cast retained", failures)
            expect("foo((void *)0);" in out, case,
                   "function call argument null-pointer cast retained",
                   failures)
            expect("slot = (void *)0;" in out, case,
                   "assignment null-pointer cast retained", failures)
            # No null-literal-cast should remain in ==/!= comparisons.
            for m in re.finditer(r"(==|!=)\s*\(void \*\)0[UL]?", out):
                failures.append(
                    f"{case}: residual null-pointer cast comparison: {m.group(0)}")
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag(diag_path, case, failures,
                   forbid=("unhandled intrinsic",))

        # --- Case 4: struct field/global comments have no `*/ ;` --------
        case = "decl_comment_spacing"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        ll_path.write_text(COMMENTS_IR.strip() + "\n")
        run_tool([
            str(args.notdec), str(ll_path), "-o", str(c_path),
            "--tr-level=2", "--algo=structured-phoenix",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect("*/ ;" not in out, case,
                   "no redundant space before semicolon after comments",
                   failures)
            expect(re.search(r"field_\d+ /\* at offset: \d+ \*/;", out)
                   is not None, case,
                   "struct field offset comment ends with `*/;`", failures)
            expect(re.search(r"global_\d+ /\* at offset: 4096 \*/;", out)
                   is not None, case,
                   "global variable offset comment ends with `*/;`",
                   failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C {c_path}")
        check_diag(diag_path, case, failures,
                   forbid=("unhandled intrinsic",))
    finally:
        if cleanup:
            shutil.rmtree(work, ignore_errors=True)

    if failures:
        print("FAILURES:")
        for failure in failures:
            print(f"  - {failure}")
        return 1
    print("s19-c1-2-bswap-and-readability: all cases passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
