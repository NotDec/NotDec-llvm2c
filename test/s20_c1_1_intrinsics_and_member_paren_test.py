#!/usr/bin/env python3
"""Focused E2E regression tests for S20-C1-1 (intrinsics + member parens).

1. Scalar C99 math intrinsics (sqrt/fabs/round/floor/ceil/trunc/rint) for
   float/double/x86_fp80 on x86_64 Linux lower to standard libm names
   (`sqrtf`/`sqrt`/`sqrtl`, `fabsf`/`fabs`/`fabsl`, ...), with zero codegen
   diagnostics warnings and a clean local LLVM 22 clang
   `-std=c11 -fsyntax-only -Wall -Wextra` check.  On targets whose long double
   is not x87 80-bit extended (wasm32-unknown-wasi,
   aarch64-unknown-linux-gnu), x86_fp80 math falls back to escaped
   `llvm_sqrt_f80` instead of `sqrtl`.
2. Vector `<4 x float>` / `<2 x double>` math intrinsics fall back to escaped
   generic declarations (`llvm_sqrt_v4f32`, `llvm_fabs_v4f32`,
   `llvm_round_v2f64`) with no unhandled-intrinsic diagnostics; the honest
   TypeBuilder byte-blob and array-return downgrade diagnostics are retained.
   half/bfloat/fp128 math intrinsics fall back to escaped declarations
   (`llvm_sqrt_f16`, `llvm_fabs_bf16`, `llvm_sqrt_f128`) with zero warnings.
3. `llvm.ucmp`/`llvm.scmp`/`llvm.va_start`/`llvm.va_end`/`llvm.va_copy` get
   generic escaped declarations with zero unhandled diagnostics.  A wide
   `i100` ucmp declaration retains the TypeBuilder bit-width diagnostic
   (`no exact integer type for this bit width`, example `i100`) with no
   unhandled-intrinsic diagnostic and clean clang.
4. Conflicting IR `sqrtf` declarations fall back to `llvm_sqrt_f32`; a
   compatible `declare float @sqrtf(float)` is reused with no
   `llvm_sqrt_f32`.
5. Member access prints `p->field` / `&p->field` instead of `(p)->field` /
   `&(p)->field`, while preserving required parentheses such as
   `((struct S *)p)->f` and `(*arg)->f`.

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


def find_llvm_tool(clang: Path, name: str) -> Path | None:
    cand = clang.parent / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return cand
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


def verify_ir(llvm_as: Path, opt: Path, ll_path: Path, work: Path,
              case: str, failures: list[str]) -> None:
    bc_path = work / f"{case}.bc"
    run_tool([str(llvm_as), str(ll_path), "-o", str(bc_path)],
             case, failures)
    if bc_path.exists():
        run_tool([str(opt), "-passes=verify", str(bc_path),
                  "-disable-output"], case, failures)


def check_diag(path: Path, case: str, failures: list[str],
               forbid: tuple[str, ...] = (),
               require_zero_warnings: bool = False,
               require_messages: tuple[str, ...] = (),
               require_examples: tuple[str, ...] = ()) -> None:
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
            failures.append(
                f"{case}: diagnostics summary missing 'warnings'")
        elif summary["warnings"] != 0:
            failures.append(
                f"{case}: expected zero codegen diagnostic warnings, "
                f"got {summary['warnings']}: {entries}")
    entry_dicts = [entry for entry in entries if isinstance(entry, dict)]
    for needle in require_messages:
        if not any(needle in str(entry.get("message", ""))
                   for entry in entry_dicts):
            failures.append(
                f"{case}: expected diagnostic message containing "
                f"{needle!r}, got {entries}")
    for needle in require_examples:
        if not any(needle in str(entry.get("example", ""))
                   for entry in entry_dicts):
            failures.append(
                f"{case}: expected diagnostic example containing "
                f"{needle!r}, got {entries}")


def clang_diagnostics(clang: Path, c_path: Path,
                      extra_flags: tuple[str, ...] = ()) -> tuple[int, str]:
    proc = subprocess.run(
        [str(clang), "-std=c11", "-fsyntax-only", "-Wall", "-Wextra",
         *extra_flags, str(c_path)],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    return proc.returncode, proc.stdout or ""


def check_clang_clean(clang: Path, c_path: Path, case: str,
                      failures: list[str],
                      extra_flags: tuple[str, ...] = ()) -> None:
    rc, combined = clang_diagnostics(clang, c_path, extra_flags)
    if rc != 0 or " error:" in combined:
        failures.append(
            f"{case}: clang -std=c11 -fsyntax-only failed "
            f"(rc={rc})\n{combined}")
    if " warning:" in combined:
        failures.append(f"{case}: clang emitted warnings\n{combined}")
    if "discarded-qualifiers" in combined or "discards-qualifiers" in combined:
        failures.append(
            f"{case}: clang emitted qualifier-discard diagnostics\n"
            f"{combined}")


IR_HEADER = (
    'target datalayout = '
    '"e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"\n'
    'target triple = "x86_64-unknown-linux-gnu"\n'
)

UNHANDLED_DIAG = "unhandled intrinsic declared from its IR signature"


def build_math_scalar_ir() -> str:
    ops = [
        ("sqrt", "sqrt"),
        ("fabs", "fabs"),
        ("round", "round"),
        ("floor", "floor"),
        ("ceil", "ceil"),
        ("trunc", "trunc"),
        ("rint", "rint"),
    ]
    types = [
        ("f32", "float"),
        ("f64", "double"),
        ("f80", "x86_fp80"),
    ]
    lines = [IR_HEADER]
    for op, _ in ops:
        for suffix, llty in types:
            lines.append(
                f"declare {llty} @llvm.{op}.{suffix}({llty})\n")
    for op, _ in ops:
        for suffix, llty in types:
            lines.append(
                f"define {llty} @call_{op}_{suffix}({llty} %x) {{\n"
                f"entry:\n"
                f"  %r = call {llty} @llvm.{op}.{suffix}({llty} %x)\n"
                f"  ret {llty} %r\n"
                f"}}\n")
    return "".join(lines)


MATH_EXPECT = [
    ("sqrtf", "float"),
    ("sqrt", "double"),
    ("sqrtl", "long double"),
    ("fabsf", "float"),
    ("fabs", "double"),
    ("fabsl", "long double"),
    ("roundf", "float"),
    ("round", "double"),
    ("roundl", "long double"),
    ("floorf", "float"),
    ("floor", "double"),
    ("floorl", "long double"),
    ("ceilf", "float"),
    ("ceil", "double"),
    ("ceill", "long double"),
    ("truncf", "float"),
    ("trunc", "double"),
    ("truncl", "long double"),
    ("rintf", "float"),
    ("rint", "double"),
    ("rintl", "long double"),
]

VECTOR_IR = IR_HEADER + r"""
declare <4 x float> @llvm.sqrt.v4f32(<4 x float>)
declare <4 x float> @llvm.fabs.v4f32(<4 x float>)
declare <2 x double> @llvm.round.v2f64(<2 x double>)

define <4 x float> @sv4(<4 x float> %x) {
entry:
  %r = call <4 x float> @llvm.sqrt.v4f32(<4 x float> %x)
  ret <4 x float> %r
}

define <4 x float> @fv4(<4 x float> %x) {
entry:
  %r = call <4 x float> @llvm.fabs.v4f32(<4 x float> %x)
  ret <4 x float> %r
}

define <2 x double> @rv2(<2 x double> %x) {
entry:
  %r = call <2 x double> @llvm.round.v2f64(<2 x double> %x)
  ret <2 x double> %r
}
"""

NARROW_IR = IR_HEADER + r"""
declare half @llvm.sqrt.f16(half)
declare bfloat @llvm.fabs.bf16(bfloat)
declare fp128 @llvm.sqrt.f128(fp128)

define half @hs(half %x) {
entry:
  %r = call half @llvm.sqrt.f16(half %x)
  ret half %r
}

define bfloat @bf(bfloat %x) {
entry:
  %r = call bfloat @llvm.fabs.bf16(bfloat %x)
  ret bfloat %r
}

define fp128 @fp(fp128 %x) {
entry:
  %r = call fp128 @llvm.sqrt.f128(fp128 %x)
  ret fp128 %r
}
"""

FP80_SQRT_NON_X87_TARGETS = [
    ("wasm32-unknown-wasi",
     "e-m:e-p:32:32-p10:8:8-p20:8:8-i64:64-i128:128-n32:64-S128-ni:1:10:20"),
    ("aarch64-unknown-linux-gnu",
     "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-"
     "i128:128-n32:64-S128-Fn32"),
]


def build_fp80_sqrt_ir(triple: str, datalayout: str) -> str:
    return (
        f'target datalayout = "{datalayout}"\n'
        f'target triple = "{triple}"\n'
        'declare x86_fp80 @llvm.sqrt.f80(x86_fp80)\n'
        '\n'
        'define x86_fp80 @call_sqrt_f80(x86_fp80 %x) {\n'
        'entry:\n'
        '  %r = call x86_fp80 @llvm.sqrt.f80(x86_fp80 %x)\n'
        '  ret x86_fp80 %r\n'
        '}\n'
    )


I100_IR = IR_HEADER + r"""
declare i100 @llvm.ucmp.i100.i64(i64, i64)

define i100 @cmp_i100(i64 %a, i64 %b) {
entry:
  %r = call i100 @llvm.ucmp.i100.i64(i64 %a, i64 %b)
  ret i100 %r
}
"""

GENERAL_IR = IR_HEADER + r"""
declare i32 @llvm.ucmp.i32.i64(i64, i64)
declare i32 @llvm.scmp.i32.i64(i64, i64)
declare void @llvm.va_start.p0(ptr)
declare void @llvm.va_end.p0(ptr)
declare void @llvm.va_copy.p0(ptr, ptr)

define i32 @compare(i64 %b) {
entry:
  %u = call i32 @llvm.ucmp.i32.i64(i64 %b, i64 %b)
  %s = call i32 @llvm.scmp.i32.i64(i64 %b, i64 %b)
  %r = add i32 %u, %s
  ret i32 %r
}

define i32 @vfun(i32 %n, ...) {
entry:
  %ap = alloca ptr, align 8
  %ap2 = alloca ptr, align 8
  call void @llvm.va_start.p0(ptr %ap)
  call void @llvm.va_copy.p0(ptr %ap2, ptr %ap)
  call void @llvm.va_end.p0(ptr %ap2)
  call void @llvm.va_end.p0(ptr %ap)
  ret i32 %n
}
"""

CONFLICT_SQRTF_IR = IR_HEADER + r"""
declare i32 @sqrtf(i32)
declare float @llvm.sqrt.f32(float)

define float @call_sqrt(float %x) {
entry:
  %r = call float @llvm.sqrt.f32(float %x)
  ret float %r
}
"""

COMPAT_SQRTF_IR = IR_HEADER + r"""
declare float @sqrtf(float)
declare float @llvm.sqrt.f32(float)

define float @call_sqrt(float %x) {
entry:
  %r = call float @llvm.sqrt.f32(float %x)
  ret float %r
}
"""

MEMBER_RECOVERY_IR = r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"

declare void @bar(i64)
declare void @sink(ptr)

define i64 @f(i64 %arg, i64 %c) {
entry:
  %pp = inttoptr i64 %arg to ptr
  %p = load i64, ptr %pp, align 1
  call void @bar(i64 %c)
  %p0 = inttoptr i64 %p to ptr
  %v = load i32, ptr %p0, align 1
  %v64 = zext i32 %v to i64
  %p8 = add i64 %p, 8
  %p8p = inttoptr i64 %p8 to ptr
  store i64 %v64, ptr %p8p, align 1
  call void @sink(ptr %p8p)
  ret i64 %v64
}
"""

MEMBER_CAST_IR = IR_HEADER + r"""
%struct.S = type { i32, ptr }

define ptr @g(ptr %p) {
entry:
  %pf = getelementptr inbounds %struct.S, ptr %p, i64 0, i32 1
  %q = load ptr, ptr %pf, align 8
  ret ptr %q
}
"""


def run_backend(args, llvm_as: Path, opt: Path, work: Path, case: str,
                ir: str, failures: list[str]) -> tuple[Path, Path | None]:
    ll_path = work / f"{case}.ll"
    c_path = work / f"{case}.c"
    diag_path = work / f"{case}.diag.json"
    ll_path.write_text(ir.strip() + "\n")
    verify_ir(llvm_as, opt, ll_path, work, case, failures)
    run_tool([
        str(args.notdec_llvm2c), str(ll_path), "-o", str(c_path),
        "--algo=structured-phoenix",
        f"--llvm2c-diag={diag_path}",
    ], case, failures)
    return diag_path, c_path if c_path.exists() else None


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
    llvm_as = find_llvm_tool(clang, "llvm-as")
    opt = find_llvm_tool(clang, "opt")
    if llvm_as is None or opt is None:
        print(f"local LLVM tools llvm-as/opt not found next to {clang}",
              file=sys.stderr)
        return 2

    work = args.work_dir
    cleanup = False
    if work is None:
        work = Path(tempfile.mkdtemp(prefix="s20-c1-1-intrinsics-paren-"))
        cleanup = True
    failures: list[str] = []
    try:
        work.mkdir(parents=True, exist_ok=True)

        # --- Case 1: scalar math intrinsics -> standard C99 names ---------
        case = "math_scalar"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, build_math_scalar_ir(), failures)
        if c_path is not None:
            out = c_path.read_text()
            for cname, cty in MATH_EXPECT:
                expect(f"extern {cty} {cname}({cty} x);" in out, case,
                       f"declaration for {cname}", failures)
                expect(f"return {cname}(x);" in out, case,
                       f"call through {cname}", failures)
            for escaped in ("llvm_sqrt", "llvm_fabs", "llvm_round",
                            "llvm_floor", "llvm_ceil", "llvm_trunc",
                            "llvm_rint"):
                expect(escaped not in out, case,
                       f"no escaped `{escaped}`", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 2: vector math intrinsics -> escaped generic decls -----
        case = "vector_fallback"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, VECTOR_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            expect("llvm_sqrt_v4f32" in out, case,
                   "escaped llvm_sqrt_v4f32 declaration", failures)
            expect("llvm_fabs_v4f32" in out, case,
                   "escaped llvm_fabs_v4f32 declaration", failures)
            expect("llvm_round_v2f64" in out, case,
                   "escaped llvm_round_v2f64 declaration", failures)
            expect("extern void *llvm_sqrt_v4f32(char a0[16]);" in out, case,
                   "llvm_sqrt_v4f32 generic signature", failures)
            expect("extern void *llvm_fabs_v4f32(char a0[16]);" in out, case,
                   "llvm_fabs_v4f32 generic signature", failures)
            expect("extern void *llvm_round_v2f64(char a0[16]);" in out, case,
                   "llvm_round_v2f64 generic signature", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_messages=(
                       "unsupported IR type lowered to an opaque byte blob",
                       "function return type cannot be expressed in C; "
                       "using void*",
                   ))

        # --- Case 3: half/bfloat/fp128 fallback escaped generic decls -----
        case = "narrow_fallback"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, NARROW_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            for escaped in ("llvm_sqrt_f16", "llvm_fabs_bf16",
                            "llvm_sqrt_f128"):
                expect(escaped in out, case,
                       f"escaped {escaped} declaration", failures)
            for standard in ("sqrtf", "sqrtl", "fabsf", "fabsl"):
                expect(standard not in out, case,
                       f"no standard {standard} call/declaration", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 4: ucmp/scmp/va_* escaped declarations ------------------
        case = "general_intrinsics"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, GENERAL_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            for escaped in ("llvm_ucmp_i32_i64", "llvm_scmp_i32_i64",
                            "llvm_va_start_p0", "llvm_va_end_p0",
                            "llvm_va_copy_p0"):
                expect(escaped in out, case,
                       f"escaped {escaped} declaration", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 5: conflicting sqrtf -> escaped llvm_sqrt_f32 -----------
        case = "conflict_sqrtf"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, CONFLICT_SQRTF_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            expect("extern float llvm_sqrt_f32(float a0);" in out, case,
                   "escaped llvm_sqrt_f32 declaration", failures)
            expect("return llvm_sqrt_f32(x);" in out, case,
                   "call through llvm_sqrt_f32", failures)
            expect("return sqrtf(" not in out, case,
                   "no call through conflicting sqrtf", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            # The IR itself declares incompatible sqrtf, which clang flags as a
            # library redeclaration on that pre-existing line.  Verify no error
            # is produced, no diagnostic mentions our generated helper, and a
            # -fno-builtin check is completely warning-free.
            rc, combined = clang_diagnostics(clang, c_path)
            expect(rc == 0 and " error:" not in combined, case,
                   "clang emits no errors", failures)
            expect("llvm_sqrt_f32" not in combined, case,
                   "no clang diagnostic on generated llvm_sqrt_f32",
                   failures)
            for line in combined.splitlines():
                if " warning:" in line:
                    expect("incompatible-library-redeclaration" in line and
                           "sqrtf" in line, case,
                           f"only pre-existing sqrtf declaration warning "
                           f"(got: {line})", failures)
            check_clang_clean(clang, c_path, case, failures,
                              extra_flags=("-fno-builtin",))
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 6: compatible sqrtf reused, no llvm_sqrt_f32 ------------
        case = "compatible_sqrtf"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, COMPAT_SQRTF_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            expect("sqrtf(" in out, case,
                   "compatible sqrtf declaration/call reused", failures)
            expect("llvm_sqrt_f32" not in out, case,
                   "no escaped llvm_sqrt_f32 when sqrtf is compatible",
                   failures)
            expect("return sqrtf(x);" in out, case,
                   "call through compatible sqrtf", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 7: member paren removal + unary/cast paren retention ----
        case = "member_parens"
        ll_path = work / f"{case}.ll"
        c_path = work / f"{case}.c"
        diag_path = work / f"{case}.diag.json"
        member_work = work / f"{case}_work"
        member_work.mkdir(parents=True, exist_ok=True)
        ll_path.write_text(MEMBER_RECOVERY_IR.strip() + "\n")
        verify_ir(llvm_as, opt, ll_path, work, case, failures)
        run_tool([
            str(args.notdec), str(ll_path), "-o", str(c_path),
            "--tr-level=2", "--algo=structured-phoenix",
            "--gen-work-dir", f"--work-dir={member_work}",
            f"--llvm2c-diag={diag_path}",
        ], case, failures)
        if c_path.exists():
            out = c_path.read_text()
            expect(re.search(r"p->field_\d+ = v64;", out) is not None,
                   case, "redundant (p)-> removed to p->field", failures)
            expect(re.search(r"sink\(&p->field_\d+\);", out) is not None,
                   case, "redundant &(p)-> removed to &p->field", failures)
            expect(re.search(r"\(\*arg\)->field_\d+", out) is not None,
                   case, "unary deref base keeps (*arg)-> parens", failures)
            expect(re.search(r"\([A-Za-z_][A-Za-z0-9_]*\)->", out) is None,
                   case, "no `(ident)->` member access remains", failures)
            expect("(p)->" not in out and "&(p)->" not in out, case,
                   "no (p)-> or &(p)-> remains", failures)
            expect(".." not in out and "->->" not in out, case,
                   "no doubled member separators", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 8: explicit cast base keeps its parentheses -------------
        case = "member_cast_parens"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, MEMBER_CAST_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            expect("((struct struct_S *)p)->field_1" in out, case,
                   "cast base ((struct S *)p)->field keeps parens",
                   failures)
            expect(re.search(r"\(p\)->", out) is None, case,
                   "no redundant (p)-> in cast-base case", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_zero_warnings=True)

        # --- Case 9: non-x87 x86_fp80 sqrt -> escaped llvm_sqrt_f80 ------
        for triple, datalayout in FP80_SQRT_NON_X87_TARGETS:
            case = f"fp80_non_x87_{triple.split('-')[0]}"
            diag_path, c_path = run_backend(
                args, llvm_as, opt, work, case,
                build_fp80_sqrt_ir(triple, datalayout), failures)
            if c_path is not None:
                out = c_path.read_text()
                expect("llvm_sqrt_f80" in out, case,
                       "escaped llvm_sqrt_f80 declaration/call", failures)
                expect("sqrtl" not in out, case,
                       "no sqrtl declaration/call", failures)
                expect("unhandled intrinsic" not in out, case,
                       "no unhandled intrinsic output", failures)
                check_clang_clean(clang, c_path, case, failures)
            else:
                failures.append(f"{case}: missing output C")
            check_diag(diag_path, case, failures,
                       forbid=(UNHANDLED_DIAG,),
                       require_zero_warnings=True)

        # --- Case 10: i100 ucmp retains TypeBuilder bit-width diagnostic ---
        case = "i100_ucmp_fallback"
        diag_path, c_path = run_backend(
            args, llvm_as, opt, work, case, I100_IR, failures)
        if c_path is not None:
            out = c_path.read_text()
            expect("llvm_ucmp_i100_i64" in out, case,
                   "escaped llvm_ucmp_i100_i64 declaration", failures)
            expect("unhandled intrinsic" not in out, case,
                   "no unhandled intrinsic output", failures)
            check_clang_clean(clang, c_path, case, failures)
        else:
            failures.append(f"{case}: missing output C")
        check_diag(diag_path, case, failures,
                   forbid=(UNHANDLED_DIAG,),
                   require_messages=(
                       "no exact integer type for this bit width",
                   ),
                   require_examples=("i100",))
    finally:
        if cleanup:
            shutil.rmtree(work, ignore_errors=True)

    if failures:
        print("FAILURES:")
        for failure in failures:
            print(f"  - {failure}")
        return 1
    print("s20-c1-1-intrinsics-and-member-paren: all cases passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
