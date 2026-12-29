#!/usr/bin/env python3
"""Regression tests for the S16 category-1 C lowering fixes.

1. C1-6: dead pure expressions (arithmetic) and dead ordinary loads are
   omitted instead of becoming bare expression statements that trigger
   -Wunused-value.
2. C1-6: a dead expression containing an inlined CallExpr must keep the call
   and be wrapped in `(void)(...)`.
3. C1-6: a standalone unused CallExpr must not be redundantly wrapped in
   `(void)`; `f(x);` alone is emitted.
4. C1-7: a non-void function whose trap block is `call void @noreturn();
   unreachable` emits `__builtin_unreachable();` after the call on the default
   path (and other structurers), passing clang -Werror=return-type.
5. B1: a volatile/atomic load whose only use is a dead expression keeps the
   dereference read (and the cacheExpr local assignment for volatile loads);
   an unused `va_arg` keeps `__builtin_va_arg`; both pass
   clang -Werror=unused-value.
6. C1-9a: a trailing goto label gets exactly one visible `(void)0;` and is
   never double-wrapped into `(void)(void)0;`.
7. C1-9c: an external non-EVM `main` declaration and definition both use
   `int` return type, while an unsafe module-internal direct call site,
   `internal i64 @main`, and `&main` escapes keep the original signature.
8. C1-10: `free`/`realloc`/`reallocarray` of an arrow-based `&base->field`
   argument lower to a base pointer plus byte offset, while local
   `buf.field` argument addresses, non-pointer `free` declarations, and
   user-defined `free` are left untouched; explicit outer casts such as
   `(void *)` are preserved and side-effecting bases are evaluated once.
9. C1-11: a trailing label exposed when local-variable coalescing drops the
   statement that followed it receives `(void)0;` and passes
   `-Werror=c23-extensions`.
10. C1-12c: an `if` followed by a `do-while` does not synthesize a redundant
    `else { goto structured_block_N; }` into the loop body.
11. C1-12: shared multi-predecessor return blocks stay rendered on every path,
    and SAILR-duplicated empty or payload-bearing unreachable terminal blocks
    emit `__builtin_unreachable();` without adding fake returns.

Each generated .c file is checked with `clang -std=c11 -fsyntax-only` plus the
relevant warning-as-error flag. Only an explicit `--clang` argument, the
`NOTDEC_TEST_CLANG` environment variable, or a local
`llvm-22.1.0.obj/bin/clang` is accepted; the system `clang` is never used.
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
    candidates.append(Path("/sn640/NotDec/llvm-22.1.0.obj/bin/clang"))
    for cand in candidates:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def run_notdec(exe: Path, work: Path, name: str, ir: str,
               extra_args: list[str], failures: list[str]) -> tuple[str, Path]:
    ll_path = work / f"{name}.ll"
    c_path = work / f"{name}.c"
    ll_path.write_text(ir.strip() + "\n")
    proc = subprocess.run(
        [str(exe), str(ll_path), "-o", str(c_path), *extra_args],
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
    )
    if proc.returncode != 0:
        failures.append(f"{name}: notdec-llvm2c failed\n{proc.stdout}")
        return "", c_path
    if not c_path.exists():
        failures.append(f"{name}: missing output .c\n{proc.stdout}")
        return "", c_path
    return c_path.read_text(), c_path


def clang_check(clang: Path, c_path: Path, name: str,
                flags: list[str], failures: list[str]) -> None:
    proc = subprocess.run(
        [str(clang), "-std=c11", "-fsyntax-only", *flags, str(c_path)],
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
    )
    if proc.returncode != 0:
        failures.append(
            f"{name}: clang -std=c11 {' '.join(flags)} failed\n"
            f"{proc.stdout}")


def expect(cond: bool, case: str, what: str, failures: list[str]) -> None:
    if not cond:
        failures.append(f"{case}: expected {what}")


# Reduced from coreutils pr FUN_72b3: a do-while whose condition block is
# targeted by gotos from an inner loop/switch so renderDoWhile appends a
# trailing label at the end of the loop body.
TRAILING_LABEL_IR = r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
declare void @notdec.register.native_frame.keep(ptr)
declare i64 @strlen(i64)
declare i64 @__ctype_get_mb_cur_max()
declare i64 @__ctype_b_loc()
declare i64 @FUN_7230(i64, i64, i64, i64)
declare i32 @wcwidth(i64)
declare i32 @mbsinit(i64)
declare i32 @iswcntrl(i64)
define internal i32 @FUN_72b3(i64 %RDI.arg, i8 %RSI.arg) {
entry:
  %notdec_stack.native = alloca [104 x i8], align 16
  call void @notdec.register.native_frame.keep(ptr nonnull %notdec_stack.native)
  %notdec_stack.native.ptr = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 96
  %notdec_stack.native.ptr376 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 88
  %notdec_stack.native.ptr377 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 80
  %notdec_stack.native.ptr378 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 72
  %notdec_stack.native.ptr379 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 64
  %notdec_stack.native.ptr380 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 56
  %notdec_stack.native.ptr381 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 4
  %notdec_stack.native.ptr383 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 8
  %notdec_stack.native.ptr384 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 32
  %notdec_stack.native.ptr385 = getelementptr inbounds nuw i8, ptr %notdec_stack.native, i64 28
  %notdec_stack.native.int387 = ptrtoint ptr %notdec_stack.native.ptr385 to i64
  %notdec_stack.native.int389 = ptrtoint ptr %notdec_stack.native.ptr384 to i64
  store i64 0, ptr %notdec_stack.native.ptr, align 1
  store i64 0, ptr %notdec_stack.native.ptr376, align 1
  store i64 0, ptr %notdec_stack.native.ptr377, align 1
  store i64 0, ptr %notdec_stack.native.ptr378, align 1
  store i64 0, ptr %notdec_stack.native.ptr379, align 1
  store i64 0, ptr %notdec_stack.native.ptr380, align 1
  %RSI.partial_range = zext i8 %RSI.arg to i32
  store i32 %RSI.partial_range, ptr %notdec_stack.native.ptr381, align 1
  %0 = call i64 @strlen(i64 %RDI.arg)
  %unique_4a00_8 = add i64 %RDI.arg, %0
  br label %bb_72ed

bb_72ed:
  %3 = icmp ult i64 %RDI.arg, %unique_4a00_8
  br i1 %3, label %bb_72f6, label %bb_742a

bb_72f6:
  store i64 %notdec_stack.native.int387, ptr %notdec_stack.native.ptr383, align 1
  br label %bb_7357

bb_732e:
  store i64 0, ptr %notdec_stack.native.ptr384, align 1
  br label %bb_73b0

bb_733c:
  %unique_dc80_1 = load i8, ptr %notdec_stack.native.ptr381, align 1
  %unique_6bb80_1 = and i8 %unique_dc80_1, 1
  %.not351 = icmp eq i8 %unique_6bb80_1, 0
  br i1 %.not351, label %bb_7346, label %bb_742a

bb_7346:
  %7 = add i64 %R12.range_summary_ssa, 1
  %8 = add i32 %R13.range_summary_ssa.off0, 1
  br label %bb_734e

bb_734e:
  %R13.range_summary_ssa393.off0 = phi i32 [ %8, %bb_7346 ], [ %14, %bb_7364 ], [ %15, %bb_7378 ], [ %R13.range_summary_ssa394.off0, %bb_73a1 ]
  %R12.range_summary_ssa427 = phi i64 [ %7, %bb_7346 ], [ %13, %bb_7364 ], [ %unique_4a00_8, %bb_7378 ], [ %20, %bb_73a1 ]
  %9 = icmp ult i64 %R12.range_summary_ssa427, %unique_4a00_8
  br i1 %9, label %bb_7357, label %bb_742a

bb_7357:
  %R13.range_summary_ssa392.off0 = phi i32 [ 0, %bb_72f6 ], [ %R13.range_summary_ssa393.off0, %bb_734e ]
  %R12.range_summary_ssa432 = phi i64 [ %RDI.arg, %bb_72f6 ], [ %R12.range_summary_ssa427, %bb_734e ]
  %notdec_ram_ptr84 = inttoptr i64 %R12.range_summary_ssa432 to ptr
  %unique_dc80_186 = load i8, ptr %notdec_ram_ptr84, align 1
  %10 = sext i8 %unique_dc80_186 to i32
  %11 = add nsw i32 %10, -127
  %12 = icmp ult i32 %11, -95
  br i1 %12, label %bb_732e, label %bb_7364

bb_7364:
  %13 = add i64 %R12.range_summary_ssa432, 1
  %14 = add i32 %R13.range_summary_ssa392.off0, 1
  br label %bb_734e

bb_736e:
  %unique_dc80_1105 = load i8, ptr %notdec_stack.native.ptr381, align 1
  %unique_6bb80_1106 = and i8 %unique_dc80_1105, 1
  %.not347 = icmp eq i8 %unique_6bb80_1106, 0
  br i1 %.not347, label %bb_7378, label %bb_742a

bb_7378:
  %15 = add i32 %R13.range_summary_ssa.off0, 1
  br label %bb_734e

bb_7386.fold.split:
  br label %bb_7386

bb_7386:
  %RBX.range_summary_ssa436 = phi i64 [ 0, %bb_73e6 ], [ 1, %bb_73b0 ], [ %24, %bb_7386.fold.split ]
  %unique_de00_4120 = load i32, ptr %notdec_stack.native.ptr385, align 1
  %16 = zext i32 %unique_de00_4120 to i64
  %17 = call i32 @wcwidth(i64 %16)
  %.not = icmp sgt i32 %17, -1
  br i1 %.not, label %bb_7392, label %bb_73ec

bb_7392:
  %18 = sub i32 2147483647, %R13.range_summary_ssa.off0
  %.not43 = icmp sgt i32 %17, %18
  br i1 %.not43, label %bb_742a, label %bb_739e

bb_739e:
  %19 = add i32 %R13.range_summary_ssa.off0, %17
  br label %bb_73a1

bb_73a1:
  %R13.range_summary_ssa394.off0 = phi i32 [ %19, %bb_739e ], [ %R13.range_summary_ssa.off0, %bb_73f2 ], [ %30, %bb_7407 ]
  %20 = add i64 %R12.range_summary_ssa, %RBX.range_summary_ssa436
  %21 = call i32 @mbsinit(i64 %notdec_stack.native.int389)
  %22 = icmp eq i32 %21, 0
  br i1 %22, label %bb_73b0, label %bb_734e

bb_73b0:
  %R13.range_summary_ssa.off0 = phi i32 [ %R13.range_summary_ssa392.off0, %bb_732e ], [ %R13.range_summary_ssa394.off0, %bb_73a1 ]
  %R12.range_summary_ssa = phi i64 [ %R12.range_summary_ssa432, %bb_732e ], [ %20, %bb_73a1 ]
  %23 = sub i64 %unique_4a00_8, %R12.range_summary_ssa
  %unique_df00_8157 = load i64, ptr %notdec_stack.native.ptr383, align 1
  %24 = call i64 @FUN_7230(i64 %unique_df00_8157, i64 %R12.range_summary_ssa, i64 %23, i64 %notdec_stack.native.int389)
  switch i64 %24, label %bb_7386.fold.split [
    i64 -1, label %bb_733c
    i64 -2, label %bb_736e
    i64 0, label %bb_7386
    i64 -3, label %bb_73e6
  ]

bb_73e6:
  br label %bb_7386

bb_73ec:
  %unique_dc80_1184 = load i8, ptr %notdec_stack.native.ptr381, align 1
  %25 = and i8 %unique_dc80_1184, 2
  %.not338 = icmp eq i8 %25, 0
  br i1 %.not338, label %bb_73f2, label %bb_742a

bb_73f2:
  %unique_de00_4194 = load i32, ptr %notdec_stack.native.ptr385, align 1
  %26 = zext i32 %unique_de00_4194 to i64
  %27 = call i32 @iswcntrl(i64 %26)
  %28 = icmp eq i32 %27, 0
  br i1 %28, label %bb_73fe, label %bb_73a1

bb_73fe:
  %29 = icmp eq i32 %R13.range_summary_ssa.off0, 2147483647
  br i1 %29, label %bb_742a, label %bb_7407

bb_7407:
  %30 = add i32 %R13.range_summary_ssa.off0, 1
  br label %bb_73a1

bb_742a:
  %R13.range_summary_ssa411.off0 = phi i32 [ %R13.range_summary_ssa393.off0, %bb_734e ], [ 0, %bb_72ed ], [ -1, %bb_733c ], [ 2147483647, %bb_7392 ], [ -1, %bb_73ec ], [ -1, %bb_736e ], [ 2147483647, %bb_73fe ]
  ret i32 %R13.range_summary_ssa411.off0
}
"""


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--notdec-llvm2c", required=True, type=Path)
    parser.add_argument("--work-dir", type=Path, default=None)
    parser.add_argument("--clang", type=str, default=None,
                        help="explicit local clang binary (default: auto-detect "
                             "llvm-22.1.0.obj/bin/clang)")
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
    work = args.work_dir
    cleanup = False
    if work is None:
        import tempfile
        work = Path(tempfile.mkdtemp(prefix="s16-lowering-regressions-"))
        cleanup = True
    work.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []

    # --- C1-6: dead pure arithmetic and dead ordinary load -------------
    out, c_path = run_notdec(
        exe, work, "dead_pure", r"""
define i32 @dead_arith(i32 %x) {
entry:
  %dead = add i32 %x, 1
  ret i32 %x
}

define i32 @dead_load(ptr %p) {
entry:
  %v = load i32, ptr %p
  ret i32 0
}
""", [], failures)
    if out:
        expect("x + 1;" not in out, "dead_pure",
               "dead arithmetic expression omitted", failures)
        expect("*(int *)p;" not in out and "*(int*)p;" not in out,
               "dead_pure", "dead ordinary load omitted", failures)
    clang_check(clang, c_path, "dead_pure",
                ["-Werror=unused-value"], failures)

    # --- C1-6: dead expression containing an inlined CallExpr ----------
    out, c_path = run_notdec(
        exe, work, "dead_call", r"""
declare i32 @f(i32)

define i32 @dead_call(i32 %x) {
entry:
  %c = call i32 @f(i32 %x)
  %d = sdiv i32 %c, 10
  ret i32 0
}
""", [], failures)
    if out:
        expect("f(" in out, "dead_call", "inlined call preserved", failures)
        expect("(void)(" in out, "dead_call",
               "dead expression wrapped in (void)(...)", failures)
    clang_check(clang, c_path, "dead_call",
                ["-Werror=unused-value"], failures)

    # --- C1-6: standalone unused CallExpr is not wrapped in (void) -----
    out, c_path = run_notdec(
        exe, work, "unused_call", r"""
declare i32 @f(i32)

define i32 @unused_call(i32 %x) {
entry:
  %c = call i32 @f(i32 %x)
  ret i32 0
}
""", [], failures)
    if out:
        expect(re.search(r"(?m)^\s*f\(x\);\s*$", out) is not None,
               "unused_call", "plain `f(x);` statement", failures)
        expect("(void)f" not in out and "(void)(f" not in out,
               "unused_call", "no redundant (void) wrapper", failures)
    clang_check(clang, c_path, "unused_call",
                ["-Werror=unused-value"], failures)

    # --- C1-7: call noreturn(); unreachable emits builtin_unreachable --
    c17_ir = r"""
declare void @noreturn()

define i32 @f(i32 %x) {
entry:
  %c = icmp eq i32 %x, 0
  br i1 %c, label %trap, label %ret

trap:
  call void @noreturn()
  unreachable

ret:
  ret i32 1
}
"""
    for label, extra_args in [
        ("c17_default", []),
        ("c17_phoenix", ["--algo=structured-phoenix"]),
        ("c17_goto", ["--algo=structured-goto"]),
    ]:
        out, c_path = run_notdec(
            exe, work, label, c17_ir, extra_args, failures)
        if out:
            expect("noreturn();" in out, label,
                   "`noreturn();` call preserved", failures)
            expect("__builtin_unreachable();" in out, label,
                   "`__builtin_unreachable();` emitted", failures)
            if ("noreturn();" in out and
                    "__builtin_unreachable();" in out):
                expect(
                    out.index("noreturn();") <
                    out.index("__builtin_unreachable();"),
                    label, "unreachable emitted after noreturn();",
                    failures)
        clang_check(clang, c_path, label,
                    ["-Werror=return-type"], failures)

    # --- B1: volatile load used only by a dead add keeps its read -------
    out, c_path = run_notdec(
        exe, work, "vol_dead_via_dead_expr", r"""
define i32 @vol_dead_via_dead_expr(ptr %p) {
entry:
  %v = load volatile i32, ptr %p
  %w = add i32 %v, 0
  ret i32 0
}
""", [], failures)
    if out:
        expect(re.search(r"=\s*\*\s*\([^()]*\*\)\s*p\s*;", out) is not None,
               "vol_dead_via_dead_expr",
               "cacheExpr assignment `v = *p;` preserved", failures)
        expect(re.search(r"\*\s*\([^()]*\*\)\s*p\b", out) is not None,
               "vol_dead_via_dead_expr",
               "dereference read preserved", failures)
        expect("(void)(" in out, "vol_dead_via_dead_expr",
               "dead expression wrapped in (void)(...)", failures)
    clang_check(clang, c_path, "vol_dead_via_dead_expr",
                ["-Werror=unused-value"], failures)

    # --- B1: atomic load used only by a dead add keeps its read ---------
    out, c_path = run_notdec(
        exe, work, "atomic_load_dead_via_dead_expr", r"""
define i32 @atomic_load_dead_via_dead_expr(ptr %p) {
entry:
  %v = load atomic i32, ptr %p seq_cst, align 4
  %w = add i32 %v, 0
  ret i32 0
}
""", [], failures)
    if out:
        expect(re.search(r"\*\s*\([^()]*\*\)\s*p\b", out) is not None,
               "atomic_load_dead_via_dead_expr",
               "dereference read preserved", failures)
        expect("(void)(" in out, "atomic_load_dead_via_dead_expr",
               "dead expression wrapped in (void)(...)", failures)
    clang_check(clang, c_path, "atomic_load_dead_via_dead_expr",
                ["-Werror=unused-value"], failures)

    # --- B1: unused va_arg result is still evaluated --------------------
    out, c_path = run_notdec(
        exe, work, "vaarg_dead", r"""
define i32 @vaarg_dead(ptr %ap) {
entry:
  %v = va_arg ptr %ap, i32
  ret i32 0
}
""", [], failures)
    if out:
        expect("__builtin_va_arg" in out, "vaarg_dead",
               "`__builtin_va_arg` preserved", failures)
    clang_check(clang, c_path, "vaarg_dead",
                ["-Werror=unused-value"], failures)

    # --- C1-9a: trailing label gets one (void)0; and no double wrap -----
    # The exact consecutive `L1: L2:` LabelStmt chain is covered by
    # stmt-cleanup-test's testTrailingLabelNormalization; this end-to-end case
    # checks generated trailing labels and the no-double-wrap invariant.
    out, c_path = run_notdec(
        exe, work, "trailing_label", TRAILING_LABEL_IR, [], failures)
    if out:
        expect(
            re.search(
                r"(?m)^[ \t]*structured_block_\d+:[ \t]*\n"
                r"[ \t]*\(void\)0;",
                out) is not None,
            "trailing_label",
            "trailing label followed by (void)0;", failures)
        expect("(void)(void)0" not in out, "trailing_label",
               "no double-wrapped (void)(void)0;", failures)
        expect(out.count("(void)0;") == 1, "trailing_label",
               "exactly one (void)0; marker", failures)
    clang_check(clang, c_path, "trailing_label",
                ["-Werror=c23-extensions", "-Werror=unused-value"], failures)

    # --- C1-9c: external main declaration/definition return type is int ---
    main_ir = r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define i64 @main(i32 %argc, i64 %argv) {
entry:
  ret i64 7
}
"""
    out, c_path = run_notdec(
        exe, work, "main_ret_i64", main_ir, [], failures)
    if out:
        expect(re.search(r"(?m)^int main\(int \w+, char \*\*\w+\);$", out)
               is not None, "main_ret_i64",
               "main declaration returns int", failures)
        expect(re.search(r"(?m)^int main\(int \w+, char \*\*\w+\) \{$", out)
               is not None, "main_ret_i64",
               "main definition returns int", failures)
        expect("long main(" not in out, "main_ret_i64",
               "no non-int main declaration/definition", failures)
    clang_check(clang, c_path, "main_ret_i64",
                ["-Werror=main-return-type", "-Werror=return-type"], failures)

    out, c_path = run_notdec(
        exe, work, "main_ret_void", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define void @main(i32 %argc, i64 %argv) {
entry:
  ret void
}
""", [], failures)
    if out:
        expect(re.search(r"(?m)^int main\(int \w+, char \*\*\w+\) \{$", out)
               is not None, "main_ret_void",
               "void main definition normalized to int", failures)
        expect("return 0;" in out, "main_ret_void",
               "ret void in main lowers to return 0;", failures)
    clang_check(clang, c_path, "main_ret_void",
                ["-Werror=main-return-type", "-Werror=return-type"], failures)

    out, c_path = run_notdec(
        exe, work, "main_internal_wide_call", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define i64 @main(i32 %argc, i64 %argv) {
entry:
  ret i64 5
}
define i64 @caller(i32 %x) {
entry:
  %r = call i64 @main(i32 %x, i64 0)
  ret i64 %r
}
""", [], failures)
    if out:
        expect("int main(" not in out, "main_internal_wide_call",
               "wide internal main call blocks int normalization", failures)

    out, c_path = run_notdec(
        exe, work, "main_internal_safe_trunc", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define i64 @main(i32 %argc, i64 %argv) {
entry:
  ret i64 5
}
define i32 @trunc_caller(i32 %x) {
entry:
  %r = call i64 @main(i32 %x, i64 0)
  %t = trunc i64 %r to i32
  ret i32 %t
}
""", [], failures)
    if out:
        expect(re.search(r"(?m)^int main\(int \w+, char \*\*\w+\);$", out)
               is not None, "main_internal_safe_trunc",
               "safe truncating internal call allows int normalization",
               failures)
    clang_check(clang, c_path, "main_internal_safe_trunc", [], failures)

    out, c_path = run_notdec(
        exe, work, "main_internal_linkage", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define internal i64 @main(i32 %argc, i64 %argv) {
entry:
  ret i64 5
}
""", [], failures)
    if out:
        expect("int main(" not in out, "main_internal_linkage",
               "internal main is not normalized to int", failures)
        expect("main(" in out, "main_internal_linkage",
               "internal main declaration/definition preserved", failures)

    out, c_path = run_notdec(
        exe, work, "main_address_escape", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
@keep = global ptr @main
define i64 @main(i32 %argc, i64 %argv) {
entry:
  ret i64 5
}
""", [], failures)
    if out:
        expect("int main(" not in out, "main_address_escape",
               "address-taken main is not normalized to int", failures)
        expect("keep" in out, "main_address_escape",
               "escaped main pointer preserved", failures)

    # --- C1-10: free/realloc of &base->field lowered to base pointer ---
    out, c_path = run_notdec(
        exe, work, "heap_free_field", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
declare void @free(ptr)
declare ptr @realloc(ptr, i64)
declare ptr @reallocarray(ptr, i64, i64)
define void @heap_field(ptr %p) {
entry:
  %f = getelementptr inbounds %S, ptr %p, i64 0, i32 1
  call void @free(ptr %f)
  %r = call ptr @realloc(ptr %f, i64 16)
  %r2 = call ptr @reallocarray(ptr %f, i64 2, i64 8)
  ret void
}
""", [], failures)
    if out:
        expect("&p->" not in out, "heap_free_field",
               "no address-of-member free/realloc argument", failures)
        expect("free(((" in out, "heap_free_field",
               "free argument rewritten to cast base pointer", failures)
        expect("realloc(((" in out and "reallocarray(((" in out,
               "heap_free_field",
               "realloc/reallocarray arg0 rewritten", failures)
        expect(out.count("+ 8UL") >= 3, "heap_free_field",
               "all rewritten arguments keep byte offset 8", failures)
    clang_check(clang, c_path, "heap_free_field",
                ["-Werror=free-nonheap-object"], failures)

    out, c_path = run_notdec(
        exe, work, "local_free_field", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
declare void @free(ptr)
define void @local_field() {
entry:
  %s = alloca %S
  %f = getelementptr inbounds %S, ptr %s, i64 0, i32 1
  call void @free(ptr %f)
  ret void
}
""", [], failures)
    if out:
        expect("free(&s.field_1);" in out, "local_free_field",
               "local dot-base member address is not rewritten", failures)
    clang_check(clang, c_path, "local_free_field", [], failures)

    out, c_path = run_notdec(
        exe, work, "free_nonpointer_param", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
declare void @free(i64)
define void @custom_free(ptr %p) {
entry:
  %f = getelementptr inbounds %S, ptr %p, i64 0, i32 1
  %i = ptrtoint ptr %f to i64
  call void @free(i64 %i)
  ret void
}
""", [], failures)
    if out:
        expect("free(((long *)" not in out, "free_nonpointer_param",
               "non-pointer free parameter is not rewritten to pointer",
               failures)
        expect("free((long)&" in out, "free_nonpointer_param",
               "original integer cast argument preserved", failures)
    clang_check(clang, c_path, "free_nonpointer_param", [], failures)

    out, c_path = run_notdec(
        exe, work, "free_const_member_cast", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
@s = constant %S zeroinitializer
@t = constant %S zeroinitializer
declare void @free(ptr)
define void @const_heap_free(i1 %c) {
entry:
  %p = select i1 %c, ptr @s, ptr @t
  %f = getelementptr inbounds %S, ptr %p, i64 0, i32 1
  call void @free(ptr %f)
  ret void
}
""", [], failures)
    if out:
        expect("free(((void *)" in out, "free_const_member_cast",
               "outer (void *) cast target type preserved", failures)
        expect("free(((const long *)" not in out, "free_const_member_cast",
               "const member pointer type not reintroduced", failures)
    clang_check(
        clang, c_path, "free_const_member_cast",
        ["-Werror=free-nonheap-object",
         "-Werror=incompatible-pointer-types-discards-qualifiers"],
        failures)

    out, c_path = run_notdec(
        exe, work, "free_side_effect_base", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
declare void @free(ptr)
declare ptr @getp(i64)
define void @side_effect_free(i64 %x) {
entry:
  %p = call ptr @getp(i64 %x)
  %f = getelementptr inbounds %S, ptr %p, i64 0, i32 1
  call void @free(ptr %f)
  ret void
}
""", [], failures)
    if out:
        expect(out.count("getp(x)") == 1, "free_side_effect_base",
               "side-effecting base evaluated exactly once", failures)
        expect("+ 8UL" in out, "free_side_effect_base",
               "base field rewrite keeps byte offset", failures)
    clang_check(clang, c_path, "free_side_effect_base", [], failures)

    out, c_path = run_notdec(
        exe, work, "free_user_defined", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
%S = type { i8, i64 }
define void @free(ptr %p) {
entry:
  ret void
}
define void @caller(ptr %p) {
entry:
  %f = getelementptr inbounds %S, ptr %p, i64 0, i32 1
  call void @free(ptr %f)
  ret void
}
""", [], failures)
    if out:
        expect("free(&((struct S *)p)->field_1);" in out,
               "free_user_defined",
               "user-defined free callee is not rewritten", failures)
    clang_check(clang, c_path, "free_user_defined", [], failures)

    # --- C1-11: coalescing exposes a trailing label -> append (void)0; ---
    out, c_path = run_notdec(
        exe, work, "coalesce_exposed_trailing_label", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
define i32 @FUN_509f(i1 %b1, i1 %b2, i1 %b3, i1 %b4, i32 %s1, i32 %s2, ptr %p) {
entry:
  %RSI.range_summary_ssa656.off0.reg2mem = alloca i32, align 4
  br label %bb_5126
bb_5126:
  br i1 %b1, label %bb_5130, label %bb_5126
bb_5130:
  br i1 %b2, label %bb_5279_dup4, label %bb_513f
bb_513f:
  br i1 %b3, label %bb_52c8, label %bb_520b
bb_520b:
  switch i32 %s1, label %bb_521f [
    i32 68, label %bb_52c8
    i32 105, label %bb_52a5
  ]
bb_521f:
  store i32 0, ptr %RSI.range_summary_ssa656.off0.reg2mem, align 4
  br label %bb_52c8
bb_5279_dup4:
  ret i32 1
bb_52a5:
  %unique_4700_8277 = add i64 0, 0
  %notdec_ram_ptr278 = inttoptr i64 %unique_4700_8277 to ptr
  br label %bb_52c8
bb_52c8:
  br i1 %b4, label %bb_545b, label %bb_52d6
bb_52d6:
  switch i32 %s2, label %native_indirect_default_52d6 [
    i32 -28982, label %bb_5312
    i32 -28653, label %bb_545b
  ]
bb_5312:
  ret i32 0
bb_545b:
  %unique_6b00_8461 = load i64, ptr %p, align 1
  ret i32 0
native_indirect_default_52d6:
  unreachable
}
""", ["--algo=structured-sailr"], failures)
    if out:
        expect(
            re.search(
                r"(?m)^[ \t]*structured_block_\d+:[ \t]*\n"
                r"[ \t]*\(void\)0;",
                out) is not None,
            "coalesce_exposed_trailing_label",
            "trailing label exposed after coalescing gets (void)0;",
            failures)
        expect("(void)(void)0" not in out,
               "coalesce_exposed_trailing_label",
               "no double-wrapped (void)(void)0;", failures)
        expect(out.count("(void)0;") == 1,
               "coalesce_exposed_trailing_label",
               "exactly one (void)0; marker", failures)
    clang_check(
        clang, c_path, "coalesce_exposed_trailing_label",
        ["-Werror=c23-extensions", "-Werror=unused-value"], failures)

    # --- C1-12c: if followed by do-while has no redundant else goto ---
    out, c_path = run_notdec(
        exe, work, "if_followed_by_dowhile", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
@g = global i32 0
define i32 @if_do_while(i32 %x) {
entry:
  store i32 0, ptr @g
  %c = icmp eq i32 %x, 0
  br i1 %c, label %then, label %body
then:
  store i32 100, ptr @g
  br label %body
body:
  %v = load i32, ptr @g
  %v2 = add i32 %v, 1
  store i32 %v2, ptr @g
  %cc = icmp eq i32 %v2, 3
  br i1 %cc, label %cont, label %other
cont:
  %v3 = load i32, ptr @g
  %v4 = add i32 %v3, 10
  store i32 %v4, ptr @g
  br label %latch
other:
  br label %latch
latch:
  %w = load i32, ptr @g
  %cond = icmp slt i32 %w, 15
  br i1 %cond, label %body, label %exit
exit:
  %r = load i32, ptr @g
  ret i32 %r
}
""", [], failures)
    if out:
        expect("do {" in out and "} while (g < 15);" in out,
               "if_followed_by_dowhile",
               "do-while body and condition rendered", failures)
        expect(
            re.search(r"else\s*\{\s*goto\s+structured_block_", out) is None,
            "if_followed_by_dowhile",
            "no redundant else goto into do-while body", failures)
        expect("goto structured_block_" not in out,
               "if_followed_by_dowhile",
               "no goto into do-while body", failures)
    clang_check(clang, c_path, "if_followed_by_dowhile",
                ["-Werror=return-type"], failures)

    # --- C1-12: shared terminal return + copied unreachable blocks -------
    out, c_path = run_notdec(
        exe, work, "shared_return_path", r"""
target datalayout = "e-p:64:64"
target triple = "x86_64-unknown-linux-gnu"
@g = global i64 0
define i64 @shared_ret(i64 %x, i64 %y) {
entry:
  %c0 = icmp eq i64 %x, 0
  br i1 %c0, label %ret, label %loop
loop:
  %i = phi i64 [ 0, %entry ], [ %next, %latch ]
  %c1 = icmp eq i64 %y, 0
  br i1 %c1, label %ret, label %latch
latch:
  %next = add i64 %i, 1
  %c2 = icmp slt i64 %next, %x
  br i1 %c2, label %loop, label %done
ret:
  store i64 %x, ptr @g
  %v = add i64 %x, 10
  ret i64 %v
done:
  ret i64 0
}
""", [], failures)
    if out:
        expect(out.count("return x + 10L;") >= 2, "shared_return_path",
               "multi-predecessor return body emitted on every path",
               failures)
        expect(out.count("g = x;") >= 2, "shared_return_path",
               "shared return side effect emitted on every path",
               failures)
    clang_check(clang, c_path, "shared_return_path",
                ["-Werror=return-type"], failures)

    out, c_path = run_notdec(
        exe, work, "copied_empty_unreachable_block", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
define i64 @multi_switch_empty(i64 %x) {
entry:
  switch i64 %x, label %trap [ i64 0, label %case0 i64 1, label %case1 ]
case0:
  switch i64 %x, label %trap [ i64 0, label %ok i64 7, label %other ]
case1:
  ret i64 2
ok:
  ret i64 3
other:
  ret i64 4
trap:
  unreachable
}
""", ["--algo=structured-sailr"], failures)
    if out:
        expect(out.count("__builtin_unreachable();") >= 2,
               "copied_empty_unreachable_block",
               "empty trap copies emit __builtin_unreachable()", failures)
        expect(
            re.search(
                r"(?m)^[ \t]*structured_block_\d+:[ \t]*\n"
                r"[ \t]*__builtin_unreachable\(\);$",
                out) is not None,
            "copied_empty_unreachable_block",
            "copied empty trap block emits __builtin_unreachable()",
            failures)
        expect("return 0;" not in out, "copied_empty_unreachable_block",
               "no fake return 0 inserted for empty unreachable path",
               failures)
    clang_check(clang, c_path, "copied_empty_unreachable_block",
                ["-Werror=return-type"], failures)

    # Keep the pre-existing payload-bearing copy regression too.
    out, c_path = run_notdec(
        exe, work, "copied_unreachable_block", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
declare void @die(i64)
define i64 @multi_switch(i64 %x) {
entry:
  switch i64 %x, label %trap [ i64 0, label %case0 i64 1, label %case1 ]
case0:
  switch i64 %x, label %trap [ i64 0, label %ok i64 7, label %other ]
case1:
  ret i64 2
ok:
  ret i64 3
other:
  ret i64 4
trap:
  call void @die(i64 1)
  unreachable
}
""", [], failures)
    if out:
        expect(out.count("__builtin_unreachable();") >= 2,
               "copied_unreachable_block",
               "unreachable emitted for both terminal block copies", failures)
        expect("return 0;" not in out, "copied_unreachable_block",
               "no fake return 0 inserted for unreachable path", failures)
    clang_check(clang, c_path, "copied_unreachable_block",
                ["-Werror=return-type"], failures)

    out, c_path = run_notdec(
        exe, work, "pure_unreachable_tail", r"""
target datalayout = "e-p:64:64-i64:64"
target triple = "x86_64-unknown-linux-gnu"
define i32 @only_unreachable() {
entry:
  unreachable
}
""", [], failures)
    if out:
        expect("__builtin_unreachable();" in out, "pure_unreachable_tail",
               "LLVM unreachable path emits __builtin_unreachable()",
               failures)
        expect("return 0;" not in out, "pure_unreachable_tail",
               "no fake return 0 inserted for unreachable-only function",
               failures)
    clang_check(clang, c_path, "pure_unreachable_tail",
                ["-Werror=return-type"], failures)

    if cleanup:
        shutil.rmtree(work, ignore_errors=True)

    if failures:
        print("\n".join(failures))
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
