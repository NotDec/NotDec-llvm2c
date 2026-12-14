#!/usr/bin/env python3
"""Regression tests for three pure-C codegen syntax bug classes.

1. Zero-fixed-parameter variadic declarations (`declare i64 @__uflow(...)`)
   must print as `extern ... __uflow();`, not `__uflow(...)`
   ("ISO C requires a named parameter before '...'"). Variadic
   prototypes with a named parameter (printf) must be unaffected.
2. Integer literals wider than 64 bits must print as an exact
   high/low 64-bit split through unsigned __int128, not as a bare
   decimal that no C integer type can represent. Values fitting in
   64 bits keep plain decimal printing.
3. Switch cases sharing one target must render the shared body once
    (labels chained), and every `goto structured_block_N;` in the
    output must have a matching `structured_block_N:` definition in
    the same function (no label redefinition / undeclared label).
4. B3b anonymous-struct inlining: an auto-named layout struct/union
   whose only printed use in the whole TU is the direct value type of a
   single variable (or an exclusively-owned field of an inlined parent)
   prints inline as `struct { ... } var;` with no top-level named
   definition; any additional printed use (e.g. an explicit cast to
   `struct struct_2 *`) keeps the named top-level definition. Setting
   NOTDEC_DISABLE_ANON_INLINE_STRUCT=1 restores the named form.

Each generated .c file is additionally checked with
`clang -fsyntax-only` when a clang binary is available (env
NOTDEC_TEST_CLANG, else the repo-local LLVM 22 build).
"""

import argparse
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path


def find_clang() -> Path | None:
    env = os.environ.get("NOTDEC_TEST_CLANG")
    candidates = []
    if env:
        candidates.append(Path(env))
    here = Path(__file__).resolve()
    for parent in here.parents:
        candidates.append(parent / "llvm-22.1.0.obj" / "bin" / "clang")
    candidates.append(
        Path("/sn640/NotDec/llvm-22.1.0.obj/bin/clang"))
    found = shutil.which("clang")
    if found:
        candidates.append(Path(found))
    for cand in candidates:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def check_labels_defined(output: str, case: str, failures: list[str]) -> None:
    """Every goto target label must be defined in the same function."""
    # Split output into function bodies crudely by top-level definitions:
    # collect (goto targets, definitions) per function chunk delimited by
    # lines ending with "{ " at column 0 -- simpler: check globally that
    # every goto label is defined somewhere in the same *function* by
    # scanning function segments.
    segments = re.split(r"(?m)^(?=(?:static |extern |unsigned |signed |void |int |long |char |float |double ))", output)
    for seg in segments:
        gotos = set(re.findall(r"goto (structured_block_\d+)\s*;", seg))
        defs = set(re.findall(r"(?m)^\s*(structured_block_\d+):", seg))
        for name in gotos - defs:
            failures.append(f"{case}: goto to undeclared label {name}")


def run_and_check(exe: Path, clang: Path | None, work: Path, name: str,
                  ir: str, failures: list[str],
                  env_extra: dict | None = None,
                  algo: str = "structured-phoenix") -> str:
    ll_path = work / f"{name}.ll"
    c_path = work / f"{name}.c"
    ll_path.write_text(ir.strip() + "\n")
    env = None
    if env_extra is not None:
        env = dict(os.environ)
        env.update(env_extra)
    proc = subprocess.run(
        [str(exe), str(ll_path), "-o", str(c_path),
         f"--algo={algo}"],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        env=env)
    if proc.returncode != 0:
        failures.append(f"{name}: notdec-llvm2c failed\n{proc.stdout}")
        return ""
    if not c_path.exists():
        failures.append(f"{name}: missing output .c\n{proc.stdout}")
        return ""
    output = c_path.read_text()
    check_labels_defined(output, name, failures)
    # No label may be defined twice within one function segment.
    segments = re.split(r"(?m)^(?=(?:static |extern |unsigned |signed |void |int |long |char |float |double ))", output)
    for seg in segments:
        defs = re.findall(r"(?m)^\s*(structured_block_\d+):", seg)
        for label in set(defs):
            if defs.count(label) > 1:
                failures.append(f"{name}: label {label} defined {defs.count(label)}x in one function")
    if clang is not None:
        proc = subprocess.run(
            [str(clang), "-fsyntax-only", str(c_path)],
            text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        if proc.returncode != 0:
            failures.append(f"{name}: clang -fsyntax-only failed\n{proc.stdout}")
    else:
        print(f"{name}: clang not found, skipping -fsyntax-only check")
    return output


def expect(cond: bool, case: str, what: str, failures: list[str]) -> None:
    if not cond:
        failures.append(f"{case}: expected {what}")


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--notdec-llvm2c", required=True, type=Path)
    parser.add_argument("--work-dir", type=Path, default=None)
    args = parser.parse_args()

    exe = args.notdec_llvm2c
    if not exe.exists():
        print(f"missing executable: {exe}", file=sys.stderr)
        return 2
    clang = find_clang()
    work = args.work_dir
    cleanup = False
    if work is None:
        import tempfile
        work = Path(tempfile.mkdtemp(prefix="cgen-syntax-regressions-"))
        cleanup = True
    work.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []

    # --- Case 1: zero-fixed-parameter variadic declaration -----------
    out = run_and_check(exe, clang, work, "zero_arg_variadic", r"""
declare i64 @__uflow(...)
declare i32 @printf(ptr, ...)

define i64 @main() {
entry:
  %v = call i64 (...) @__uflow()
  %p = call i32 (ptr, ...) @printf(ptr null, i64 %v)
  ret i64 %v
}
""", failures)
    if out:
        expect(re.search(r"__uflow\s*\(\s*\)\s*;", out) is not None,
               "zero_arg_variadic", "`__uflow();` declaration", failures)
        expect("__uflow(...)" not in out,
               "zero_arg_variadic", "no `__uflow(...)` spelling", failures)
        expect(re.search(r"printf\([^;\n]*,\s*\.\.\.\s*\)", out) is not None,
               "zero_arg_variadic", "`printf(..., ...)` keeps named-param variadic", failures)

    # --- Case 2: >64-bit integer literals ----------------------------
    # 533682752796491037831425 == 0x7103_7101 (hi=0x7103, lo=0x7101)
    # INT128_MIN pattern: hi=0x8000000000000000, lo=0x0
    out = run_and_check(exe, clang, work, "wide_int_literal", r"""
declare void @sink128(i128)

define i32 @main() {
entry:
  call void @sink128(i128 533682752796491037831425)
  call void @sink128(i128 -170141183460469231731687303715884105728)
  call void @sink128(i128 42)
  call void @sink128(i128 -1)
  ret i32 0
}
""", failures)
    if out:
        expect("533682752796491037831425" not in re.sub(r"0x[0-9a-fA-F]+ULL", "", out),
               "wide_int_literal", "no bare >64-bit decimal literal", failures)
        expect("0x7103ULL" in out and "0x7101ULL" in out,
               "wide_int_literal", "hi/lo chunks 0x7103/0x7101 present", failures)
        expect(re.search(r"\(\s*\(\s*unsigned __int128\s*\)\s*0x7103ULL\s*<<\s*64\s*\)\s*\|\s*0x7101ULL\s*\)", out) is not None,
               "wide_int_literal", "`((unsigned __int128)0x7103ULL << 64) | 0x7101ULL`", failures)
        expect("0x8000000000000000ULL" in out,
               "wide_int_literal", "INT128_MIN hi chunk present", failures)
        expect(re.search(r"(?m)^.*\b42\b.*$", out) is not None,
               "wide_int_literal", "small literal 42 stays plain decimal", failures)

    # --- Case 3a: switch cases sharing one target --------------------
    out = run_and_check(exe, clang, work, "switch_shared_target", r"""
declare void @a()
declare void @b()

define i32 @main(i32 %x) {
entry:
  switch i32 %x, label %default [
    i32 1, label %shared
    i32 2, label %shared
    i32 3, label %other
  ]

shared:
  call void @a()
  br label %exit

other:
  call void @b()
  br label %exit

default:
  br label %exit

exit:
  ret i32 0
}
""", failures)
    if out:
        expect(len(re.findall(r"(?m)^\s*a\(\);", out)) == 1,
               "switch_shared_target", "shared case body rendered exactly once", failures)
        expect("case 1:" in out and "case 2:" in out,
               "switch_shared_target", "both case labels present", failures)
        expect(len(re.findall(r"(?m)^\s*b\(\);", out)) == 1,
               "switch_shared_target", "other case body rendered once", failures)

    # --- Case 3b: diamond whose then-block is also entered from elsewhere
    out = run_and_check(exe, clang, work, "goto_diamond_shared_then", r"""
declare void @a()
declare void @b()

define i32 @main(i32 %x, i32 %y) {
entry:
  %cx = icmp eq i32 %x, 0
  br i1 %cx, label %check_y, label %then

check_y:
  %cy = icmp eq i32 %y, 0
  br i1 %cy, label %then, label %else

then:
  call void @a()
  br label %join

else:
  call void @b()
  br label %join

join:
  ret i32 0
}
""", failures)
    if out:
        expect("a();" in out and "b();" in out,
               "goto_diamond_shared_then", "both diamond arms present", failures)

    # --- Case 3c: loop-header switch continue arm targeted by another block
    out = run_and_check(exe, clang, work,
                        "loop_switch_continue_arm_external_goto", r"""
declare void @a()
declare void @b()
declare void @c()
declare void @d()
declare void @e()
declare void @f()
declare void @g()

define i32 @foo(i32 %x, i32 %y) {
entry:
  br label %loop

loop:
  switch i32 %x, label %default [
    i32 0, label %case0
    i32 37, label %check
  ]

case0:
  call void @a()
  %c0 = icmp eq i32 %x, 1
  br i1 %c0, label %done0, label %done1

default:
  call void @b()
  br label %loop

check:
  call void @c()
  %cond = icmp eq i32 %y, 37
  br i1 %cond, label %default, label %exit1

exit1:
  call void @e()
  %c1 = icmp eq i32 %y, 2
  br i1 %c1, label %done0, label %done1

done0:
  call void @f()
  ret i32 0

done1:
  call void @g()
  ret i32 1
}
""", failures)
    if out:
        expect("default:" in out and "continue;" in out,
               "loop_switch_continue_arm_external_goto",
               "default continue arm folded into switch", failures)
        default_label = re.search(
            r"default:\s*\{\s*(structured_block_\d+):", out)
        expect(default_label is not None,
               "loop_switch_continue_arm_external_goto",
               "default arm emits structured_block label", failures)
        if default_label:
            label = default_label.group(1)
            expect(f"goto {label};" in out,
                   "loop_switch_continue_arm_external_goto",
                   f"case 37 block gotos {label}", failures)

    # --- Case 4a (B3b): single direct local use inlines ----------------
    anon_ir = r"""
%struct.1 = type { i32, i32 }
define i32 @main() {
entry:
  %s = alloca %struct.1, align 8
  %p = getelementptr inbounds %struct.1, ptr %s, i32 0, i32 0
  store i32 42, ptr %p, align 4
  %q = getelementptr inbounds %struct.1, ptr %s, i32 0, i32 1
  %v = load i32, ptr %q, align 4
  ret i32 %v
}
"""
    out = run_and_check(exe, clang, work, "anon_inline_single_use",
                        anon_ir, failures)
    if out:
        expect(re.search(r"struct\s*\{\s*\n\s*int field_0;", out) is not None,
               "anon_inline_single_use", "`struct { ... }` inline definition", failures)
        expect(re.search(r"(?m)^\s*\}\s*s;", out) is not None,
               "anon_inline_single_use", "`} s;` host variable after inline body", failures)
        expect("struct struct_1 {" not in out,
               "anon_inline_single_use", "no top-level `struct struct_1 {`", failures)
        expect("struct struct_1 s;" not in out,
               "anon_inline_single_use", "no named host declaration", failures)

    # --- Case 4b (B3b): extra cast use keeps the named definition -----
    out = run_and_check(exe, clang, work, "anon_inline_cast_retained", r"""
%struct.2 = type { i32, i32 }
define i32 @foo(ptr %p) {
entry:
  %s = alloca %struct.2, align 8
  %cast = bitcast ptr %p to %struct.2*
  %q = getelementptr inbounds %struct.2, ptr %cast, i32 0, i32 1
  %v = load i32, ptr %q, align 4
  %r = getelementptr inbounds %struct.2, ptr %s, i32 0, i32 0
  store i32 %v, ptr %r, align 4
  ret i32 %v
}
""", failures)
    if out:
        expect("struct struct_2 {" in out,
               "anon_inline_cast_retained", "top-level `struct struct_2 {` retained", failures)
        expect("struct struct_2 s;" in out,
               "anon_inline_cast_retained", "named host declaration retained", failures)
        expect("(struct struct_2 *)" in out,
               "anon_inline_cast_retained", "explicit cast use present (ref_count >= 2)", failures)
        expect(re.search(r"struct\s*\{", out) is None,
               "anon_inline_cast_retained", "no anonymous inline body", failures)

    # --- Case 4c (B3b): exclusively-owned nested field inlines --------
    out = run_and_check(exe, clang, work, "anon_inline_nested", r"""
%struct.3 = type { %struct.4, i32 }
%struct.4 = type { i32, i32 }
define i32 @main() {
entry:
  %s = alloca %struct.3, align 8
  %q = getelementptr inbounds %struct.3, ptr %s, i32 0, i32 1
  %v = load i32, ptr %q, align 4
  ret i32 %v
}
""", failures)
    if out:
        expect(len(re.findall(r"struct\s*\{", out)) == 2,
               "anon_inline_nested", "outer and inner anonymous bodies", failures)
        expect("struct struct_3" not in out and "struct struct_4" not in out,
               "anon_inline_nested", "no named struct_3/struct_4 anywhere", failures)

    # --- Case 4d (B3b): env toggle restores the named definition ------
    out = run_and_check(exe, clang, work, "anon_inline_disabled",
                        anon_ir, failures,
                        env_extra={"NOTDEC_DISABLE_ANON_INLINE_STRUCT": "1"})
    if out:
        expect("struct struct_1 {" in out,
               "anon_inline_disabled", "top-level `struct struct_1 {` restored", failures)
        expect("struct struct_1 s;" in out,
               "anon_inline_disabled", "named host declaration restored", failures)
        expect(re.search(r"struct\s*\{", out) is None,
               "anon_inline_disabled", "no anonymous inline body when disabled", failures)

    # --- Case 4e (B3b): function parameter use keeps named definition --
    out = run_and_check(exe, clang, work, "anon_inline_param_retained", r"""
%struct.5 = type { i32, i32 }
declare void @ext_take(%struct.5 %x)
define i32 @main() {
entry:
  %s = alloca %struct.5, align 8
  ret i32 0
}
""", failures)
    if out:
        expect("struct struct_5 {" in out,
               "anon_inline_param_retained",
               "top-level `struct struct_5 {` retained", failures)
        expect("struct struct_5 s;" in out,
               "anon_inline_param_retained",
               "named local declaration retained", failures)
        expect(re.search(r"struct\s*\{", out) is None,
               "anon_inline_param_retained",
               "no anonymous inline body", failures)

    # --- Case 5a: functions returning array/vector decay to char * -----
    out = run_and_check(exe, clang, work, "array_vec_return_decl", r"""
declare [32 x i8] @ext_ret_array(i8 %x)
declare <32 x i8> @ext_ret_vec(i8 %x)

define i32 @main() {
entry:
  %a = call [32 x i8] @ext_ret_array(i8 1)
  %v = call <32 x i8> @ext_ret_vec(i8 2)
  ret i32 0
}
""", failures)
    if out:
        expect(re.search(r"\bchar\s*\*\s*ext_ret_array\s*\(", out) is not None,
               "array_vec_return_decl", "`char *ext_ret_array(...)` declaration", failures)
        expect(re.search(r"\bchar\s*\*\s*ext_ret_vec\s*\(", out) is not None,
               "array_vec_return_decl", "`char *ext_ret_vec(...)` declaration", failures)
        expect(re.search(r"\bext_ret_(?:array|vec)\b[^;]*\)\s*\[", out) is None,
               "array_vec_return_decl", "no array-returning function declaration", failures)

    # --- Case 5b: defined array-return function and indirect call ------
    out = run_and_check(exe, clang, work, "array_return_def_indirect", r"""
define [32 x i8] @ret_array_def(i8 %x) {
entry:
  %buf = alloca [32 x i8], align 1
  %p = getelementptr inbounds [32 x i8], ptr %buf, i64 0, i64 0
  store i8 %x, ptr %p
  %r = load [32 x i8], ptr %buf
  ret [32 x i8] %r
}

define i32 @call_indirect(ptr %fp) {
entry:
  %r = call [32 x i8] %fp()
  ret i32 0
}
""", failures)
    if out:
        expect(re.search(r"\bchar\s*\*\s*ret_array_def\s*\(", out) is not None,
               "array_return_def_indirect",
               "`char *ret_array_def(...)` definition", failures)
        expect(re.search(r"\bret_array_def\b[^;]*\)\s*\[", out) is None,
               "array_return_def_indirect",
               "no array-returning ret_array_def signature", failures)
        expect(re.search(r"\bchar\s*\*\s*\(\s*\*\s*\)", out) is not None,
               "array_return_def_indirect",
               "indirect call cast returns decayed `char *`", failures)

    # --- Case 6: nested loops + inner switch + multiple exits must not
    # absorb an ExternalPlaceholder into the inner natural loop. ---------
    # After one inner-loop exit edge is virtualized, the placeholder for the
    # other exit has no active predecessors. If it is selected as the region
    # entry/dominator, the inner loop absorbs it and the enclosing overlay
    # renders the same block again (old SAILR/Phoenix shared reducer emitted
    # `structured_block_7:` twice). SAILR uses the shared Phoenix reducers.
    out = run_and_check(exe, clang, work, "nested_loop_switch_placeholder", r"""
declare void @a()
declare i32 @ext(i32)

define i32 @nest_switch(i32 %x, i32 %n) {
entry:
  %i = alloca i32
  %j = alloca i32
  %k = alloca i32
  store i32 0, ptr %i
  br label %outer.hdr

outer.hdr:
  store i32 0, ptr %j
  br label %mid.hdr

mid.hdr:
  store i32 0, ptr %k
  br label %inner.hdr

inner.hdr:
  %k0 = load i32, ptr %k
  %c1 = icmp eq i32 %k0, %x
  br i1 %c1, label %sw, label %inner.latch

inner.latch:
  %k1 = load i32, ptr %k
  %c2 = icmp eq i32 %k1, %n
  br i1 %c2, label %inner.hdr, label %mid.exit

sw:
  switch i32 %x, label %mid.exit [
    i32 44, label %sw.case
    i32 0, label %sw.case
  ]

sw.case:
  %u = call i32 @ext(i32 %x)
  %c3 = icmp eq i32 %u, 0
  br i1 %c3, label %mid.exit, label %outer.exit

mid.exit:
  %k2 = load i32, ptr %k
  %c4 = icmp eq i32 %k2, 0
  br i1 %c4, label %mid.return, label %mid.latch

mid.latch:
  %k3 = load i32, ptr %k
  %k4 = add i32 %k3, 1
  store i32 %k4, ptr %k
  call void @a()
  br label %mid.hdr

outer.exit:
  %j0 = load i32, ptr %j
  %c5 = icmp eq i32 %j0, 0
  br i1 %c5, label %done, label %outer.latch

outer.latch:
  %j1 = load i32, ptr %j
  %j2 = add i32 %j1, 1
  store i32 %j2, ptr %j
  call void @a()
  br label %outer.hdr

done:
  ret i32 1

mid.return:
  %i0 = load i32, ptr %i
  %c6 = icmp eq i32 %i0, 0
  br i1 %c6, label %tail.call, label %tail.a

tail.a:
  call void @a()
  br label %tail.end

tail.call:
  %r = call i32 @ext(i32 %n)
  br label %tail.end

tail.end:
  unreachable
}
""", failures, algo="structured-sailr")
    if out:
        expect("switch (x)" in out,
               "nested_loop_switch_placeholder", "switch is rendered", failures)
        expect("structured_block_" in out,
               "nested_loop_switch_placeholder",
               "structured labels are rendered", failures)

    # --- Case 7a: local struct alloca address as va_arg operand --------
    # Mirrors coreutils/nohup: `__builtin_va_arg(&notdec_stack_native, T)`
    # must become `__builtin_va_arg(*(__builtin_va_list *)&notdec_stack_native, T)`.
    out = run_and_check(exe, clang, work, "va_arg_stack_alloca", r"""
%struct.native = type { i64, i64 }

define i32 @main() {
entry:
  %notdec_stack_native = alloca %struct.native, align 8
  %v = va_arg ptr %notdec_stack_native, i32
  ret i32 %v
}
""", failures)
    if out:
        expect("__builtin_va_arg(*(__builtin_va_list *)" in out,
               "va_arg_stack_alloca",
               "va_arg operand cast to __builtin_va_list *", failures)
        expect("&notdec_stack_native" in out,
               "va_arg_stack_alloca",
               "local struct alloca address operand", failures)

    # --- Case 7b: function ptr parameter as va_arg operand -------------
    out = run_and_check(exe, clang, work, "va_arg_ptr_param", r"""
define i64 @read_va(ptr %arg0) {
entry:
  %v = va_arg ptr %arg0, i64
  ret i64 %v
}
""", failures)
    if out:
        expect("__builtin_va_arg(*(__builtin_va_list *)" in out,
               "va_arg_ptr_param",
               "va_arg operand cast to __builtin_va_list *", failures)

    if cleanup:
        shutil.rmtree(work, ignore_errors=True)
    if failures:
        print("FAILURES:")
        for f in failures:
            print(f"  - {f}")
        return 1
    print("cgen-syntax-regressions: all cases passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
