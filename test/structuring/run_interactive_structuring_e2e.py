#!/usr/bin/env python3
"""End-to-end coverage for --cfg-inspect / --cfg-check / --cfg-apply.

The sample IR is intentionally small; its automatic structuring now emits
a goto-free structured loop (`while (x == 0)`). Applying a verified
Skeleton DSL is still exercised before the normal --structuring-config
render.
"""

import argparse
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[4]

IR = r"""
declare void @tick()

define i32 @e2e(i32 %x, i32 %y) {
entry:
  br label %head

head:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %body, label %exit

body:
  call void @tick()
  %c1 = icmp eq i32 %y, 0
  br i1 %c1, label %done, label %cont

cont:
  br label %head

done:
  ret i32 1

exit:
  ret i32 0
}
"""

VALID_SKELETON = """\
B0;
while (c0) {
  B3;
  if (c1) {
    B4;
    return;
  }
}
B2;
"""

WRONG_SKELETON = """\
B0;
while (!c0) {
  B3;
  if (c1) {
    B4;
    return;
  }
}
B2;
"""

MATERIALIZE_SKELETON = """\
int state = 0;
B0;
while (!( !c0 || false )) {
  state = 1;
  B3;
  if (c1) {
    B4;
    return;
  }
}
if (state == 1) {
  B2;
} else {
  B2;
}
"""

LOCAL_LOOP_IR = r"""
declare void @tick()

define void @local_loop_override(i32 %x, i32 %y) {
entry:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %exit, label %loop

loop:
  %i = phi i32 [ 0, %entry ], [ %next, %latch ]
  call void @tick()
  %next = add i32 %i, 1
  %c1 = icmp eq i32 %next, 3
  br i1 %c1, label %mid, label %latch

mid:
  call void @tick()
  %c3 = icmp slt i32 %next, %y
  br i1 %c3, label %latch, label %exit

latch:
  %c2 = icmp ne i32 %next, 7
  br i1 %c2, label %loop, label %exit

exit:
  ret void
}
"""

LOCAL_LOOP_SKELETON = """\
while (true) {
  B1;
  if (c0) {
    B2;
    if (!c1) {
      break;
    }
  }
  B3;
  if (!c2) {
    break;
  }
}
"""

SWITCH_IR = r"""
declare void @tick()

define i32 @switch_e2e(i32 %x) {
entry:
  switch i32 %x, label %default [ i32 0, label %case0 i32 1, label %case1 i32 2, label %case2 ]
case0:
  call void @tick()
  ret i32 10
case1:
  ret i32 20
case2:
  ret i32 40
default:
  ret i32 30
}
"""

SWITCH_SKELETON = """\
B0;
switch (s0) {
  case 0:
    B3;
    return;
  case 1:
    B2;
    return;
  case 2:
    B1;
    return;
  default:
    B4;
    return;
}
"""

SWITCH_OFFSET_IR = r"""
declare void @tick()

define i32 @switch_offset_base(i32 %x) {
entry:
  switch i32 %x, label %default [ i32 0, label %case0 i32 1, label %case1 i32 2, label %case2 ]
case0:
  call void @tick()
  ret i32 10
case1:
  ret i32 20
case2:
  ret i32 40
default:
  ret i32 30
}

define i32 @switch_offset_shifted(i32 %x) {
entry:
  call void @tick()
  switch i32 %x, label %default [ i32 0, label %case0 i32 1, label %case1 i32 2, label %case2 ]
case0:
  call void @tick()
  ret i32 10
case1:
  ret i32 20
case2:
  ret i32 40
default:
  ret i32 30
}

define i32 @switch_offset_negative(i32 %x) {
entry:
  call void @tick()
  switch i32 %x, label %default [ i32 -1, label %neg i32 5, label %pos ]
neg:
  ret i32 -1
pos:
  ret i32 5
default:
  ret i32 0
}
"""

SWITCH_OFFSET_SKELETON = """\
B0;
switch (s0) {
  case 0:
    B3;
    return;
  case 1:
    B2;
    return;
  case 2:
    B1;
    return;
  default:
    B4;
    return;
}
"""

SWITCH_NEGATIVE_SKELETON = """\
B0;
switch (s0) {
  case -1:
    B2;
    return;
  case 5:
    B1;
    return;
  default:
    B3;
    return;
}
"""

SWITCH_UNREACHABLE_IR = r"""
define i32 @switch_unreachable(i32 %x) {
entry:
  switch i32 %x, label %default [ i32 0, label %trap i32 1, label %ok ]
trap:
  unreachable
ok:
  ret i32 2
default:
  ret i32 3
}
"""

SWITCH_UNREACHABLE_SKELETON = """\
switch (s0) {
  case 0:
    unreachable;
  case 1:
    B1;
    return;
  default:
    B3;
    return;
}
"""

SWITCH_UNREACHABLE_WHILE_SKELETON = """\
switch (s0) {
  case 0:
    while (true) {
    }
  case 1:
    B1;
    return;
  default:
    B3;
    return;
}
"""

LOCAL_RETURN_IR = r"""
declare void @tick()

define i32 @local_return_override(i32 %x, i32 %y) {
entry:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %region_head, label %after
region_head:
  call void @tick()
  %c1 = icmp eq i32 %x, 1
  br i1 %c1, label %ret1, label %after
ret1:
  ret i32 1
after:
  %c2 = icmp eq i32 %y, 0
  br i1 %c2, label %ret0, label %ret2
ret0:
  ret i32 0
ret2:
  ret i32 2
}
"""

# Equivalent to the entry region [B0, B1, B5] whose B5 block is a Return
# terminal; the negated condition makes the replacement visible in output.
LOCAL_RETURN_SKELETON = """\
B0;
if (c0) {
  B1;
  if (!c1) {
  } else {
    B5;
    return;
  }
}
"""


PARENT_FOLD_IR = r"""
declare void @tick()

define void @parent_fold(i32 %x, i32 %y) {
entry:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %loop, label %after

loop:
  %i = phi i32 [ 0, %entry ], [ %next, %latch ]
  call void @tick()
  %next = add i32 %i, 1
  %c1 = icmp slt i32 %next, %y
  br i1 %c1, label %latch, label %after

latch:
  %c2 = icmp eq i32 %next, 3
  br i1 %c2, label %loop, label %after

after:
  ret void
}
"""

ORPHAN_LABEL_IR = r"""
declare void @left_op()
declare void @right_op()

define i32 @label_reachability(i32 %x) {
entry:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %left, label %right
left:
  %a = add i32 %x, 1
  call void @left_op()
  br label %join
right:
  %b = add i32 %x, 2
  call void @right_op()
  br label %join
join:
  %r = add i32 %x, 3
  ret i32 %r
}
"""

SWITCH_FOLD_IR = r"""
define i32 @switch_fold(i32 %x, i32 %y) {
entry:
  switch i32 %x, label %default [
    i32 0, label %loop_body
    i32 1, label %other
  ]

other:
  ret i32 2

loop_body:
  %i = phi i32 [ 0, %entry ], [ %next, %latch ]
  %next = add i32 %i, 1
  %done = icmp eq i32 %next, %y
  br i1 %done, label %after_loop, label %latch

latch:
  br label %loop_body

after_loop:
  ret i32 1

default:
  ret i32 0
}
"""

ALIAS_FAILURE_FUNCTION = r"""
define i32 @__NAME__(i32 %x, i32 %y) {
entry:
  br label %head
head:
  %c0 = icmp eq i32 %x, 0
  br i1 %c0, label %body, label %exit
body:
  call void @tick()
  %c1 = icmp eq i32 %y, 0
  br i1 %c1, label %done, label %cont
cont:
  br label %head
done:
  ret i32 1
exit:
  ret i32 0
}
"""


def resolve_notdec_llvm2c(exe: Path) -> Path:
    if exe.exists():
        return exe
    fallback = REPO_ROOT / "build/external/NotDec-llvm2c/bin/notdec-llvm2c"
    if fallback.exists():
        return fallback
    return exe


def resolve_top_level_notdec(exe: Path) -> Path:
    candidates = []
    try:
        resolved = exe.resolve()
        for index in (3, 4):
            if len(resolved.parents) > index:
                candidates.append(resolved.parents[index] / "bin/notdec")
        candidates.append(resolved.parent / "notdec")
    except OSError:
        pass
    candidates.append(REPO_ROOT / "build/bin/notdec")
    for candidate in candidates:
        if candidate.exists():
            return candidate
    return candidates[-1]


def resolve_clang() -> Path | None:
    candidates = [
        REPO_ROOT / "llvm-22.1.0.obj/bin/clang",
        Path("/sn640/NotDec/llvm-22.1.0.obj/bin/clang"),
    ]
    for candidate in candidates:
        if candidate.exists():
            return candidate
    return None


def run_cmd(cmd: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )


def function_body(text: str, name: str) -> str:
    match = re.search(
        rf"(?m)^(?:int|void) {re.escape(name)}\([^\n]*\) \{{\n.*?^\}}",
        text,
        re.S,
    )
    if match is None:
        return ""
    return match.group(0)


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--notdec-llvm2c", required=True, type=Path)
    args = parser.parse_args()
    exe = resolve_notdec_llvm2c(args.notdec_llvm2c)
    failures: list[str] = []

    with tempfile.TemporaryDirectory(prefix="notdec-interactive-e2e-") as tmp:
        work = Path(tmp)
        ir_path = work / "e2e.ll"
        ir_path.write_text(IR.strip() + "\n")
        good_path = work / "good.dsl"
        good_path.write_text(VALID_SKELETON)
        bad_path = work / "bad.dsl"
        bad_path.write_text(WRONG_SKELETON)
        materialize_path = work / "materialize.dsl"
        materialize_path.write_text(MATERIALIZE_SKELETON)
        param_indicator_path = work / "param-indicator.dsl"
        param_indicator_path.write_text(MATERIALIZE_SKELETON.replace("state", "x"))
        config_path = work / "structuring.json"
        preview_path = work / "preview.c"
        cheap_preview_path = work / "preview-materialize.c"

        # 1. --cfg-inspect: Mermaid + Blocks & Conditions + current C.
        inspect = run_cmd(
            [str(exe), "--cfg-inspect=e2e", str(ir_path)]
        )
        inspect_out = inspect.stdout + inspect.stderr
        if inspect.returncode != 0:
            failures.append(f"inspect failed:\n{inspect_out}")
        for needle in [
            "flowchart TD",
            "### Region",
            "### Blocks",
            "### Conditions",
            "### Structured C",
            "x == 0",
            "y == 0",
            "while (x == 0)",
            "return 1;",
        ]:
            if needle not in inspect_out:
                failures.append(f"inspect output missing {needle!r}")

        dot_inspect = run_cmd(
            [
                str(exe),
                "--cfg-inspect=e2e",
                "--cfg-format=dot",
                str(ir_path),
            ]
        )
        dot_out = dot_inspect.stdout + dot_inspect.stderr
        if dot_inspect.returncode != 0:
            failures.append(f"dot inspect failed:\n{dot_out}")
        for needle in ["digraph RegionView", "### Blocks", "### Conditions"]:
            if needle not in dot_out:
                failures.append(f"dot inspect output missing {needle!r}")

        # 2. --cfg-check: valid DSL passes with metrics.
        check = run_cmd(
            [
                str(exe),
                "--cfg-check=e2e",
                f"--cfg-skeleton={good_path}",
                str(ir_path),
            ]
        )
        check_out = check.stdout + check.stderr
        if check.returncode != 0:
            failures.append(f"valid check failed:\n{check_out}")
        for needle in [
            "EQUIVALENT",
            "goto_count: 0",
            "label_count: 0",
            "block_copies:",
            "max_nesting_depth:",
        ]:
            if needle not in check_out:
                failures.append(f"valid check output missing {needle!r}")

        # 3. --cfg-apply writes structuring.json and previews the new C.
        apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=e2e",
                f"--cfg-skeleton={good_path}",
                f"--structuring-config={config_path}",
                "-o",
                str(preview_path),
                str(ir_path),
            ]
        )
        apply_out = apply.stdout + apply.stderr
        if apply.returncode != 0:
            failures.append(f"apply failed:\n{apply_out}")
        if not config_path.exists():
            failures.append("apply did not create structuring.json")
        else:
            config = json.loads(config_path.read_text())
            overrides = (
                config.get("functions", {})
                .get("e2e", {})
                .get("overrides", [])
            )
            if len(overrides) != 1:
                failures.append(f"expected one override, got {overrides!r}")
            elif (
                overrides[0].get("region_entry") != 0
                or overrides[0].get("region_exit") is not None
                or len(overrides[0].get("blocks", [])) < 5
                or overrides[0].get("skeleton") != VALID_SKELETON
            ):
                failures.append(f"unexpected override payload: {overrides[0]!r}")
        if not preview_path.exists():
            failures.append("apply did not write the preview C file")
        else:
            preview_body = function_body(preview_path.read_text(), "e2e")
            if "goto " in preview_body or "structured_block_" in preview_body:
                failures.append(f"preview still has goto:\n{preview_body}")
            if "while (x == 0)" not in preview_body:
                failures.append(f"preview missing structured loop:\n{preview_body}")

        # 4. --structuring-config reaches the normal renderer and removes goto.
        rendered_path = work / "rendered.c"
        render = run_cmd(
            [
                str(exe),
                f"--structuring-config={config_path}",
                str(ir_path),
                "-o",
                str(rendered_path),
            ]
        )
        render_out = render.stdout + render.stderr
        if render.returncode != 0:
            failures.append(f"structured render failed:\n{render_out}")
        if not rendered_path.exists():
            failures.append("structured render did not write output C")
        else:
            rendered_body = function_body(rendered_path.read_text(), "e2e")
            if "goto " in rendered_body or "structured_block_" in rendered_body:
                failures.append(
                    f"rendered function still has goto:\n{rendered_body}"
                )
            if "while (x == 0)" not in rendered_body:
                failures.append(
                    f"rendered function missing loop:\n{rendered_body}"
                )

        # 5. Wrong DSL is rejected by --cfg-check and --cfg-apply; the config
        #    file must remain byte-identical on apply failure.
        before_bytes = config_path.read_bytes()
        wrong_check = run_cmd(
            [
                str(exe),
                "--cfg-check=e2e",
                f"--cfg-skeleton={bad_path}",
                str(ir_path),
            ]
        )
        wrong_check_out = wrong_check.stdout + wrong_check.stderr
        if wrong_check.returncode == 0:
            failures.append("wrong check unexpectedly succeeded")
        for needle in ["MISMATCH", "Counterexample"]:
            if needle not in wrong_check_out:
                failures.append(
                    f"wrong check output missing {needle!r}:\n{wrong_check_out}"
                )

        rejected_preview = work / "rejected-preview.c"
        wrong_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=e2e",
                f"--cfg-skeleton={bad_path}",
                f"--structuring-config={config_path}",
                "-o",
                str(rejected_preview),
                str(ir_path),
            ]
        )
        wrong_apply_out = wrong_apply.stdout + wrong_apply.stderr
        if wrong_apply.returncode == 0:
            failures.append("wrong apply unexpectedly succeeded")
        for needle in ["MISMATCH", "Counterexample"]:
            if needle not in wrong_apply_out:
                failures.append(
                    f"wrong apply output missing {needle!r}:\n{wrong_apply_out}"
                )
        if config_path.read_bytes() != before_bytes:
            failures.append("wrong apply modified structuring.json")
        if rejected_preview.exists():
            failures.append("wrong apply wrote a preview file")
        if list(work.glob(config_path.name + ".tmp-*")):
            failures.append("wrong apply left a temporary config file behind")

        # 6. Indicator declaration/assignment/comparison and compound/negated
        #    condition materialization through --cfg-apply + render.
        materialize_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=e2e",
                f"--cfg-skeleton={materialize_path}",
                f"--structuring-config={config_path}",
                "-o",
                str(cheap_preview_path),
                str(ir_path),
            ]
        )
        materialize_out = materialize_apply.stdout + materialize_apply.stderr
        if materialize_apply.returncode != 0:
            failures.append(f"materialize apply failed:\n{materialize_out}")
        if not cheap_preview_path.exists():
            failures.append("materialize apply did not write preview")
        else:
            body = function_body(cheap_preview_path.read_text(), "e2e")
            for needle in [
                "int __notdec_ind_0_state = 0;",
                "__notdec_ind_0_state = 1;",
                "__notdec_ind_0_state == 1",
                "||",
                "!(x == 0)",
            ]:
                if needle not in body:
                    failures.append(
                        f"materialized preview missing {needle!r}:\n{body}"
                    )

        # 7. Direct --structuring-config also enforces CF-GKAT (non-zero +
        #    counterexample), never rendering a non-equivalent body.
        bad_config = work / "bad-structuring.json"
        bad_config.write_text(
            json.dumps(
                {
                    "version": 1,
                    "functions": {
                        "e2e": {
                            "overrides": [
                                {
                                    "region_entry": 0,
                                    "region_exit": None,
                                    "blocks": [0, 1, 2, 3, 4],
                                    "skeleton": WRONG_SKELETON,
                                }
                            ]
                        }
                    },
                }
            )
        )

        # 8. Indicator named like a function parameter must not collide with
        #    the parameter in the generated C declaration.
        param_config_path = work / "structuring-param.json"
        param_preview_path = work / "preview-param.c"
        param_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=e2e",
                f"--cfg-skeleton={param_indicator_path}",
                f"--structuring-config={param_config_path}",
                "-o",
                str(param_preview_path),
                str(ir_path),
            ]
        )
        param_out = param_apply.stdout + param_apply.stderr
        if param_apply.returncode != 0:
            failures.append(f"parameter-name indicator apply failed:\n{param_out}")
        if not param_preview_path.exists():
            failures.append("parameter-name indicator apply did not write preview")
        else:
            body = function_body(param_preview_path.read_text(), "e2e")
            for needle in [
                "int e2e(int x, int y)",
                "int __notdec_ind_0_x = 0;",
                "__notdec_ind_0_x = 1;",
                "__notdec_ind_0_x == 1",
            ]:
                if needle not in body:
                    failures.append(
                        f"parameter-name indicator preview missing {needle!r}:\n{body}"
                    )
            clang = resolve_clang()
            if clang is None:
                failures.append("clang executable not found for syntax check")
            else:
                syntax_check_path = work / "preview-param-syntax.c"
                syntax_check_path.write_text(
                    "void tick(void);\n"
                    + param_preview_path.read_text()
                )
                clang_check = run_cmd(
                    [str(clang), "-fsyntax-only", str(syntax_check_path)]
                )
                if clang_check.returncode != 0:
                    failures.append(
                        "parameter-name indicator preview is invalid C:\n"
                        + clang_check.stdout
                        + clang_check.stderr
                    )

        # 9. Invalid local overrides must be rejected by SESE validation before
        #    any replacement happens.
        invalid_local_cases = [
            (
                "wrong-entry",
                {
                    "region_entry": 0,
                    "region_exit": 2,
                    "blocks": [1, 3],
                    "skeleton": "while (c0) {\n  B3;\n}\n",
                },
                "not listed in blocks",
            ),
            (
                "unreachable-block",
                {
                    "region_entry": 2,
                    "region_exit": 0,
                    "blocks": [2, 4],
                    "skeleton": "return;\n",
                },
                "not reachable",
            ),
            (
                "multiple-external-entries",
                {
                    "region_entry": 3,
                    "region_exit": 4,
                    "blocks": [1, 2, 3],
                    "skeleton": "if (c1) {\n  B4;\n  return;\n}\n",
                },
                "external entry edge",
            ),
        ]
        for case_name, override, expected_error in invalid_local_cases:
            invalid_config = work / f"bad-local-{case_name}.json"
            invalid_config.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "functions": {
                            "e2e": {"overrides": [override]}
                        },
                    }
                )
            )
            invalid_output = work / f"bad-local-{case_name}.c"
            invalid_run = run_cmd(
                [
                    str(exe),
                    f"--structuring-config={invalid_config}",
                    str(ir_path),
                    "-o",
                    str(invalid_output),
                ]
            )
            invalid_out = invalid_run.stdout + invalid_run.stderr
            if invalid_run.returncode == 0:
                failures.append(
                    f"invalid local override {case_name} was accepted:\n{invalid_out}"
                )
            if expected_error not in invalid_out:
                failures.append(
                    f"invalid local override {case_name} missing "
                    f"{expected_error!r} in error:\n{invalid_out}"
                )
            if invalid_output.exists() and invalid_output.read_text().strip():
                failures.append(
                    f"invalid local override {case_name} rendered output C"
                )

        # 10. --cfg-apply --cfg-fold-clean=false must persist fold_clean and
        #     round-trip through direct --structuring-config rendering.
        fold_config_path = work / "structuring-fold.json"
        fold_preview_path = work / "preview-fold.c"
        fold_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=e2e",
                "--cfg-fold-clean=false",
                f"--cfg-skeleton={good_path}",
                f"--structuring-config={fold_config_path}",
                "-o",
                str(fold_preview_path),
                str(ir_path),
            ]
        )
        fold_apply_out = fold_apply.stdout + fold_apply.stderr
        if fold_apply.returncode != 0:
            failures.append(f"fold_clean=false apply failed:\n{fold_apply_out}")
        if not fold_config_path.exists():
            failures.append("fold_clean=false apply did not create config")
        else:
            fold_config = json.loads(fold_config_path.read_text())
            fold_overrides = (
                fold_config.get("functions", {})
                .get("e2e", {})
                .get("overrides", [])
            )
            if len(fold_overrides) != 1:
                failures.append(
                    f"expected one fold_clean override, got {fold_overrides!r}"
                )
            elif fold_overrides[0].get("fold_clean") is not False:
                failures.append(
                    "fold_clean=false was not persisted in structuring.json: "
                    f"{fold_overrides[0]!r}"
                )
        if list(work.glob(fold_config_path.name + ".tmp-*")):
            failures.append("fold_clean=false apply left a temporary config file")
        if not fold_preview_path.exists():
            failures.append("fold_clean=false apply did not write preview")
        else:
            body = function_body(fold_preview_path.read_text(), "e2e")
            if "goto " in body or "structured_block_" in body:
                failures.append(f"fold_clean preview still has goto:\n{body}")
            if "while (x == 0)" not in body:
                failures.append(f"fold_clean preview missing loop:\n{body}")

        fold_render_path = work / "rendered-fold.c"
        fold_render = run_cmd(
            [
                str(exe),
                f"--structuring-config={fold_config_path}",
                str(ir_path),
                "-o",
                str(fold_render_path),
            ]
        )
        fold_render_out = fold_render.stdout + fold_render.stderr
        if fold_render.returncode != 0:
            failures.append(f"fold_clean direct render failed:\n{fold_render_out}")
        if not fold_render_path.exists():
            failures.append("fold_clean direct render did not write output")
        else:
            body = function_body(fold_render_path.read_text(), "e2e")
            if "goto " in body or "structured_block_" in body:
                failures.append(
                    f"fold_clean direct render still has goto:\n{body}"
                )
            if "while (x == 0)" not in body:
                failures.append(f"fold_clean direct render missing loop:\n{body}")

        # Re-applying the same region with a reordered blocks list must replace
        # the existing override (normalized block-set comparison), not append.
        if fold_config_path.exists():
            normalized_doc = json.loads(fold_config_path.read_text())
            overrides = (
                normalized_doc["functions"]["e2e"]["overrides"]
            )
            overrides[0]["blocks"] = list(reversed(overrides[0]["blocks"]))
            fold_config_path.write_text(json.dumps(normalized_doc, indent=2))
            reapply = run_cmd(
                [
                    str(exe),
                    "--cfg-apply=e2e",
                    "--cfg-fold-clean=false",
                    f"--cfg-skeleton={good_path}",
                    f"--structuring-config={fold_config_path}",
                    str(ir_path),
                ]
            )
            reapply_out = reapply.stdout + reapply.stderr
            if reapply.returncode != 0:
                failures.append(
                    f"fold_clean re-apply with reordered blocks failed:\n{reapply_out}"
                )
            else:
                reapply_doc = json.loads(fold_config_path.read_text())
                reapply_overrides = (
                    reapply_doc["functions"]["e2e"]["overrides"]
                )
                if len(reapply_overrides) != 1:
                    failures.append(
                        "re-apply with reordered blocks appended a duplicate "
                        f"override: {reapply_overrides!r}"
                    )

        # 11. semantic.json with the "structuring" path reference must reach
        #     the top-level notdec --interactive-config pipeline.
        top_notdec = resolve_top_level_notdec(exe)
        if not top_notdec.exists():
            failures.append(
                f"top-level notdec executable not found: {top_notdec}"
            )
        else:
            semantic_path = work / "semantic.json"
            semantic_path.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "mode": "auto",
                        "structuring": fold_config_path.name,
                    }
                )
            )
            staged_ir = work / "e2e-staged.ll"
            staged_ir.write_text(
                'target triple = "x86_64-unknown-linux-gnu"\n\n'
                + IR.strip()
                + "\n"
            )
            semantic_out = work / "semantic-out.c"
            semantic_run = run_cmd(
                [
                    str(top_notdec),
                    "--tr-level=2",
                    f"--interactive-config={semantic_path}",
                    str(staged_ir),
                    "-o",
                    str(semantic_out),
                ]
            )
            semantic_run_out = semantic_run.stdout + semantic_run.stderr
            if semantic_run.returncode != 0:
                failures.append(
                    f"notdec --interactive-config with structuring failed:\n"
                    f"{semantic_run_out}"
                )
            if not semantic_out.exists():
                failures.append(
                    "notdec --interactive-config did not write output C"
                )
            else:
                body = function_body(semantic_out.read_text(), "e2e")
                if "goto " in body or "structured_block_" in body:
                    failures.append(
                        f"semantic structuring output still has goto:\n{body}"
                    )
                if "while (x == 0)" not in body:
                    failures.append(
                        f"semantic structuring output missing loop:\n{body}"
                    )

            # 11b. names.json renames @e2e -> renamed_e2e before structuring.
            #     structuring.json must still match an original IR-name key, a
            #     renamed-name key must match directly, and having both keys
            #     must fail loudly instead of silently picking one.
            rename_names_path = work / "names-rename.json"
            rename_names_path.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "values": [
                            {"anchor": "@e2e", "name": "renamed_e2e"}
                        ],
                    }
                )
            )
            base_config = json.loads(config_path.read_text())
            e2e_function_config = base_config["functions"]["e2e"]

            def write_alias_config(path: Path, keys: list[str]) -> None:
                path.write_text(
                    json.dumps(
                        {
                            "version": 1,
                            "functions": {
                                key: e2e_function_config for key in keys
                            },
                        },
                        indent=2,
                    )
                )

            alias_cases = [
                ("original-key", ["e2e"], True),
                ("renamed-key", ["renamed_e2e"], True),
                ("ambiguous-keys", ["e2e", "renamed_e2e"], False),
            ]
            for case_name, keys, expect_success in alias_cases:
                alias_config_path = work / f"structuring-{case_name}.json"
                write_alias_config(alias_config_path, keys)
                alias_semantic_path = work / f"semantic-{case_name}.json"
                alias_semantic_path.write_text(
                    json.dumps(
                        {
                            "version": 1,
                            "mode": "auto",
                            "names": rename_names_path.name,
                            "structuring": alias_config_path.name,
                        }
                    )
                )
                alias_output = work / f"{case_name}.c"
                alias_run = run_cmd(
                    [
                        str(top_notdec),
                        "--tr-level=2",
                        f"--interactive-config={alias_semantic_path}",
                        str(staged_ir),
                        "-o",
                        str(alias_output),
                    ]
                )
                alias_out = alias_run.stdout + alias_run.stderr
                if expect_success:
                    if alias_run.returncode != 0:
                        failures.append(
                            f"alias case {case_name} failed:\n{alias_out}"
                        )
                    elif not alias_output.exists():
                        failures.append(
                            f"alias case {case_name} wrote no output C"
                        )
                    else:
                        body = function_body(
                            alias_output.read_text(), "renamed_e2e"
                        )
                        if not body:
                            failures.append(
                                f"alias case {case_name} missing renamed "
                                "function:\n" + alias_output.read_text()
                            )
                        if "goto " in body or "structured_block_" in body:
                            failures.append(
                                f"alias case {case_name} still has goto:\n"
                                + body
                            )
                        if "while (" not in body:
                            failures.append(
                                f"alias case {case_name} missing loop:\n"
                                + body
                            )
                else:
                    if alias_run.returncode == 0:
                        failures.append(
                            f"alias case {case_name} unexpectedly succeeded"
                        )
                    if "ambiguous structuring config" not in alias_out:
                        failures.append(
                            f"alias case {case_name} missing ambiguity "
                            f"diagnostic:\n{alias_out}"
                        )

            # 11c. Failed/non-function renames must not create bogus
            #      structuring aliases. Also exercise a rejected global
            #      rename that would otherwise alias an existing function.
            alias_failure_ir = work / "alias-failures.ll"
            alias_failure_ir.write_text(
                'target triple = "x86_64-unknown-linux-gnu"\n\n'
                "declare void @tick()\n"
                + "".join(
                    ALIAS_FAILURE_FUNCTION.replace("__NAME__", name)
                    for name in [
                        "e2e",
                        "occupied",
                        "renamed_e2e",
                        "renamed_g",
                    ]
                )
                + "@g = global i32 0\n"
            )
            wrong_e2e_config = json.loads(json.dumps(e2e_function_config))
            wrong_e2e_config["overrides"][0]["skeleton"] = WRONG_SKELETON

            def run_alias_failure_case(
                case_name: str,
                values: list[dict[str, str]],
                function_configs: dict[str, dict],
            ):
                names_path = work / f"names-{case_name}.json"
                names_path.write_text(
                    json.dumps({"version": 1, "values": values})
                )
                struct_path = work / f"structuring-{case_name}.json"
                struct_path.write_text(
                    json.dumps(
                        {
                            "version": 1,
                            "functions": function_configs,
                        },
                        indent=2,
                    )
                )
                semantic_path = work / f"semantic-{case_name}.json"
                semantic_path.write_text(
                    json.dumps(
                        {
                            "version": 1,
                            "mode": "auto",
                            "names": names_path.name,
                            "structuring": struct_path.name,
                        }
                    )
                )
                output = work / f"{case_name}.c"
                run = run_cmd(
                    [
                        str(top_notdec),
                        "--tr-level=2",
                        f"--interactive-config={semantic_path}",
                        str(alias_failure_ir),
                        "-o",
                        str(output),
                    ]
                )
                return run, output, run.stdout + run.stderr

            # Missing anchor: @missing must not alias @renamed_e2e. The bogus
            # key carries an invalid skeleton so any accidental match fails.
            run, output, log = run_alias_failure_case(
                "alias-missing-anchor",
                [{"anchor": "@missing", "name": "renamed_e2e"}],
                {"missing": wrong_e2e_config},
            )
            if run.returncode != 0:
                failures.append(
                    f"missing-anchor false alias applied override:\n{log}"
                )
            elif not output.exists() or not function_body(
                output.read_text(), "renamed_e2e"
            ):
                failures.append(
                    "missing-anchor case lost renamed_e2e function"
                )

            # Occupied target: @e2e -> occupied is rejected; the e2e override
            # may match @e2e itself but must not leak to @occupied.
            occupied_probe_config = json.loads(json.dumps(e2e_function_config))
            occupied_probe_config["overrides"][0]["skeleton"] = (
                MATERIALIZE_SKELETON
            )
            run, output, log = run_alias_failure_case(
                "alias-occupied",
                [{"anchor": "@e2e", "name": "occupied"}],
                {"e2e": occupied_probe_config},
            )
            if run.returncode != 0:
                failures.append(
                    f"occupied-target rename case failed:\n{log}"
                )
            elif not output.exists():
                failures.append(
                    "occupied-target rename case wrote no output C"
                )
            else:
                text = output.read_text()
                e2e_body = function_body(text, "e2e")
                occupied_body = function_body(text, "occupied")
                if not e2e_body or "__notdec_ind_0_state" not in e2e_body:
                    failures.append(
                        "occupied-target case did not apply override to "
                        f"e2e:\n{e2e_body}"
                    )
                if "__notdec_ind_0_state" in occupied_body:
                    failures.append(
                        "occupied-target rename leaked e2e alias to "
                        f"occupied:\n{occupied_body}"
                    )

            # Global variable rename @g -> renamed_g is rejected because a
            # function already owns renamed_g. It must neither create an alias
            # (causing ambiguity when both keys exist) nor leak the 'g' key.
            run, output, log = run_alias_failure_case(
                "alias-global-both",
                [{"anchor": "@g", "name": "renamed_g"}],
                {
                    "renamed_g": e2e_function_config,
                    "g": e2e_function_config,
                },
            )
            if run.returncode != 0:
                failures.append(
                    f"global rename caused false structuring ambiguity:\n{log}"
                )
            elif not output.exists() or "goto " in function_body(
                output.read_text(), "renamed_g"
            ):
                failures.append(
                    "global rename case did not render renamed_g goto-free"
                )

            run, output, log = run_alias_failure_case(
                "alias-global-bogus-key",
                [{"anchor": "@g", "name": "renamed_g"}],
                {"g": wrong_e2e_config},
            )
            if run.returncode != 0:
                failures.append(
                    f"global rename leaked bogus 'g' structuring alias:\n{log}"
                )
            elif not output.exists() or not function_body(
                output.read_text(), "renamed_g"
            ):
                failures.append(
                    "global bogus-key case lost renamed_g function"
                )
        rejected_render = work / "rejected-render.c"
        direct_bad = run_cmd(
            [
                str(exe),
                f"--structuring-config={bad_config}",
                str(ir_path),
                "-o",
                str(rejected_render),
            ]
        )
        direct_bad_out = direct_bad.stdout + direct_bad.stderr
        if direct_bad.returncode == 0:
            failures.append("direct --structuring-config accepted wrong DSL")
        for needle in ["failed CF-GKAT verification", "Counterexample"]:
            if needle not in direct_bad_out:
                failures.append(
                    f"direct rejection missing {needle!r}:\n{direct_bad_out}"
                )
        if rejected_render.exists() and rejected_render.read_text().strip():
            failures.append("direct rejection rendered non-empty C output")

        # 12. A local loop override inside an if guard must replace the
        #     outermost DoWhile/While node, not only its inner body sequence,
        #     so no residual `do { ... } while (...)` wrapper or goto remains.
        local_loop_ir = work / "local-loop.ll"
        local_loop_ir.write_text(LOCAL_LOOP_IR.strip() + "\n")
        local_loop_config = work / "local-loop.json"
        local_loop_config.write_text(
            json.dumps(
                {
                    "version": 1,
                    "functions": {
                        "local_loop_override": {
                            "overrides": [
                                {
                                    "region_entry": 1,
                                    "region_exit": 4,
                                    "blocks": [1, 2, 3],
                                    "fold_clean": True,
                                    "skeleton": LOCAL_LOOP_SKELETON,
                                }
                            ]
                        }
                    },
                },
                indent=2,
            )
        )
        local_loop_output = work / "local-loop.c"
        local_loop_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={local_loop_config}",
                str(local_loop_ir),
                "-o",
                str(local_loop_output),
            ]
        )
        local_loop_out = local_loop_run.stdout + local_loop_run.stderr
        if local_loop_run.returncode != 0:
            failures.append(f"local loop override failed:\n{local_loop_out}")
        if not local_loop_output.exists():
            failures.append("local loop override did not write output C")
        else:
            body = function_body(local_loop_output.read_text(), "local_loop_override")
            if "do {" in body or "} while (" in body:
                failures.append(
                    "local loop override left residual outer do-while:\n" + body
                )
            if body.count("while (1)") != 1:
                failures.append(
                    "local loop override did not render exactly one while (1):\n"
                    + body
                )
            if "if (x != 0)" not in body:
                failures.append(
                    "local loop override dropped the enclosing if guard:\n" + body
                )
            if "goto " in body or "structured_block_" in body:
                failures.append(
                    "local loop override rendered goto or labels:\n" + body
                )
            clang = resolve_clang()
            if clang is None:
                failures.append("clang executable not found for syntax check")
            else:
                local_loop_check = run_cmd(
                    [str(clang), "-fsyntax-only", str(local_loop_output)]
                )
                if local_loop_check.returncode != 0:
                    failures.append(
                        "local loop override output is invalid C:\n"
                        + local_loop_check.stdout
                        + local_loop_check.stderr
                    )

        # 13. Switch Skeleton check/apply/render with CF-GKAT and syntax check.
        switch_ir = work / "switch.ll"
        switch_ir.write_text(SWITCH_IR.strip() + "\n")
        switch_skel = work / "switch.dsl"
        switch_skel.write_text(SWITCH_SKELETON)
        switch_config = work / "switch-structuring.json"
        switch_preview = work / "switch-preview.c"
        switch_inspect = run_cmd(
            [
                str(exe),
                "--cfg-inspect=switch_e2e",
                str(switch_ir),
            ]
        )
        switch_inspect_out = switch_inspect.stdout + switch_inspect.stderr
        if switch_inspect.returncode != 0:
            failures.append(
                f"switch inspect failed:\n{switch_inspect_out}"
            )
        for key, target in ((0, "B3"), (1, "B2"), (2, "B1")):
            if not re.search(
                rf"\|\s*s0\s*\|\s*{key}\s*\|\s*payload#\d+\s*\|\s*{target}\s*\|",
                switch_inspect_out,
            ):
                failures.append(
                    f"switch inspect did not expose real case key {key} -> "
                    f"{target}:\n{switch_inspect_out}"
                )
        switch_check = run_cmd(
            [
                str(exe),
                "--cfg-check=switch_e2e",
                f"--cfg-skeleton={switch_skel}",
                str(switch_ir),
            ]
        )
        switch_check_out = switch_check.stdout + switch_check.stderr
        if switch_check.returncode != 0:
            failures.append(f"switch check failed:\n{switch_check_out}")
        if "EQUIVALENT" not in switch_check_out:
            failures.append(
                f"switch check did not report EQUIVALENT:\n{switch_check_out}"
            )
        switch_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=switch_e2e",
                f"--cfg-skeleton={switch_skel}",
                f"--structuring-config={switch_config}",
                "-o",
                str(switch_preview),
                str(switch_ir),
            ]
        )
        switch_apply_out = switch_apply.stdout + switch_apply.stderr
        if switch_apply.returncode != 0:
            failures.append(f"switch apply failed:\n{switch_apply_out}")
        if not switch_config.exists():
            failures.append("switch apply did not create structuring.json")
        else:
            switch_doc = json.loads(switch_config.read_text())
            switch_overrides = (
                switch_doc.get("functions", {})
                .get("switch_e2e", {})
                .get("overrides", [])
            )
            if len(switch_overrides) != 1:
                failures.append(
                    f"expected one switch override, got {switch_overrides!r}"
                )
        if not switch_preview.exists():
            failures.append("switch apply did not write preview")
        else:
            switch_preview_body = function_body(
                switch_preview.read_text(), "switch_e2e"
            )
            if "switch (x)" not in switch_preview_body:
                failures.append(
                    f"switch preview lost switch statement:\n{switch_preview_body}"
                )
            if (
                "goto " in switch_preview_body
                or "structured_block_" in switch_preview_body
            ):
                failures.append(
                    f"switch preview has goto or labels:\n{switch_preview_body}"
                )
        switch_render = work / "switch-render.c"
        switch_render_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={switch_config}",
                str(switch_ir),
                "-o",
                str(switch_render),
            ]
        )
        switch_render_out = switch_render_run.stdout + switch_render_run.stderr
        if switch_render_run.returncode != 0:
            failures.append(f"switch render failed:\n{switch_render_out}")
        if not switch_render.exists():
            failures.append("switch render did not write output")
        else:
            switch_body = function_body(switch_render.read_text(), "switch_e2e")
            if "switch (x)" not in switch_body:
                failures.append(
                    f"switch render missing switch:\n{switch_body}"
                )
            if "goto " in switch_body or "structured_block_" in switch_body:
                failures.append(
                    f"switch render has goto or labels:\n{switch_body}"
                )
            clang = resolve_clang()
            if clang is None:
                failures.append("clang executable not found for syntax check")
            else:
                switch_clang = run_cmd(
                    [str(clang), "-fsyntax-only", str(switch_render)]
                )
                if switch_clang.returncode != 0:
                    failures.append(
                        "switch render output is invalid C:\n"
                        + switch_clang.stdout
                        + switch_clang.stderr
                    )

        # 13b. CaseKey must be the real LLVM constant regardless of payload
        #      id offsets, and negative 64-bit case constants must round-trip.
        switch_offset_ir = work / "switch-offset.ll"
        switch_offset_ir.write_text(SWITCH_OFFSET_IR.strip() + "\n")

        def parse_switch_rows(output, switch_ref="s0"):
            rows = []
            for match in re.finditer(
                rf"^\|\s*{switch_ref}\s*\|\s*(-?\d+)\s*\|\s*payload#(\d+)"
                rf"\s*\|\s*([A-Za-z0-9_]+)\s*\|",
                output,
                re.MULTILINE,
            ):
                rows.append(
                    (int(match.group(1)), int(match.group(2)), match.group(3))
                )
            return rows

        inspect_rows = {}
        for function_name in (
            "switch_offset_base",
            "switch_offset_shifted",
            "switch_offset_negative",
        ):
            inspect_run = run_cmd(
                [
                    str(exe),
                    f"--cfg-inspect={function_name}",
                    str(switch_offset_ir),
                ]
            )
            inspect_out = inspect_run.stdout + inspect_run.stderr
            if inspect_run.returncode != 0:
                failures.append(
                    f"{function_name} inspect failed:\n{inspect_out}"
                )
                continue
            rows = parse_switch_rows(inspect_out)
            inspect_rows[function_name] = rows
            expected = (
                [(-1, "B2"), (5, "B1")]
                if function_name == "switch_offset_negative"
                else [(0, "B3"), (1, "B2"), (2, "B1")]
            )
            actual = [(key, target) for key, _, target in rows]
            if actual != expected:
                failures.append(
                    f"{function_name} inspect case keys/targets {actual!r} != "
                    f"{expected!r}:\n{inspect_out}"
                )

        base_rows = inspect_rows.get("switch_offset_base", [])
        shifted_rows = inspect_rows.get("switch_offset_shifted", [])
        if base_rows and shifted_rows:
            base_payloads = [payload for _, payload, _ in base_rows]
            shifted_payloads = [payload for _, payload, _ in shifted_rows]
            if base_payloads == shifted_payloads:
                failures.append(
                    "switch-offset regression did not observe shifted payload "
                    f"ids: base={base_payloads!r} shifted={shifted_payloads!r}"
                )

        offset_skeleton = work / "switch-offset.dsl"
        offset_skeleton.write_text(SWITCH_OFFSET_SKELETON)
        negative_skeleton = work / "switch-negative.dsl"
        negative_skeleton.write_text(SWITCH_NEGATIVE_SKELETON)
        for function_name, skeleton_path in (
            ("switch_offset_base", offset_skeleton),
            ("switch_offset_shifted", offset_skeleton),
            ("switch_offset_negative", negative_skeleton),
        ):
            check_run = run_cmd(
                [
                    str(exe),
                    f"--cfg-check={function_name}",
                    f"--cfg-skeleton={skeleton_path}",
                    str(switch_offset_ir),
                ]
            )
            check_out = check_run.stdout + check_run.stderr
            if check_run.returncode != 0 or "EQUIVALENT" not in check_out:
                failures.append(
                    f"{function_name} CF-GKAT check failed:\n{check_out}"
                )

        # The same constant-key skeleton must survive both --cfg-apply and the
        # top-level notdec --interactive-config joint pipeline even though the
        # two functions have different payload id offsets.
        offset_config = work / "switch-offset-structuring.json"
        for function_name in (
            "switch_offset_base",
            "switch_offset_shifted",
        ):
            apply_run = run_cmd(
                [
                    str(exe),
                    f"--cfg-apply={function_name}",
                    f"--cfg-skeleton={offset_skeleton}",
                    f"--structuring-config={offset_config}",
                    "-o",
                    str(work / f"{function_name}-preview.c"),
                    str(switch_offset_ir),
                ]
            )
            apply_out = apply_run.stdout + apply_run.stderr
            if apply_run.returncode != 0:
                failures.append(
                    f"{function_name} --cfg-apply failed:\n{apply_out}"
                )
        top_notdec = resolve_top_level_notdec(exe)
        if not top_notdec.exists():
            failures.append(
                f"top-level notdec executable not found: {top_notdec}"
            )
        elif offset_config.exists():
            offset_staged_ir = work / "switch-offset-staged.ll"
            offset_staged_ir.write_text(
                'target triple = "x86_64-unknown-linux-gnu"\n\n'
                + SWITCH_OFFSET_IR.strip()
                + "\n"
            )
            offset_semantic = work / "switch-offset-semantic.json"
            offset_semantic.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "mode": "auto",
                        "structuring": offset_config.name,
                    }
                )
            )
            offset_joint_output = work / "switch-offset-joint.c"
            offset_joint_run = run_cmd(
                [
                    str(top_notdec),
                    "--tr-level=2",
                    f"--interactive-config={offset_semantic}",
                    str(offset_staged_ir),
                    "-o",
                    str(offset_joint_output),
                ]
            )
            offset_joint_out = (
                offset_joint_run.stdout + offset_joint_run.stderr
            )
            if offset_joint_run.returncode != 0:
                failures.append(
                    "notdec --interactive-config switch offset joint run "
                    f"failed:\n{offset_joint_out}"
                )
            elif not offset_joint_output.exists():
                failures.append(
                    "notdec --interactive-config switch offset joint run "
                    "wrote no output C"
                )
            else:
                joint_text = offset_joint_output.read_text()
                for function_name in (
                    "switch_offset_base",
                    "switch_offset_shifted",
                ):
                    body = function_body(joint_text, function_name)
                    if not body or "switch (" not in body:
                        failures.append(
                            f"joint switch output missing switch for "
                            f"{function_name}:\n{joint_text}"
                        )
                    if "goto " in body or "structured_block_" in body:
                        failures.append(
                            f"joint switch output has goto for "
                            f"{function_name}:\n{body}"
                        )

        # 13c. A non-final switch group ending in unreachable; needs no break;
        #      while (true) {} is diverging and must not verify as unreachable.
        switch_unreachable_ir = work / "switch-unreachable.ll"
        switch_unreachable_ir.write_text(SWITCH_UNREACHABLE_IR.strip() + "\n")
        unreachable_skeleton = work / "switch-unreachable.dsl"
        unreachable_skeleton.write_text(SWITCH_UNREACHABLE_SKELETON)
        unreachable_check = run_cmd(
            [
                str(exe),
                "--cfg-check=switch_unreachable",
                f"--cfg-skeleton={unreachable_skeleton}",
                str(switch_unreachable_ir),
            ]
        )
        unreachable_out = (
            unreachable_check.stdout + unreachable_check.stderr
        )
        if (
            unreachable_check.returncode != 0
            or "EQUIVALENT" not in unreachable_out
        ):
            failures.append(
                "switch unreachable group check failed:\n" + unreachable_out
            )
        unreachable_while_skeleton = (
            work / "switch-unreachable-while.dsl"
        )
        unreachable_while_skeleton.write_text(
            SWITCH_UNREACHABLE_WHILE_SKELETON
        )
        unreachable_while_check = run_cmd(
            [
                str(exe),
                "--cfg-check=switch_unreachable",
                f"--cfg-skeleton={unreachable_while_skeleton}",
                str(switch_unreachable_ir),
            ]
        )
        unreachable_while_out = (
            unreachable_while_check.stdout
            + unreachable_while_check.stderr
        )
        if (
            unreachable_while_check.returncode == 0
            or "EQUIVALENT" in unreachable_while_out
        ):
            failures.append(
                "switch while(true) diverging group unexpectedly verified "
                "as unreachable:\n" + unreachable_while_out
            )
        unreachable_config = (
            work / "switch-unreachable-structuring.json"
        )
        unreachable_preview = work / "switch-unreachable-preview.c"
        unreachable_apply = run_cmd(
            [
                str(exe),
                "--cfg-apply=switch_unreachable",
                f"--cfg-skeleton={unreachable_skeleton}",
                f"--structuring-config={unreachable_config}",
                "-o",
                str(unreachable_preview),
                str(switch_unreachable_ir),
            ]
        )
        unreachable_apply_out = (
            unreachable_apply.stdout + unreachable_apply.stderr
        )
        if unreachable_apply.returncode != 0:
            failures.append(
                "switch unreachable apply failed:\n"
                + unreachable_apply_out
            )
        if not unreachable_preview.exists():
            failures.append(
                "switch unreachable apply did not write preview C"
            )
        else:
            unreachable_preview_body = function_body(
                unreachable_preview.read_text(), "switch_unreachable"
            )
            if "__builtin_unreachable();" not in unreachable_preview_body:
                failures.append(
                    "switch unreachable preview missing "
                    "__builtin_unreachable();:\n"
                    + unreachable_preview_body
                )
            if (
                "goto " in unreachable_preview_body
                or "structured_block_" in unreachable_preview_body
            ):
                failures.append(
                    "switch unreachable preview has goto or labels:\n"
                    + unreachable_preview_body
                )
        unreachable_render = work / "switch-unreachable-render.c"
        unreachable_render_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={unreachable_config}",
                str(switch_unreachable_ir),
                "-o",
                str(unreachable_render),
            ]
        )
        unreachable_render_out = (
            unreachable_render_run.stdout
            + unreachable_render_run.stderr
        )
        if unreachable_render_run.returncode != 0:
            failures.append(
                "switch unreachable render failed:\n"
                + unreachable_render_out
            )
        if not unreachable_render.exists():
            failures.append(
                "switch unreachable render did not write output C"
            )
        else:
            unreachable_render_body = function_body(
                unreachable_render.read_text(), "switch_unreachable"
            )
            if "__builtin_unreachable();" not in unreachable_render_body:
                failures.append(
                    "switch unreachable render missing "
                    "__builtin_unreachable();:\n"
                    + unreachable_render_body
                )
            if (
                "goto " in unreachable_render_body
                or "structured_block_" in unreachable_render_body
            ):
                failures.append(
                    "switch unreachable render has goto or labels:\n"
                    + unreachable_render_body
                )
        clang = resolve_clang()
        if clang is None:
            failures.append("clang executable not found for syntax check")
        else:
            for c_path in (unreachable_preview, unreachable_render):
                if not c_path.exists():
                    continue
                unreachable_clang = run_cmd(
                    [str(clang), "-fsyntax-only", str(c_path)]
                )
                if unreachable_clang.returncode != 0:
                    failures.append(
                        f"switch unreachable output {c_path.name} is "
                        "invalid C:\n"
                        + unreachable_clang.stdout
                        + unreachable_clang.stderr
                    )

        # 14. A local SESE override whose blocks include a Return terminal
        #     must locate and replace the subtree, rendering valid C.
        local_return_ir = work / "local-return.ll"
        local_return_ir.write_text(LOCAL_RETURN_IR.strip() + "\n")
        local_return_config = work / "local-return.json"
        local_return_config.write_text(
            json.dumps(
                {
                    "version": 1,
                    "functions": {
                        "local_return_override": {
                            "overrides": [
                                {
                                    "region_entry": 0,
                                    "region_exit": 2,
                                    "blocks": [0, 1, 5],
                                    "fold_clean": True,
                                    "skeleton": LOCAL_RETURN_SKELETON,
                                }
                            ]
                        }
                    },
                },
                indent=2,
            )
        )
        local_return_baseline = work / "local-return-baseline.c"
        local_return_baseline_run = run_cmd(
            [
                str(exe),
                str(local_return_ir),
                "-o",
                str(local_return_baseline),
            ]
        )
        if local_return_baseline_run.returncode != 0:
            failures.append(
                "local return baseline render failed:\n"
                + local_return_baseline_run.stdout
                + local_return_baseline_run.stderr
            )
        local_return_output = work / "local-return.c"
        local_return_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={local_return_config}",
                str(local_return_ir),
                "-o",
                str(local_return_output),
            ]
        )
        local_return_out = (
            local_return_run.stdout + local_return_run.stderr
        )
        if local_return_run.returncode != 0:
            failures.append(
                f"local return override failed:\n{local_return_out}"
            )
        if not local_return_output.exists():
            failures.append("local return override did not write output C")
        else:
            if local_return_baseline.exists():
                baseline_body = function_body(
                    local_return_baseline.read_text(),
                    "local_return_override",
                )
                if "if (x != 1)" in baseline_body:
                    failures.append(
                        "local return baseline unexpectedly has override body:\n"
                        + baseline_body
                    )
            body = function_body(
                local_return_output.read_text(), "local_return_override"
            )
            if "if (x != 1)" not in body or "return 1;" not in body:
                failures.append(
                    "local return override did not replace subtree:\n" + body
                )
            if "goto " in body or "structured_block_" in body:
                failures.append(
                    "local return override rendered goto or labels:\n" + body
                )
            clang = resolve_clang()
            if clang is None:
                failures.append("clang executable not found for syntax check")
            else:
                local_return_check = run_cmd(
                    [str(clang), "-fsyntax-only", str(local_return_output)]
                )
                if local_return_check.returncode != 0:
                    failures.append(
                        "local return override output is invalid C:\n"
                        + local_return_check.stdout
                        + local_return_check.stderr
                    )

        # 15. A function entry with an empty overrides array must render
        #     byte-for-byte identically to the no-config baseline.
        empty_config = work / "empty-overrides.json"
        empty_config.write_text(
            json.dumps(
                {
                    "version": 1,
                    "functions": {"e2e": {"overrides": []}},
                }
            )
        )
        empty_baseline = work / "empty-baseline.c"
        empty_configured = work / "empty-configured.c"
        empty_baseline_run = run_cmd(
            [str(exe), str(ir_path), "-o", str(empty_baseline)]
        )
        empty_configured_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={empty_config}",
                str(ir_path),
                "-o",
                str(empty_configured),
            ]
        )
        if empty_baseline_run.returncode != 0:
            failures.append(
                "empty-overrides baseline render failed:\n"
                + empty_baseline_run.stdout
                + empty_baseline_run.stderr
            )
        if empty_configured_run.returncode != 0:
            failures.append(
                "empty-overrides configured render failed:\n"
                + empty_configured_run.stdout
                + empty_configured_run.stderr
            )
        if not empty_baseline.exists() or not empty_configured.exists():
            failures.append(
                "empty-overrides render did not write both output files"
            )
        elif empty_baseline.read_bytes() != empty_configured.read_bytes():
            failures.append(
                "empty overrides array changed rendered output bytes"
            )

        # 16. A folded clean child region R<id> whose parent is an If at an
        #     external block B_parent must reuse Subtree(R), not the parent
        #     If(Block=B_parent, Then=...), and must not duplicate the parent
        #     condition wrapper when rendering B_parent; if (c0) { R<id>; }.
        parent_fold_ir = work / "parent-fold.ll"
        parent_fold_ir.write_text(PARENT_FOLD_IR.strip() + "\n")
        parent_inspect = run_cmd(
            [
                str(exe),
                "--cfg-inspect=parent_fold",
                "--cfg-format=dot",
                str(parent_fold_ir),
            ]
        )
        parent_inspect_out = parent_inspect.stdout + parent_inspect.stderr
        if parent_inspect.returncode != 0:
            failures.append(
                f"parent-fold inspect failed:\n{parent_inspect_out}"
            )
        folded_region_id = None
        folded_region_match = re.search(
            r"\|\s*R(\d+)\s*\|\s*folded region", parent_inspect_out
        )
        if folded_region_match is None:
            failures.append(
                "parent-fold inspect did not fold the child loop region:\n"
                + parent_inspect_out
            )
        else:
            folded_region_id = int(folded_region_match.group(1))
            parent_skeleton = (
                "B0;\n"
                "if (c0) {\n"
                f"  R{folded_region_id};\n"
                "}\n"
                "B3;\n"
                "return;\n"
            )
            parent_dsl = work / "parent-fold.dsl"
            parent_dsl.write_text(parent_skeleton)
            parent_check = run_cmd(
                [
                    str(exe),
                    "--cfg-check=parent_fold",
                    f"--cfg-skeleton={parent_dsl}",
                    str(parent_fold_ir),
                ]
            )
            parent_check_out = parent_check.stdout + parent_check.stderr
            if parent_check.returncode != 0 or "EQUIVALENT" not in parent_check_out:
                failures.append(
                    "parent-fold skeleton check failed:\n" + parent_check_out
                )
            parent_config = work / "parent-fold.json"
            parent_config.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "functions": {
                            "parent_fold": {
                                "overrides": [
                                    {
                                        "region_entry": 0,
                                        "region_exit": None,
                                        "blocks": [0, 1, 2, 3],
                                        "fold_clean": True,
                                        "skeleton": parent_skeleton,
                                    }
                                ]
                            }
                        },
                    },
                    indent=2,
                )
            )
            parent_output = work / "parent-fold.c"
            parent_run = run_cmd(
                [
                    str(exe),
                    f"--structuring-config={parent_config}",
                    str(parent_fold_ir),
                    "-o",
                    str(parent_output),
                ]
            )
            parent_out = parent_run.stdout + parent_run.stderr
            if parent_run.returncode != 0:
                failures.append(
                    f"parent-fold render failed:\n{parent_out}"
                )
            if not parent_output.exists():
                failures.append("parent-fold render did not write output C")
            else:
                body = function_body(
                    parent_output.read_text(), "parent_fold"
                )
                condition_uses = len(re.findall(r"x == 0", body))
                if condition_uses != 1:
                    failures.append(
                        "parent-fold rendered duplicated parent condition "
                        f"({condition_uses} occurrences of 'x == 0'):\n{body}"
                    )
                if not re.search(r"\b(?:do|while)\b", body):
                    failures.append(
                        "parent-fold render lost the folded loop:\n" + body
                    )
                if "return;" not in body:
                    failures.append(
                        "parent-fold render lost the trailing return:\n" + body
                    )
                if (
                    "goto " in body
                    or "structured_block_" in body
                ):
                    failures.append(
                        "parent-fold render contains goto or labels:\n" + body
                    )
                clang = resolve_clang()
                if clang is None:
                    failures.append(
                        "clang executable not found for syntax check"
                    )
                else:
                    parent_clang = run_cmd(
                        [str(clang), "-fsyntax-only", str(parent_output)]
                    )
                    if parent_clang.returncode != 0:
                        failures.append(
                            "parent-fold output is invalid C:\n"
                            + parent_clang.stdout
                            + parent_clang.stderr
                        )

        # 17. Two overrides in one structuring.json: a root override whose
        #     skeleton keeps the child loop folded as R<id> inside
        #     `if (c0) { R<id>; }`, followed by a child override on R<id>.
        #     Replacing the child subtree must not select the parent If as the
        #     match, so the outer `if (c0)` condition stays exactly once.
        if folded_region_id is not None:
            multi_child_skeleton = (
                "while (true) {\n"
                "  B1;\n"
                "  if (!c0) {\n"
                "    break;\n"
                "  }\n"
                "  B2;\n"
                "  if (!c1) {\n"
                "    break;\n"
                "  }\n"
                "}\n"
            )
            multi_config = work / "multi-override.json"
            multi_config.write_text(
                json.dumps(
                    {
                        "version": 1,
                        "functions": {
                            "parent_fold": {
                                "overrides": [
                                    {
                                        "region_entry": 0,
                                        "region_exit": None,
                                        "blocks": [0, 1, 2, 3],
                                        "fold_clean": True,
                                        "skeleton": parent_skeleton,
                                    },
                                    {
                                        "region_entry": 1,
                                        "region_exit": 3,
                                        "blocks": [1, 2],
                                        "fold_clean": True,
                                        "skeleton": multi_child_skeleton,
                                    },
                                ]
                            }
                        },
                    },
                    indent=2,
                )
            )
            multi_output = work / "multi-override.c"
            multi_run = run_cmd(
                [
                    str(exe),
                    f"--structuring-config={multi_config}",
                    str(parent_fold_ir),
                    "-o",
                    str(multi_output),
                ]
            )
            multi_out = multi_run.stdout + multi_run.stderr
            if multi_run.returncode != 0:
                failures.append(
                    f"multi-override render failed:\n{multi_out}"
                )
            if not multi_output.exists():
                failures.append("multi-override render did not write output C")
            else:
                body = function_body(
                    multi_output.read_text(), "parent_fold"
                )
                condition_uses = len(re.findall(r"x == 0", body))
                if condition_uses != 1:
                    failures.append(
                        "multi-override render deleted or duplicated the "
                        f"outer condition ({condition_uses} occurrences of "
                        f"'x == 0'):\n{body}"
                    )
                if "while (1)" not in body:
                    failures.append(
                        "multi-override render did not apply child override:\n"
                        + body
                    )
                if "goto " in body or "structured_block_" in body:
                    failures.append(
                        "multi-override render contains goto or labels:\n"
                        + body
                    )
                clang = resolve_clang()
                if clang is None:
                    failures.append(
                        "clang executable not found for syntax check"
                    )
                else:
                    multi_clang = run_cmd(
                        [str(clang), "-fsyntax-only", str(multi_output)]
                    )
                    if multi_clang.returncode != 0:
                        failures.append(
                            "multi-override output is invalid C:\n"
                            + multi_clang.stdout
                            + multi_clang.stderr
                        )

        # 18. The parent_fold root skeleton also goes through the full
        #     --cfg-apply chain (validate, persist, preview, render).
        if folded_region_id is not None:
            parent_apply_config = work / "parent-fold-apply.json"
            parent_apply_preview = work / "parent-fold-apply-preview.c"
            parent_apply = run_cmd(
                [
                    str(exe),
                    "--cfg-apply=parent_fold",
                    f"--cfg-skeleton={parent_dsl}",
                    f"--structuring-config={parent_apply_config}",
                    "-o",
                    str(parent_apply_preview),
                    str(parent_fold_ir),
                ]
            )
            parent_apply_out = parent_apply.stdout + parent_apply.stderr
            if parent_apply.returncode != 0:
                failures.append(
                    f"parent-fold apply failed:\n{parent_apply_out}"
                )
            if not parent_apply_config.exists():
                failures.append(
                    "parent-fold apply did not create structuring.json"
                )
            else:
                apply_doc = json.loads(parent_apply_config.read_text())
                apply_overrides = (
                    apply_doc.get("functions", {})
                    .get("parent_fold", {})
                    .get("overrides", [])
                )
                if len(apply_overrides) != 1:
                    failures.append(
                        "parent-fold apply expected one override, got "
                        f"{apply_overrides!r}"
                    )
                else:
                    applied = apply_overrides[0]
                    if (
                        applied.get("region_entry") != 0
                        or applied.get("region_exit") is not None
                        or applied.get("fold_clean") is not True
                        or f"R{folded_region_id};" not in applied.get(
                            "skeleton", ""
                        )
                    ):
                        failures.append(
                            "parent-fold apply persisted unexpected override: "
                            f"{applied!r}"
                        )
            if not parent_apply_preview.exists():
                failures.append(
                    "parent-fold apply did not write preview C"
                )
            else:
                body = function_body(
                    parent_apply_preview.read_text(), "parent_fold"
                )
                condition_uses = len(re.findall(r"x == 0", body))
                if condition_uses != 1:
                    failures.append(
                        "parent-fold apply preview deleted or duplicated the "
                        f"outer condition ({condition_uses} occurrences of "
                        f"'x == 0'):\n{body}"
                    )
                if not re.search(r"\b(?:do|while)\b", body):
                    failures.append(
                        "parent-fold apply preview lost the folded loop:\n"
                        + body
                    )
                if "goto " in body or "structured_block_" in body:
                    failures.append(
                        "parent-fold apply preview contains goto or labels:\n"
                        + body
                    )
            parent_apply_render = work / "parent-fold-apply-render.c"
            parent_apply_render_run = run_cmd(
                [
                    str(exe),
                    f"--structuring-config={parent_apply_config}",
                    str(parent_fold_ir),
                    "-o",
                    str(parent_apply_render),
                ]
            )
            parent_apply_render_out = (
                parent_apply_render_run.stdout
                + parent_apply_render_run.stderr
            )
            if parent_apply_render_run.returncode != 0:
                failures.append(
                    "parent-fold apply config render failed:\n"
                    + parent_apply_render_out
                )
            elif not parent_apply_render.exists():
                failures.append(
                    "parent-fold apply config render did not write output C"
                )
            else:
                body = function_body(
                    parent_apply_render.read_text(), "parent_fold"
                )
                condition_uses = len(re.findall(r"x == 0", body))
                if condition_uses != 1:
                    failures.append(
                        "parent-fold apply config render deleted or duplicated "
                        f"the outer condition ({condition_uses} occurrences of "
                        f"'x == 0'):\n{body}"
                    )
                clang = resolve_clang()
                if clang is None:
                    failures.append(
                        "clang executable not found for syntax check"
                    )
                else:
                    parent_apply_clang = run_cmd(
                        [
                            str(clang),
                            "-fsyntax-only",
                            str(parent_apply_render),
                        ]
                    )
                    if parent_apply_clang.returncode != 0:
                        failures.append(
                            "parent-fold apply render is invalid C:\n"
                            + parent_apply_clang.stdout
                            + parent_apply_clang.stderr
                        )

        # 19. Selecting a block inside the folded child with --cfg-expand=1
        #     must fold the same child R<id> for --cfg-inspect/--cfg-check and
        #     --cfg-apply; the override is the parent region with an external
        #     exit and a skeleton that omits the exit block.
        if folded_region_id is not None:
            folded_child_block = 2
            cfg_block_inspect = run_cmd(
                [
                    str(exe),
                    "--cfg-inspect=parent_fold",
                    "--cfg-format=dot",
                    f"--cfg-block={folded_child_block}",
                    "--cfg-expand=1",
                    str(parent_fold_ir),
                ]
            )
            cfg_block_inspect_out = (
                cfg_block_inspect.stdout + cfg_block_inspect.stderr
            )
            if cfg_block_inspect.returncode != 0:
                failures.append(
                    "cfg-block inspect failed:\n"
                    + cfg_block_inspect_out
                )
            cfg_block_match = re.search(
                r"\|\s*R(\d+)\s*\|\s*folded region",
                cfg_block_inspect_out,
            )
            if cfg_block_match is None:
                failures.append(
                    "cfg-block inspect did not fold the child loop region:\n"
                    + cfg_block_inspect_out
                )
            else:
                cfg_block_region_id = int(cfg_block_match.group(1))
                if cfg_block_region_id != folded_region_id:
                    failures.append(
                        "cfg-block inspect folded a different region "
                        f"(R{cfg_block_region_id} vs R{folded_region_id})"
                    )
                if re.search(
                    r"^\| B(?:1|2) \| block", cfg_block_inspect_out, re.M
                ):
                    failures.append(
                        "cfg-block inspect left child loop blocks unfolded:\n"
                        + cfg_block_inspect_out
                    )
                cfg_block_skeleton = (
                    "B0;\n"
                    "if (c0) {\n"
                    f"  R{cfg_block_region_id};\n"
                    "}\n"
                )
                cfg_block_dsl = work / "parent-fold-cfg-block.dsl"
                cfg_block_dsl.write_text(cfg_block_skeleton)
                cfg_block_check = run_cmd(
                    [
                        str(exe),
                        "--cfg-check=parent_fold",
                        f"--cfg-skeleton={cfg_block_dsl}",
                        f"--cfg-block={folded_child_block}",
                        "--cfg-expand=1",
                        str(parent_fold_ir),
                    ]
                )
                cfg_block_check_out = (
                    cfg_block_check.stdout + cfg_block_check.stderr
                )
                if (
                    cfg_block_check.returncode != 0
                    or "EQUIVALENT" not in cfg_block_check_out
                ):
                    failures.append(
                        "cfg-block skeleton check failed:\n"
                        + cfg_block_check_out
                    )
                cfg_block_config = work / "parent-fold-cfg-block.json"
                cfg_block_preview = work / "parent-fold-cfg-block.c"
                cfg_block_apply = run_cmd(
                    [
                        str(exe),
                        "--cfg-apply=parent_fold",
                        f"--cfg-skeleton={cfg_block_dsl}",
                        f"--cfg-block={folded_child_block}",
                        "--cfg-expand=1",
                        f"--structuring-config={cfg_block_config}",
                        "-o",
                        str(cfg_block_preview),
                        str(parent_fold_ir),
                    ]
                )
                cfg_block_apply_out = (
                    cfg_block_apply.stdout + cfg_block_apply.stderr
                )
                if cfg_block_apply.returncode != 0:
                    failures.append(
                        "cfg-block apply failed:\n"
                        + cfg_block_apply_out
                    )
                if not cfg_block_config.exists():
                    failures.append(
                        "cfg-block apply did not create structuring.json"
                    )
                else:
                    block_doc = json.loads(cfg_block_config.read_text())
                    block_overrides = (
                        block_doc.get("functions", {})
                        .get("parent_fold", {})
                        .get("overrides", [])
                    )
                    if len(block_overrides) != 1:
                        failures.append(
                            "cfg-block apply expected one override, got "
                            f"{block_overrides!r}"
                        )
                    else:
                        applied = block_overrides[0]
                        if (
                            applied.get("region_entry") != 0
                            or applied.get("region_exit") != 3
                            or set(applied.get("blocks", [])) != {0, 1, 2}
                            or applied.get("fold_clean") is not True
                            or applied.get("skeleton") != cfg_block_skeleton
                        ):
                            failures.append(
                                "cfg-block apply persisted unexpected "
                                f"override: {applied!r}"
                            )
                if not cfg_block_preview.exists():
                    failures.append(
                        "cfg-block apply did not write preview C"
                    )
                else:
                    body = function_body(
                        cfg_block_preview.read_text(), "parent_fold"
                    )
                    condition_uses = len(re.findall(r"x == 0", body))
                    if condition_uses != 1:
                        failures.append(
                            "cfg-block preview deleted or duplicated the "
                            "outer condition "
                            f"({condition_uses} occurrences of "
                            f"'x == 0'):\n{body}"
                        )
                    if not re.search(r"\b(?:do|while)\b", body):
                        failures.append(
                            "cfg-block preview lost the folded loop:\n" + body
                        )
                    if "goto " in body or "structured_block_" in body:
                        failures.append(
                            "cfg-block preview contains goto or labels:\n"
                            + body
                        )
                cfg_block_render = work / "parent-fold-cfg-block-render.c"
                cfg_block_render_run = run_cmd(
                    [
                        str(exe),
                        f"--structuring-config={cfg_block_config}",
                        str(parent_fold_ir),
                        "-o",
                        str(cfg_block_render),
                    ]
                )
                cfg_block_render_out = (
                    cfg_block_render_run.stdout
                    + cfg_block_render_run.stderr
                )
                if cfg_block_render_run.returncode != 0:
                    failures.append(
                        "cfg-block applied config render failed:\n"
                        + cfg_block_render_out
                    )
                elif not cfg_block_render.exists():
                    failures.append(
                        "cfg-block applied config render did not write output C"
                    )
                else:
                    body = function_body(
                        cfg_block_render.read_text(), "parent_fold"
                    )
                    condition_uses = len(re.findall(r"x == 0", body))
                    if condition_uses != 1:
                        failures.append(
                            "cfg-block applied render deleted or duplicated "
                            f"the outer condition ({condition_uses} "
                            f"occurrences of 'x == 0'):\n{body}"
                        )
                    clang = resolve_clang()
                    if clang is None:
                        failures.append(
                            "clang executable not found for syntax check"
                        )
                    else:
                        cfg_block_clang = run_cmd(
                            [
                                str(clang),
                                "-fsyntax-only",
                                str(cfg_block_render),
                            ]
                        )
                        if cfg_block_clang.returncode != 0:
                            failures.append(
                                "cfg-block applied render is invalid C:\n"
                                + cfg_block_clang.stdout
                                + cfg_block_clang.stderr
                            )

        # 20. Replacing a subtree that holds an explicit Label node leaves that
        #     Label node orphaned in Tree.nodes() while a remaining Goto still
        #     targets the same block. LabelNodeBlocks must only consider nodes
        #     reachable from the current root, otherwise the synthetic target
        #     label is suppressed and the rendered goto has no label definition.
        orphan_ir = work / "orphan-label.ll"
        orphan_ir.write_text(ORPHAN_LABEL_IR.strip() + "\n")
        orphan_root_skeleton = (
            "B0;\n"
            "if (c0) {\n"
            "  goto L;\n"
            "}\n"
            "goto M;\n"
            "L: B2;\n"
            "goto End;\n"
            "M: B1;\n"
            "End: B3;\n"
            "return;\n"
        )
        orphan_child_skeleton = "B2;\n"
        orphan_config = work / "orphan-label.json"
        orphan_config.write_text(
            json.dumps(
                {
                    "version": 1,
                    "functions": {
                        "label_reachability": {
                            "overrides": [
                                {
                                    "region_entry": 0,
                                    "region_exit": None,
                                    "blocks": [0, 1, 2, 3],
                                    "fold_clean": True,
                                    "skeleton": orphan_root_skeleton,
                                },
                                {
                                    "region_entry": 2,
                                    "region_exit": 3,
                                    "blocks": [2],
                                    "fold_clean": True,
                                    "skeleton": orphan_child_skeleton,
                                },
                            ]
                        }
                    },
                },
                indent=2,
            )
        )
        orphan_output = work / "orphan-label.c"
        orphan_run = run_cmd(
            [
                str(exe),
                f"--structuring-config={orphan_config}",
                str(orphan_ir),
                "-o",
                str(orphan_output),
            ]
        )
        orphan_out = orphan_run.stdout + orphan_run.stderr
        if orphan_run.returncode != 0:
            failures.append(
                f"orphan-label render failed:\n{orphan_out}"
            )
        if not orphan_output.exists():
            failures.append(
                "orphan-label render did not write output C"
            )
        else:
            body = function_body(
                orphan_output.read_text(), "label_reachability"
            )
            goto_targets = set(
                re.findall(r"goto\s+([A-Za-z_][A-Za-z0-9_]*)\s*;", body)
            )
            if "structured_block_2" not in goto_targets:
                failures.append(
                    "orphan-label render did not keep the goto to the "
                    "replaced block:\n" + body
                )
            for target in goto_targets:
                if not re.search(
                    rf"(?<![A-Za-z0-9_]){re.escape(target)}\s*:", body
                ):
                    failures.append(
                        f"orphan-label render left goto to undefined label "
                        f"{target}:\n{body}"
                    )
            if "structured_block_2:" not in body:
                failures.append(
                    "orphan-label render did not define the target label:\n"
                    + body
                )
            clang = resolve_clang()
            if clang is None:
                failures.append(
                    "clang executable not found for syntax check"
                )
            else:
                orphan_clang = run_cmd(
                    [str(clang), "-fsyntax-only", str(orphan_output)]
                )
                if orphan_clang.returncode != 0:
                    failures.append(
                        "orphan-label output is invalid C:\n"
                        + orphan_clang.stdout
                        + orphan_clang.stderr
                    )

        # 21. The --cfg-format=dot Switches table must map folded switch
        #     targets to R<id> like Mermaid, not leak synthetic high BlockIds
        #     such as B4294967...
        switch_fold_ir = work / "switch-fold.ll"
        switch_fold_ir.write_text(SWITCH_FOLD_IR.strip() + "\n")
        for cfg_format in ("dot", "mermaid"):
            switch_inspect = run_cmd(
                [
                    str(exe),
                    "--cfg-inspect=switch_fold",
                    f"--cfg-format={cfg_format}",
                    str(switch_fold_ir),
                ]
            )
            switch_out = switch_inspect.stdout + switch_inspect.stderr
            if switch_inspect.returncode != 0:
                failures.append(
                    f"switch-fold {cfg_format} inspect failed:\n{switch_out}"
                )
                continue
            if re.search(r"B4294967\d*", switch_out):
                failures.append(
                    f"switch-fold {cfg_format} leaked synthetic block id:\n"
                    + switch_out
                )
            if not re.search(
                r"\|\s*s0\s*\|\s*\d+\s*\|\s*payload#\d+\s*\|\s*R\d+\s*\|",
                switch_out,
            ):
                failures.append(
                    f"switch-fold {cfg_format} Switches table did not map "
                    f"folded target to R<id>:\n{switch_out}"
                )

    if failures:
        print("\n".join(failures))
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
