#!/usr/bin/env python3
"""End-to-end coverage for --cfg-inspect / --cfg-check / --cfg-apply.

The sample IR is intentionally small but its automatic structuring still
emits a `goto` (a cross-loop entry), so applying a verified Skeleton DSL
visibly removes the goto before the normal --structuring-config render.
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
            "goto structured_block_",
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

    if failures:
        print("\n".join(failures))
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
