#!/usr/bin/env python3
"""Standalone engine verification runner for ubuntunux-engine-hs (`Phase 6`)."""

from __future__ import annotations

import argparse
from pathlib import Path
import subprocess
import sys

ENGINE_ROOT = Path(__file__).resolve().parent.parent
PROJECT_ROOT = ENGINE_ROOT.parent
ASSET_MANAGER_ROOT = ENGINE_ROOT / "ubuntunux_asset_manager"
sys.path.insert(0, str(ASSET_MANAGER_ROOT / "tools"))
import cleanup_tmp_runs as retention  # noqa: E402


def resolve_bin(name: str, cwd: Path) -> str:
    return subprocess.check_output(["cabal", "list-bin", name], cwd=str(cwd), text=True).strip()


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--project-root", default=str(PROJECT_ROOT))
    ap.add_argument("--tag", default="engine_verify")
    args = ap.parse_args()
    root = Path(args.project_root).resolve()
    run_dir = retention.create_timestamped_run_dir(root / "tmp", args.tag)
    ubx_cli = resolve_bin("ubx-cli", root)
    game_next = resolve_bin("game-next", root)
    cmds = [
        ("studio_selftest", [ubx_cli, "studio", "--project-root", str(root), "--self-test"]),
        ("game_next_verify_e2e", [game_next, "verify-e2e", "--project-root", str(root), "--out-dir", str(run_dir / "game_next")]),
        ("asset_layers_strict", [ubx_cli, "asset-layers", "--project-root", str(root), "--strict"]),
        ("phase7a_verify", [ubx_cli, "phase7a-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7a")]),
        ("phase7b_verify", [ubx_cli, "phase7b-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7b")]),
        ("phase7c_verify", [ubx_cli, "phase7c-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7c")]),
        ("phase7d_verify", [ubx_cli, "phase7d-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7d")]),
        ("phase7e_verify", [ubx_cli, "phase7e-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7e")]),
        ("phase7f_verify", [ubx_cli, "phase7f-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase7f")]),
        ("phase8a_verify", [ubx_cli, "phase8a-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase8a")]),
        ("phase8b_verify", [ubx_cli, "phase8b-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase8b")]),
        ("phase8c_verify", [ubx_cli, "phase8c-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase8c")]),
        ("phase9a_verify", [ubx_cli, "phase9a-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase9a")]),
        ("phase9b_verify", [ubx_cli, "phase9b-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase9b")]),
        ("phase9c_verify", [ubx_cli, "phase9c-verify", "--project-root", str(root), "--out-dir", str(run_dir / "phase9c")]),
        ("ultra_verify", [ubx_cli, "ultra-verify", "--project-root", str(root), "--out-dir", str(run_dir / "ultra_verify")]),
    ]
    failed = 0
    for name, cmd in cmds:
        proc = subprocess.run(cmd, cwd=str(root), capture_output=True, text=True, check=False)
        ok = proc.returncode == 0
        print(f"[{'PASS' if ok else 'FAIL'}] {name}")
        if not ok:
            print(proc.stderr or proc.stdout)
            failed += 1
    retention.cleanup_tmp_runs(root / "tmp")
    return 0 if failed == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
