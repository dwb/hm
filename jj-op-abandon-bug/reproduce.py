#!/usr/bin/env python3
"""Reproduce the two-workspace op-abandon/GC failure in a new temporary repo."""

import argparse
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time


def require(condition, message):
    if not condition:
        raise SystemExit(message)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jj", default="jj", help="jj executable to test")
    parser.add_argument("--control", action="store_true",
                        help="keep the old ancestor recent enough to survive GC")
    args = parser.parse_args()
    executable = shutil.which(args.jj)
    require(executable, f"Cannot find jj executable: {args.jj}")
    executable = Path(executable).resolve()

    base = Path(tempfile.mkdtemp(prefix="jj-op-abandon-repro-")).resolve()
    print(f"Fixture: {base}", flush=True)
    require(not any((p / ".jj").exists() for p in base.parents),
            "Choose a temporary directory outside any existing jj workspace.")
    primary = base / "primary"
    secondary = base / "secondary"
    config = base / "config.toml"
    config.write_text('[user]\nname = "Repro"\nemail = "repro@example.invalid"\n'
                      '[snapshot]\nauto-update-stale = false\n')
    env = {"PATH": os.defpath, "JJ_CONFIG": str(config), "NO_COLOR": "1",
           "XDG_CONFIG_HOME": str(base / "config"), "XDG_CACHE_HOME": str(base / "cache"),
           "XDG_DATA_HOME": str(base / "data"), "XDG_STATE_HOME": str(base / "state")}

    def jj(cwd, *command, check=True):
        result = subprocess.run([executable, *command], cwd=cwd, env=env,
                                capture_output=True, text=True)
        if check and result.returncode:
            raise SystemExit(f"{cwd.name}: jj {' '.join(command)}\n{result.stderr}")
        return result

    print(jj(base, "--version").stdout.strip())
    jj(base, "debug", "init-simple", "primary")
    store = primary / ".jj" / "repo"
    operations = store / "op_store" / "operations"

    def heads():
        return {f.name for f in (store / "op_heads" / "heads").iterdir()
                if re.fullmatch(r"[0-9a-f]{128}", f.name)}

    def sole_head():
        current = heads()
        require(len(current) == 1, f"Expected one operation head, found {current}")
        return current.pop()

    jj(primary, "status")
    jj(primary, "describe", "-m", "cutoff")
    cutoff = sole_head()
    jj(primary, "workspace", "add", "../secondary")
    jj(secondary, "describe", "-m", "secondary work")
    old_secondary = sole_head()
    jj(primary, "describe", "-m", "primary work")
    jj(primary, "bookmark", "create", "keep", "-r", "@")
    bookmark_query = ["log", "--no-graph", "-r", "keep", "-T", "commit_id"]
    saved_commit = jj(primary, *bookmark_query).stdout
    require(saved_commit.strip(), "Expected a commit at the keep bookmark")

    # Simulate an operation old enough for default GC without waiting two weeks.
    if not args.control:
        aged = time.time() - 21 * 86400
        os.utime(operations / cutoff, (aged, aged))
    jj(primary, "op", "abandon", ".." + cutoff)
    healthy = sole_head()
    jj(primary, "util", "gc")
    require((operations / cutoff).exists() == args.control, "Unexpected GC cutoff result")
    require((operations / old_secondary).is_file(), "Lost secondary's recent operation")
    jj(primary, "status")
    require(heads() == {healthy}, "Primary did not stay at the rewritten head")
    history_query = ["--ignore-working-copy", "op", "log", "--no-graph", "-T", 'id ++ "\\n"']
    require(cutoff not in jj(primary, *history_query).stdout.splitlines(),
            "The cutoff operation is still reachable immediately after the prune")
    print(f"After GC: cutoff {cutoff[:12]} {'present' if args.control else 'absent'}, "
          f"old secondary operation {old_secondary[:12]} present, primary status OK")

    # The edit forces update-stale to snapshot before it can reconcile the heads.
    (secondary / "pending.txt").write_text("edit in the secondary workspace\n")
    update = jj(secondary, "workspace", "update-stale", check=False)
    after_update = heads()
    status = jj(primary, "status", check=False)
    for name, result in [("secondary: jj workspace update-stale", update),
                         ("primary: jj status", status)]:
        print(f"{name} (exit {result.returncode})\n{result.stderr.rstrip()}")

    if args.control:
        require(update.returncode == status.returncode == 0 and len(heads()) == 1,
                "The no-aging control did not converge")
        require(cutoff in jj(primary, *history_query).stdout.splitlines(),
                "The control did not bring the abandoned history back")
        print("CONTROL: both commands succeeded and the abandoned operation is in the log again.")
        return

    require(update.returncode != 0 and status.returncode != 0,
            "The expected repository-wide failure did not occur")
    require(len(after_update) == 2 and healthy in after_update and heads() == after_update,
            "Expected two persistent operation heads")
    require(all(cutoff[:12] in r.stderr for r in (update, status)),
            "The failures did not identify the missing cutoff operation")
    snapshot, = after_update - {healthy}
    parent = jj(secondary, "--at-op", snapshot, "op", "log", "--no-graph", "-n", "1",
                "-T", 'parents.map(|p| p.id()).join(",")').stdout
    require(parent == old_secondary, "The snapshot has an unexpected operation parent")
    latest = jj(secondary, "--at-op", snapshot, "file", "show", "pending.txt")
    require(latest.stdout == (secondary / "pending.txt").read_text(),
            "The second head did not preserve the pending edit")
    require(jj(primary, "--at-op", healthy, *bookmark_query).stdout == saved_commit,
            "The bookmark target differs from the original")
    print("REPRODUCED: two heads, the same missing ancestor from both workspaces, "
          "and the pending edit readable at the second head.")


if __name__ == "__main__":
    main()
