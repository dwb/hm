# After `jj op abandon` and GC, updating a secondary workspace can break `jj status` in the primary

With two workspaces and one writer, a secondary workspace can publish a snapshot on operation history that GC has already partly removed. That leaves two operation heads. Subsequent commands in either workspace can fail while trying to reconcile them. The primary can appear healthy right up to the moment the secondary workspace is used.

Observed in a Git-backed repository on jj 0.46.0. Reproduced independently on **0.46.0 and 0.47.1** on macOS arm64. The reproduction uses jj’s simple commit backend, two small workspaces, and no remote. The original repository had many tags and large views, which motivated the cleanup. The small reproduction needs neither.

## Reproduce

Run these commands from the directory containing this report. Each invocation creates a fresh repository under the system temporary directory, prints its path, and leaves it available for inspection. Requires Python 3 and a jj binary with `debug init-simple`. To test a particular build, append `--jj /path/to/jj`.

```sh
python3 reproduce.py
python3 reproduce.py --control
```

The script performs the following sequence. [Runnable reproduction](./reproduce.py)

1. Create a primary workspace, record a cutoff operation, and add a secondary workspace. Record work in the secondary, then advance the primary and create a bookmark. Both workspaces are clean.
2. Set the **modification time of the cutoff operation file** to 21 days ago. This simulates an old operation alongside a recently used workspace. The control skips only this step. The script leaves the operation bytes intact and lets jj perform the deletion.
3. In the primary, run `jj op abandon ..<cutoff>` and ordinary `jj util gc`. Confirm there is one operation head, the cutoff is absent from its history, and `jj status` succeeds. The secondary’s old operation file still exists.
4. Create one file in the secondary, then run `jj workspace update-stale` there. Explicit stale updates make the trigger visible. The test sets `snapshot.auto-update-stale = false` and runs the commands sequentially.
5. Run plain `jj status` in the primary. Inspect both surviving heads individually to check the original bookmark target and the secondary’s new file.

## Expected and observed results

The secondary’s edit should remain recoverable and the primary should stay usable. If jj cannot reconcile the histories, it should report the problem before publishing a head that prevents other workspaces from opening the repository.

| Run | After GC, before the secondary edit | Secondary `update-stale` | Primary `status` afterwards |
| --- | --- | --- | --- |
| jj 0.46.0, aged cutoff | Primary status succeeds | Exits 255 | Exits 255, two heads remain |
| jj 0.47.1, aged cutoff | Primary status succeeds | Exits 255 | Exits 255, two heads remain |
| Control on both versions, recent cutoff | Primary status succeeds | Exits 0 | Exits 0, one head, abandoned cutoff is back in the log |

Both failing commands report the **same operation ID**, abbreviated here.

```text
Internal error: Failed to load an operation
Caused by:
1: Object <cutoff-id> of type operation not found
2: Cannot access <repo>/op_store/operations/<cutoff-id>
3: No such file or directory (os error 2)
```

The test checks that the extra head’s parent is the old secondary operation. Reading the extra head explicitly returns the exact contents of the file created in step 4. Reading the healthy head explicitly returns the original bookmark target. The control checks reachability in the operation log before and after the update. The cutoff file exists on disk throughout that run.

## How one workspace affects the whole repository

An **operation** records a repository view and links to parent operations. The view includes bookmarks, visible commit heads, and the working-copy commit for each workspace. Each workspace also records the **operation ID** it last worked against in its own checkout metadata. A bookmark can still point to the correct commit while a workspace points to an obsolete operation.

1. **Pruning rewrites surviving operations.** `jj op abandon ..<cutoff>` reparents descendants. Their operation IDs change even when their views stay identical. In 0.47.1 the command updates the invoking workspace’s checkout if it records an old operation head. Other workspaces keep their old IDs. The date the secondary was last used does not protect it. [Operation pruning and checkout update](https://github.com/jj-vcs/jj/blob/v0.47.1/cli/src/commands/operation/abandon.rs#L101-L147)
2. **Default GC can leave part of the old chain.** GC walks the parents of the current repo operation. For unreachable files it applies a 14-day cutoff to each file’s modification time. A recent unreachable operation file can therefore survive while one of its parents or more distant ancestors is removed. In the incident it was a distant ancestor. [GC entry point](https://github.com/jj-vcs/jj/blob/v0.47.1/cli/src/commands/util/gc.rs#L49-L63) · [Operation-store traversal and age check](https://github.com/jj-vcs/jj/blob/v0.47.1/lib/src/simple_op_store.rs#L241-L306)
3. **The secondary can still read its old operation.** `workspace update-stale` loads that operation and snapshots pending edits against it. It publishes a new operation whose parent is the old operation. It then reloads the shared repository to reconcile the heads. If the workspace’s recorded operation itself is missing, jj takes a separate recovery path. The failure here requires that operation to survive. [Stale-workspace recovery](https://github.com/jj-vcs/jj/blob/v0.47.1/cli/src/cli_util.rs#L610-L643) · [Missing-operation branch](https://github.com/jj-vcs/jj/blob/v0.47.1/cli/src/cli_util.rs#L724-L749)
4. **Resolving the heads needs the missing ancestor.** At this point the primary’s rewritten head has a complete history. The newly published snapshot is readable, but its old history has a gap. Ordinary repo loading tries to reconcile both heads and fails. In the incident even `jj status --ignore-working-copy` failed. Selecting one known operation explicitly with `--at-op` still allowed us to read its view and save patches.

Upstream PR #10712 describes a related way to leave the *invoking* workspace on a rewritten operation and gives a different reproducer. Its description explicitly calls out the unresolved secondary-workspace case. The tests above exercise that case with default GC. [Upstream PR #10712](https://github.com/jj-vcs/jj/pull/10712)

In the original repository we found the rewritten counterpart of the newer snapshot’s parent on the healthy history. This let us preserve the snapshot and the complete retained history together. The recovery notes describe how we established that equivalence and checked the result. [Incident recovery](./recovery.md)
