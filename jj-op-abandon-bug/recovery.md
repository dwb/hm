# Recovering the edits on both operation heads

This is the recovery performed on the affected jj 0.46.0 repository. It depended on finding the exact rewritten counterpart of the new snapshot’s parent. The runnable reproduction demonstrates the failure but does not assume that its two heads have this additional relationship. [Bug report and reproduction](./README.md)

## State at diagnosis

| Operation | What we found |
| --- | --- |
| **H — healthy head** | The primary’s head after pruning. Its parent chain and repository view were readable. It contained both priority bookmarks and the secondary workspace’s earlier working-copy commit. |
| **P — old parent** | The operation still recorded by the secondary when it started recovery. Its operation and view were readable. Walking farther back encountered a missing operation. |
| **S — secondary snapshot** | The other published head. Its metadata recorded `jj workspace update-stale` and a working-copy snapshot in the secondary. Its only parent was P. The predecessor record identified the secondary’s working-copy commit before and after the edit. |

P had been recorded less than twelve minutes before S. The missing operation was much farther back in P’s ancestry. Comparing H’s view to S’s showed that one workspace advanced and one visible commit head was replaced. Their local bookmark targets agreed. We saved the incremental patch from the secondary’s old commit to its new one as well as the full working-copy patch. Simply discarding S would have left the shared view pointing at the earlier commit. Selecting S alone would still have left a gap in its operation ancestry.

The decisive comparison was **P against H**. Their view IDs, operation metadata, and commit predecessor records were identical. Only their operation parents differed. This established that H represented the same repository state on the rewritten history and could serve as the parent for a replacement of S. Similar timestamps, matching bookmark names, or identical files in one checkout would have been insufficient evidence.

## What we did

1. **Preserved both sides of the failure.** With other writers paused, we saved both head markers, both head operations and their views, the available workspace checkout records, and recovery patches outside the working copies. We used explicit operation IDs to inspect each side. We recorded working-copy commit IDs and patch digests so subsequent checks could compare content as well as refs.
2. **Built an isolated rehearsal.** We copied the jj store, backing object database, workspace metadata, and tracked and visible working files. We redirected the copied workspace links, backing-store paths, worktree registrations, and configuration to the copy. We confirmed that ordinary repo loading failed there on the same missing operation and that the pinned patches matched the originals.
3. **Generated a replacement snapshot operation R.** In a separate scratch store we constructed a short operation chain with H as the base, a temporary intermediate operation, and a copy of S above it. We had jj remove that intermediate operation with `op abandon --ignore-working-copy` there. That made jj itself write R with H as its sole parent. We independently checked its content-derived operation ID and checked that every non-parent field matched S, including its view, metadata, and predecessor record. R therefore recorded the same edit and pointed to the complete history through H.
4. **Checked each workspace before changing its checkout record.** We compared the workspace name and recorded working-copy tree IDs against the actual commit trees in R’s view, including the multiple tree IDs used for conflicts. Ten workspaces matched. One old workspace recorded a different tree. Its working-copy entry in the view was preserved, but its local checkout metadata was left alone and it was excluded from the claim of recovery.
5. **Rehearsed the switch and its reversal.** On the copy, we installed R, made it the sole operation head, and changed only the stored operation ID in the ten matching checkout records. We verified the retained operation ancestry and patches. We ran ordinary status in all ten workspaces, then exercised two especially important secondary workspaces by editing a file, snapshotting, restoring its contents, and snapshotting again. We checked the resulting parent and predecessor links and the final file trees. A separate rollback test recovered the original two head markers and the exact original bytes of all ten checkout records.
6. **Applied the tested change under locks.** Immediately before applying it, we rechecked the live heads, operation objects, views, checkout records, and commit trees against the rehearsal inputs. We acquired the repo’s import/export and operation-head locks and the ten working-copy locks, then rechecked the inputs under those locks. We staged the replacement and rollback files. We installed R, published its head marker, atomically replaced the ten checkout records, and moved the original head markers to the rollback directory. The original operation objects were retained. The procedure included a rollback path for errors during the switch. It did not check out files or rewrite commits.

The position after the repair was `R → H → retained operation history`, where each arrow points to a parent. R reused S’s view, so the latest workspace commit and its predecessor were preserved. The operations the user had deliberately pruned remained outside the repaired history.

## What we verified

| Check | Result |
| --- | --- |
| Operation history | One live operation head. From it, 11,301 stored operations could be walked and all 11,263 distinct referenced views existed. |
| Current repository view | R used S’s exact view. All 713 local bookmark entries, workspace-to-commit entries, and 750 visible commit heads matched the saved view. A walk from those commit heads reached 26,434 distinct commits. |
| Priority work | Both named bookmark targets and both priority workspace commit IDs matched the saved values. Their patches matched byte for byte with the same diff settings. On the rehearsal copy, all 5,227 distinct trees at those four commits could be read and all 21,134 referenced file objects existed. |
| Working copies | All ten repaired checkout records named operations reachable from the live head. Their recorded working-copy patches matched the saved patches. Plain `jj status` succeeded in the primary and both priority secondary workspaces on the live repo. The edit-and-restore tests ran on the rehearsal copy. |
| Working files | Before-and-after rehearsal digests matched across 162,664 inventoried file and symlink paths, including contents or symlink targets and executable bits. |

This recovery preserved the current view and the secondary edit. The existence of every object referenced only by history that had already been pruned was outside the verification. If P and H had differed in their views or other non-parent fields, attaching S directly to H could have displaced independent work. That case would require reconciling the two views or recovering changes individually from saved patches or a backup.

## Separate configuration problem found during verification

After the operation repair, `trunk()` resolved to the root commit. During verification, a `jj diff` invocation had used the **live checkout** with the rehearsal’s temporary configuration environment. This caused jj to generate a different repo configuration ID. The original per-repository configuration still existed and defined `trunk()` as `develop@origin`.

We saved the replacement ID, restored the original `.jj/repo/config-id`, and checked that `trunk()`, the remote-tracking bookmark, and the local `develop` bookmark resolved to the same commit. The operation repair and this configuration correction addressed different causes. A rehearsal should bind **both** its working directory and its configuration paths to the intended copy for every jj invocation, including reads.
