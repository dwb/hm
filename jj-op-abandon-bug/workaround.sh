#!/bin/sh
set -eu

op_head() {
    jj op log --at-op=@ -n 1 --no-graph -T id
}

# Run from an empty directory. Create the same two workspaces as reproduce.sh.
mkdir primary
cd primary
jj debug init-simple
cutoff=$(op_head)
jj workspace add ../secondary
echo "primary edit" > primary.txt
echo "pending edit" > ../secondary/pending.txt
# Simulate an old operation so this example can exercise default GC immediately.
touch -t 200001010000 ".jj/repo/op_store/operations/$cutoff"

# Pause other writers through GC. Snapshot every workspace, primary last.
(cd ../secondary && jj status)
jj status
jj op abandon "..$cutoff"
pruned_head=$(op_head)

# Update every workspace while the old operation history is still readable.
for workspace in . ../secondary; do
    (
        cd "$workspace"
        jj workspace update-stale
        if ! jj debug working-copy --ignore-working-copy |
            grep -Fxq "Current operation: OperationId(\"$pruned_head\")"; then
            echo "Stopping before GC: $workspace did not reach the rewritten head." >&2
            exit 1
        fi
    )
done
if [ "$(op_head)" != "$pruned_head" ]; then
    echo "Stopping before GC: the shared operation head changed." >&2
    exit 1
fi

jj util gc
test ! -e ".jj/repo/op_store/operations/$cutoff"

# Check the original edit, then take a new snapshot from the secondary.
cd ../secondary
test "$(jj file show --ignore-working-copy pending.txt)" = "pending edit"
echo "later edit" >> pending.txt
jj status
cd ../primary
jj status
