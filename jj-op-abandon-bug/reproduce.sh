#!/bin/sh
set -eu

mkdir primary
cd primary
jj debug init-simple
cutoff=$(jj op log -n 1 --no-graph -T id)
jj workspace add ../secondary
jj describe -m "primary work"

# Make the cutoff operation old enough for ordinary GC to remove it.
touch -t 200001010000 ".jj/repo/op_store/operations/$cutoff"
jj op abandon "..$cutoff"
jj util gc
jj status  # Still works in the primary.

cd ../secondary
echo "pending edit" > pending.txt
jj workspace update-stale || true  # Continue after the expected error.

cd ../primary
jj status  # Now fails with the same missing operation.
