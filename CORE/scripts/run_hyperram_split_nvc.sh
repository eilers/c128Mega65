#!/usr/bin/env bash
# Run tb_hyperram_split (hyperram_ctrl.vhd's G_SPLIT_READS, behind the real
# arbiter, hyperram_errata and hyperram_config) with nvc, in every traffic mode.
#
# Usage: CORE/scripts/run_hyperram_split_nvc.sh [work dir]

set -euo pipefail

repo=$(cd "$(dirname "$0")/../.." && pwd)
work=${1:-"$repo/CORE/hyperram_split_nvc"}
mkdir -p "$work"
cd "$work"

m2m="$repo/M2M/vhdl"
nvc --std=2008 -a \
    "$m2m/memory/avm_arbit.vhd" "$m2m/memory/avm_arbit_general.vhd" \
    "$m2m/controllers/hyperram/hyperram_errata.vhd" "$m2m/controllers/hyperram/hyperram_config.vhd" \
    "$m2m/controllers/hyperram/hyperram_ctrl.vhd" \
    "$repo/CORE/sim/tb_hyperram_split.vhd"

fail=0
for mode in 1 2 3 4; do
  nvc --std=2008 --ieee-warnings=off -e tb_hyperram_split -gG_MODE=$mode -r --exit-severity=failure \
    > "tb_hyperram_split_$mode.log" 2>&1 || true
  grep -h "core reads\|device reads" "tb_hyperram_split_$mode.log" | sed 's/^\*\* Note: [0-9a-z+]*: //'
  grep -q "ALL CHECKS PASSED" "tb_hyperram_split_$mode.log" || { echo "mode $mode FAILED"; fail=1; }
done
[[ $fail == 0 ]] && echo "HYPERRAM SPLIT SIM: PASSED" || { echo "HYPERRAM SPLIT SIM: FAILED"; exit 1; }
