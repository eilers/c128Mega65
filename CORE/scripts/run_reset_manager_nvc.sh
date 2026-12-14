#!/usr/bin/env bash
# Run tb_reset_manager (the reset button's short and long press, and the short press that
# restarts a stopped firmware, M2M/vhdl/reset_manager.vhd) with nvc (brew install nvc).
# Takes a second; no Vivado needed.
#
# Usage: CORE/scripts/run_reset_manager_nvc.sh [work dir]

set -euo pipefail

repo=$(cd "$(dirname "$0")/../.." && pwd)
work=${1:-"$repo/CORE/reset_manager_nvc"}
mkdir -p "$work"
cd "$work"

nvc --std=2008 -a \
    "$repo/M2M/vhdl/debounce.vhd" \
    "$repo/M2M/vhdl/reset_manager.vhd" \
    "$repo/CORE/sim/tb_reset_manager.vhd"
nvc --std=2008 --ieee-warnings=off -e tb_reset_manager -r --exit-severity=error 2>&1 | tee tb_reset_manager.log

grep -q "ALL CHECKS PASSED" tb_reset_manager.log && echo "RESET MANAGER SIM: PASSED" || { echo "RESET MANAGER SIM: FAILED"; exit 1; }
