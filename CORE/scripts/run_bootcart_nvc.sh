#!/usr/bin/env bash
# Run tb_bootcart (the boot cartridge, CORE/vhdl/bootcart.vhd) with nvc
# (brew install nvc). Takes a few seconds; no Vivado needed.
#
# Usage: CORE/scripts/run_bootcart_nvc.sh [work dir]

set -euo pipefail

repo=$(cd "$(dirname "$0")/../.." && pwd)
work=${1:-"$repo/CORE/bootcart_nvc"}
mkdir -p "$work"
cd "$work"

nvc --std=2008 -a \
    "$repo/CORE/vhdl/bootcart.vhd" \
    "$repo/CORE/sim/tb_bootcart.vhd"
nvc --std=2008 --ieee-warnings=off -e tb_bootcart -r --exit-severity=error 2>&1 | tee tb_bootcart.log

grep -q "ALL CHECKS PASSED" tb_bootcart.log && echo "BOOT CART SIM: PASSED" || { echo "BOOT CART SIM: FAILED"; exit 1; }
