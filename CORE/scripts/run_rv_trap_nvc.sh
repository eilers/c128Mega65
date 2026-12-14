#!/usr/bin/env bash
# Run tb_rv_soc (the RISC-V system CPU, M2M/vhdl/rv) with the firmware and a bad
# instruction in HyperRAM, at shell_start, with nvc (brew install nvc): the firmware must
# trap, mark itself stopped for the reset button, and its trap screen must tell damage in
# HyperRAM from a read error (fw/trapinfo.c). Takes a few minutes, for the firmware reads
# its whole image back; no Vivado needed. Build the firmware first (make -C M2M/firmware).
#
# Usage: CORE/scripts/run_rv_trap_nvc.sh [work dir]

set -euo pipefail

repo=$(cd "$(dirname "$0")/../.." && pwd)
work=${1:-"$repo/CORE/rv_soc_nvc"}
mkdir -p "$work"
cd "$work"

neo=("$repo/M2M/vhdl/rv/neorv32_bootrom_image.vhd")
while read -r f; do neo+=("$repo/CORE/vhdl/neorv32/$f"); done < "$repo/CORE/vhdl/neorv32/file_list.txt"

nvc --std=2008 --work=neorv32 -a "${neo[@]}"
nvc --std=2008 -L . -a \
    "$repo/M2M/vhdl/qnice_tools.vhd" \
    "$repo/M2M/vhdl/av_pipeline/video_modes_pkg.vhd" \
    "$repo/CORE/vhdl/globals.vhd" \
    "$repo/CORE/vhdl/config.vhd" \
    "$repo/M2M/vhdl/sd/sdhost.vhd" \
    "$repo/M2M/vhdl/sd/sdmux.vhd" \
    "$repo/M2M/vhdl/rv/rv_hr_bridge.vhd" \
    "$repo/M2M/vhdl/rv/rv_soc.vhd" \
    "$repo/CORE/sim/tb_rv_soc.vhd"

image="$repo/M2M/firmware/build/fw_hr.txt"
map="$repo/M2M/firmware/build/fw.map"
[ -f "$image" ] || { echo "RV TRAP SIM: FAILED, no $image (make -C M2M/firmware)"; exit 1; }
start=$(awk '$2 == "shell_start" { print $1 }' "$map")
[ -n "$start" ] || { echo "RV TRAP SIM: FAILED, no shell_start in $map"; exit 1; }
bad=$(( (start - 0x40600000) / 2 ))
for once in false true; do
   nvc --std=2008 -L . --ieee-warnings=off -e tb_rv_soc -gG_BOOT_ROM="$repo/M2M/firmware/test/fwboot.rom" \
       -gG_HR_IMAGE="$image" -gG_HR_BAD=$bad -gG_HR_BAD_ONCE=$once -r --exit-severity=error 2>&1 | tee tb_rv_trap_$once.log
   grep -q "ALL CHECKS PASSED" tb_rv_trap_$once.log && echo "RV TRAP SIM (read error only: $once): PASSED" ||
      { echo "RV TRAP SIM (read error only: $once): FAILED"; exit 1; }
done
