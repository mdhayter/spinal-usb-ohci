#!/usr/bin/env bash
# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Run the tests on UsbOhciMocha and UsbOhciWren. Run inside the flake's shell:
#   nix develop -c scripts/test.sh
#   SEEDS=1,2,3 LINE_DELAY=0 TOPS="mocha wren" FREQS="60000000 48000000" scripts/test.sh
# FREQS lists the PHY clocks in Hz, each run on every top (default 60000000, the TUSB1210's).
set -euo pipefail
cd "$(dirname "$0")/.."

seeds=${SEEDS:-1,2,3,4,5,6,7,8,9,10,59}
delay=${LINE_DELAY:-0}
tops=${TOPS:-mocha wren}
freqs=${FREQS:-60000000}

cmds=()
for top in $tops; do
  for freq in $freqs; do
    a="--top $top --phy-frequency $freq"
    cmds+=("Test/runMain usbohci.UsbOhciPowerSim $a"
           "Test/runMain usbohci.UsbOhciRandomSim $a --seeds $seeds --line-delay $delay"
           "Test/runMain usbohci.UsbOhciRandomSim $a --seeds $seeds --line-delay $delay --pre")
  done
done
sbt -batch "${cmds[@]}"
