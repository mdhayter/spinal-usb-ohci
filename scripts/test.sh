#!/usr/bin/env bash
# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Run the tests on UsbOhciMocha and UsbOhciWren. Run inside the flake's shell:
#   nix develop -c scripts/test.sh
#   SEEDS=1,2,3 LINE_DELAY=0 TOPS="mocha wren" scripts/test.sh
# Wren runs at each PHY clock it has a netlist for (60 and 48 MHz); Mocha at 60 MHz.
set -euo pipefail
cd "$(dirname "$0")/.."

seeds=${SEEDS:-1,2,3,4,5,6,7,8,9,10,59}
delay=${LINE_DELAY:-0}
tops=${TOPS:-mocha wren}

cmds=()
for top in $tops; do
  freqs=(60000000); [[ $top == wren ]] && freqs+=(48000000)
  for f in "${freqs[@]}"; do
    a="--top $top --phy-frequency $f"
    cmds+=("Test/runMain mocha.UsbOhciMochaPowerSim $a"
           "Test/runMain mocha.UsbOhciMochaRandomSim $a --seeds $seeds --line-delay $delay"
           "Test/runMain mocha.UsbOhciMochaRandomSim $a --seeds $seeds --line-delay $delay --pre")
  done
done
sbt -batch "${cmds[@]}"
