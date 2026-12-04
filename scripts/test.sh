#!/usr/bin/env bash
# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Run the tests on UsbOhciMocha and UsbOhciWren. Run inside the flake's shell:
#   nix develop -c scripts/test.sh
#   SEEDS=1,2,3 LINE_DELAY=0 TOPS="mocha wren" scripts/test.sh
set -euo pipefail
cd "$(dirname "$0")/.."

seeds=${SEEDS:-1,2,3,4,5,6,7,8,9,10,59}
delay=${LINE_DELAY:-0}
tops=${TOPS:-mocha wren}

cmds=()
for top in $tops; do
  cmds+=("Test/runMain mocha.UsbOhciMochaPowerSim --top $top"
         "Test/runMain mocha.UsbOhciMochaRandomSim --top $top --seeds $seeds --line-delay $delay"
         "Test/runMain mocha.UsbOhciMochaRandomSim --top $top --seeds $seeds --line-delay $delay --pre")
done
sbt -batch "${cmds[@]}"
