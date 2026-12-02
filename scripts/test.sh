#!/usr/bin/env bash
# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Run the UsbOhciMocha tests. Run inside the flake's shell:  nix develop -c scripts/test.sh
#   SEEDS=1,2,3 LINE_DELAY=0 scripts/test.sh
set -euo pipefail
cd "$(dirname "$0")/.."

seeds=${SEEDS:-1,2,3,4,5,6,7,8,9,10,59}
delay=${LINE_DELAY:-0}

sbt -batch "Test/runMain mocha.UsbOhciMochaPowerSim" \
  "Test/runMain mocha.UsbOhciMochaRandomSim --seeds $seeds --line-delay $delay" \
  "Test/runMain mocha.UsbOhciMochaRandomSim --seeds $seeds --line-delay $delay --pre"
