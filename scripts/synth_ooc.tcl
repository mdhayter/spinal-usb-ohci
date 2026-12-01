# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Out-of-context synthesis of gen/UsbOhciMocha.v for the Genesys 2 (xc7k325t), for its size.
#   vivado -mode batch -source scripts/synth_ooc.tcl   (from the repo root)
set part xc7k325tffg900-2
file mkdir build/ooc
read_verilog gen/UsbOhciMocha.v
synth_design -top UsbOhciMocha -part $part -mode out_of_context
create_clock -name ctrl_clk -period 20.000 [get_ports ctrl_clk]
create_clock -name phy_clk -period 16.667 [get_ports phy_clk]
set_clock_groups -asynchronous -group ctrl_clk -group phy_clk
report_utilization -file build/ooc/utilization.rpt
report_utilization -hierarchical -hierarchical_depth 3 -file build/ooc/utilization_hier.rpt
report_timing_summary -file build/ooc/timing_summary.rpt
report_ram_utilization -file build/ooc/ram.rpt
