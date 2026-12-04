# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
#
# Out-of-context synthesis of a netlist for the Genesys 2 (xc7k325t), for its size: gen/UsbOhciMocha.v
# (default) or gen-wren/UsbOhciWrenP1F60.v. Reports go to build/ooc/ (Mocha) or build/ooc-wren/.
#   vivado -mode batch -source scripts/synth_ooc.tcl [-tclargs wren]   (from the repo root)
set part xc7k325tffg900-2
if {[llength $argv] > 0 && [lindex $argv 0] eq "wren"} {
  set top UsbOhciWrenP1F60; set netlist gen-wren/UsbOhciWrenP1F60.v; set out build/ooc-wren
} else {
  set top UsbOhciMocha; set netlist gen/UsbOhciMocha.v; set out build/ooc
}
file mkdir $out
read_verilog $netlist
synth_design -top $top -part $part -mode out_of_context
create_clock -name ctrl_clk -period 20.000 [get_ports ctrl_clk]
create_clock -name phy_clk -period 16.667 [get_ports phy_clk]
set_clock_groups -asynchronous -group ctrl_clk -group phy_clk
report_utilization -file $out/utilization.rpt
report_utilization -hierarchical -hierarchical_depth 3 -file $out/utilization_hier.rpt
report_timing_summary -file $out/timing_summary.rpt
report_ram_utilization -file $out/ram.rpt
