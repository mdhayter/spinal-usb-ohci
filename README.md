# spinal-usb-ohci

The SpinalHDL `UsbOhci` USB 1.1 (full/low-speed) OHCI host controller, configured for two designs
on the Genesys 2, each a generator and its committed output, vendored with `util/vendor.py`:

- **lowRISC Mocha:** `src/main/scala/mocha/UsbOhciMocha.scala` (from SpinalHDL's `UsbOhciAxi4`), output
  in `gen/` (`only_subdir: gen`).
- **Wren**, a Pavona top: `src/main/scala/wren/UsbOhciWren.scala` (from SpinalHDL's
  `UsbOhciWishbone`, with UsbOhciMocha's changes), output in `gen-wren/` (`only_subdir: gen-wren`).

- Mocha's configuration: one port, 60 MHz PHY clock (the TUSB1210's ULPI_CLK), 64-bit AXI4 DMA,
  32-bit AXI4 control port with a 6-bit ID, port power and overcurrent brought out, asynchronous
  active-low resets. See `gen/GENERATED.md`.
- Wren's configurations: the same core, parameters and root-hub fixes, one netlist per port count
  and PHY clock (`UsbOhciWrenP1F60` and `UsbOhciWrenP2F60` at 60 MHz for the TUSB1210,
  `UsbOhciWrenP1F48` and `UsbOhciWrenP2F48` at 48 MHz for boards without a ULPI PHY; Wren's IP picks
  one), and two bus-neutral single-beat 32-bit ports for Pavona's TL-UL adapters (Spinal has no
  OpenTitan TL-UL): control (`io_ctrl_*`, 12-bit byte address) and DMA (`io_dma_*`, through
  `BmbUnburstify`, up to two accesses in flight). Each is req/gnt/rvalid: every granted request gets
  exactly one response, reads and writes alike, in order, at least a cycle later, with no
  back-pressure. See `gen-wren/GENERATED.md`.
- Regenerate: `nix develop -c scripts/regen.sh [mocha|wren]` (both by default). Check that the
  output is current: `nix develop -c scripts/regen.sh --check`. Each netlist records the last
  commit of its own generator sources. sbt fetches the pinned SpinalHDL (`build.sbt`) from
  Maven, so this needs the network; the nix shell gives JDK 21, sbt and Verilator only.
- Tests (`src/test/scala/usbohci/`, Verilator through SpinalSim, work in `build/sim/`), on either top
  itself (`--top mocha`, the default, or `--top wren`) with its own ports, resets and clocks (50 MHz
  bus, 60 MHz PHY, or `--phy-frequency HZ`): AXI memory and driver for Mocha, req/gnt/rvalid ones
  for Wren (random grants and response delays):
  - `nix develop -c scripts/test.sh` runs both below on both tops (the random test with and
    without `--pre`); `FREQS="60000000 48000000"` adds the 48 MHz PHY clock.
  - `UsbOhciRandomSim`: SpinalHDL's random host test (from its `SpinalSimUsbHostTester`)
    against its USB device models; `--seeds`, `--line-delay N` (extra PHY clocks each way on
    D+/D-, standing in for the ULPI bridge and the PHY), `--pre` (low-speed traffic on the full-speed
    port, as to a low-speed device behind a hub), `--blank-echo` (the receive lines read idle
    while the controller transmits and for `2 * delay + 5` cycles after, so it doesn't hear its own
    delayed echo), `--ports`, `--low-speed`, `--wave`, `--trace`.
  - `UsbOhciPowerSim`: directed test of port power and overcurrent.
- Size: `vivado -mode batch -source scripts/synth_ooc.tcl [-tclargs wren]` (out-of-context, xc7k325t;
  reports in `build/ooc/` or `build/ooc-wren/`).

Licence: MIT, like spinal.lib (`LICENSE`, `LICENSE.SpinalHDL`).
