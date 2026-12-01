# spinal-usb-ohci

The SpinalHDL `UsbOhci` USB 1.1 (full/low-speed) OHCI host controller, configured for lowRISC
Mocha on the Genesys 2: a generator (`src/main/scala/mocha/UsbOhciMocha.scala`, from SpinalHDL's
`UsbOhciAxi4`) and its committed output in `gen/`, which Mocha vendors with `util/vendor.py`
(`only_subdir: gen`).

- Configuration: one port, 60 MHz PHY clock (the TUSB1210's ULPI_CLK), 64-bit AXI4 DMA, 32-bit
  AXI4 control port with a 6-bit ID, port power and overcurrent brought out, asynchronous
  active-low resets. See `gen/GENERATED.md`.
- Regenerate: `nix develop -c scripts/regen.sh`. Check that `gen/` is current:
  `nix develop -c scripts/regen.sh --check`. sbt fetches the pinned SpinalHDL (`build.sbt`) from
  Maven, so this needs the network; the nix shell gives JDK 21, sbt and Verilator only.
- Size: `vivado -mode batch -source scripts/synth_ooc.tcl` (out-of-context, xc7k325t).

Licence: MIT, like spinal.lib (`LICENSE`, `LICENSE.SpinalHDL`).
