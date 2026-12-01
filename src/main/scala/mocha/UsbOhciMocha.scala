// Copyright (c) 2016 Spinal HDL contributors
// Copyright Mark Hayter.
// SPDX-License-Identifier: MIT

// The SpinalHDL UsbOhci USB 1.1 host controller, configured for lowRISC Mocha.
//
// Copied and modified from spinal/lib/com/usb/ohci/UsbOhciAxi4.scala (object UsbOhciAxi4 and
// case class UsbOhciAxi4) in SpinalHDL v1.15.0. Changes:
// - the PHY's port power and overcurrent (management) are brought out, where UsbOhciAxi4 ties
//   overcurrent to False and leaves power unconnected;
// - both clock domains have an asynchronous active-low reset (ctrl_rst_n, phy_rst_n), as Mocha's
//   resets are;
// - the control port's AXI ID width is a parameter, so it can match Mocha's crossbar;
// - Mocha's defaults: one port, a 60 MHz PHY clock (the TUSB1210's ULPI_CLK, 5 x 12 MHz) and a
//   64-bit DMA port (Mocha's AXI data width).

package mocha

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi.{Axi4, Axi4Config}
import spinal.lib.bus.bmb.{Axi4SharedToBmb, BmbToAxi4SharedBridge}
import spinal.lib.com.usb.ohci.{OhciPortParameter, UsbOhci, UsbOhciParameter}
import spinal.lib.com.usb.phy.UsbHubLsFs.CtrlCc
import spinal.lib.com.usb.phy.{UsbHostManagementIo, UsbLsFsPhy, UsbPhyFsNativeIo}

object UsbOhciMocha extends App {
  var netlistDirectory = "gen"
  var netlistName = "UsbOhciMocha"
  var portCount = 1
  var phyFrequency = 60000000
  var dmaWidth = 64
  var ctrlIdWidth = 6

  assert(new scopt.OptionParser[Unit]("UsbOhciMocha") {
    help("help").text("prints this usage text")
    opt[String]("netlist-directory") action { (v, c) => netlistDirectory = v }
    opt[String]("netlist-name") action { (v, c) => netlistName = v }
    opt[Int]("port-count") action { (v, c) => portCount = v }
    opt[Int]("phy-frequency") action { (v, c) => phyFrequency = v }
    opt[Int]("dma-width") action { (v, c) => dmaWidth = v }
    opt[Int]("ctrl-id-width") action { (v, c) => ctrlIdWidth = v }
  }.parse(args, ()).isDefined)

  val p = UsbOhciParameter(
    noPowerSwitching = false,
    powerSwitchingMode = false,
    noOverCurrentProtection = false,
    powerOnToPowerGoodTime = 10,
    dataWidth = dmaWidth,
    portsConfig = List.fill(portCount)(OhciPortParameter())
  )

  val resetConfig = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW)

  SpinalConfig(
    globalPrefix = s"${netlistName}_",
    targetDirectory = netlistDirectory
  ).generateVerilog(
    UsbOhciMocha(
      p,
      ctrlIdWidth,
      ClockDomain.external("ctrl", config = resetConfig),
      ClockDomain.external("phy", config = resetConfig,
        frequency = FixedFrequency(phyFrequency Hz))
    ).setDefinitionName(netlistName)
  )
}

case class UsbOhciMocha(p: UsbOhciParameter, ctrlIdWidth: Int, frontCd: ClockDomain,
    backCd: ClockDomain) extends Component {
  val ctrlParameter = Axi4Config(
    addressWidth = 12,
    dataWidth = 32,
    idWidth = ctrlIdWidth
  )

  val dmaParameter = BmbToAxi4SharedBridge.getAxi4Config(UsbOhci.dmaParameter(p))

  val io = new Bundle {
    val dma = master(Axi4(dmaParameter))
    val ctrl = slave(Axi4(ctrlParameter))
    val interrupt = out Bool()
    // In the PHY clock domain.
    val usb = Vec(master(UsbPhyFsNativeIo()), p.portCount)
    // In the PHY clock domain: power is the port power switch, overcurrent must be synchronised
    // to the PHY clock outside.
    val management = Vec(master(UsbHostManagementIo()), p.portCount)
  }

  val front = frontCd on new Area {
    val dmaBridge = BmbToAxi4SharedBridge(UsbOhci.dmaParameter(p))
    dmaBridge.io.output.toAxi4() <> io.dma

    val ctrlBridge = new Axi4SharedToBmb(ctrlParameter)
    ctrlBridge.io.axi <> io.ctrl.toShared()

    val ohci = UsbOhci(p, ctrlBridge.io.bmb.p)
    ohci.io.dma <> dmaBridge.io.input
    ohci.io.ctrl <> ctrlBridge.io.bmb
    ohci.io.interrupt <> io.interrupt
  }

  val back = backCd on new Area {
    val phy = UsbLsFsPhy(p.portCount)
    phy.io.management <> io.management
    val native = phy.io.usb.map(_.toNativeIo())
    val buffer = native.map(_.bufferized())
    io.usb <> Vec(buffer)
  }

  val cc = CtrlCc(p.portCount, frontCd, backCd)
  cc.input <> front.ohci.io.phy
  cc.output <> back.phy.io.ctrl
}
