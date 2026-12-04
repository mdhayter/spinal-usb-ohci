// Copyright (c) 2016 Spinal HDL contributors
// Copyright Mark Hayter.
// SPDX-License-Identifier: MIT

// The SpinalHDL UsbOhci USB 1.1 host controller, configured for Wren, a Pavona top (TL-UL bus).
//
// Copied and modified from spinal/lib/com/usb/ohci/UsbOhciWishbone.scala (object UsbOhciWishbone
// and case class UsbOhciWishbone) in SpinalHDL v1.15.0, with UsbOhciMocha's changes. Spinal has
// no OpenTitan TL-UL (no integrity bits), so this top is bus-neutral: two plain single-beat ports
// that Pavona's own adapters (tlul_adapter_sram for the control port, tlul_adapter_host for DMA)
// turn into TL-UL. Changes from UsbOhciWishbone:
// - control and DMA as req/gnt/rvalid ports (WrenBus below) instead of Wishbone; the DMA port is
//   single-beat through BmbUnburstify and keeps several accesses in flight;
// - the PHY's port power and overcurrent (management) brought out, asynchronous active-low resets
//   in both clock domains, UsbOhciMocha's root-hub fixes and its parameters (UsbOhciMocha.parameter);
// - Wren's defaults: one port, a 60 MHz PHY clock (the TUSB1210's ULPI_CLK, 5 x 12 MHz), a 32-bit
//   DMA port (Wren's bus width), two DMA accesses in flight.

package wren

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbParameter, BmbUnburstify}
import spinal.lib.com.usb.ohci.{UsbOhci, UsbOhciParameter}
import spinal.lib.com.usb.phy.UsbHubLsFs.CtrlCc
import spinal.lib.com.usb.phy.{UsbHostManagementIo, UsbLsFsPhy, UsbPhyFsNativeIo}

// A single-beat 32-bit port, seen from its master. Every granted request (req && gnt) gets
// exactly one response (rvalid), reads and writes alike, in request order, with no back-pressure
// on rvalid. Byte addresses; be says which bytes of wdata a write writes (reads return the whole
// word). err with rvalid reports a failed access.
case class WrenBus(addressWidth: Int) extends Bundle with IMasterSlave {
  val req = Bool()
  val gnt = Bool()
  val we = Bool()
  val addr = UInt(addressWidth bits)
  val wdata = Bits(32 bits)
  val be = Bits(4 bits)
  val rvalid = Bool()
  val rdata = Bits(32 bits)
  val err = Bool()

  override def asMaster(): Unit = {
    out(req, we, addr, wdata, be)
    in(gnt, rvalid, rdata, err)
  }
}

object UsbOhciWren extends App {
  def parameter(portCount: Int) = mocha.UsbOhciMocha.parameter(portCount, dmaWidth = 32)

  var netlistDirectory = "gen-wren"
  var netlistName = "UsbOhciWrenP1F60"
  var portCount = 1
  var phyFrequency = 60000000
  var dmaOutstanding = 2

  assert(new scopt.OptionParser[Unit]("UsbOhciWren") {
    help("help").text("prints this usage text")
    opt[String]("netlist-directory") action { (v, c) => netlistDirectory = v }
    opt[String]("netlist-name") action { (v, c) => netlistName = v }
    opt[Int]("port-count") action { (v, c) => portCount = v }
    opt[Int]("phy-frequency") action { (v, c) => phyFrequency = v }
    opt[Int]("dma-outstanding") action { (v, c) => dmaOutstanding = v }
  }.parse(args, ()).isDefined)

  val resetConfig = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW)

  SpinalConfig(
    globalPrefix = s"${netlistName}_",
    targetDirectory = netlistDirectory
  ).generateVerilog(
    UsbOhciWren(
      parameter(portCount),
      dmaOutstanding,
      ClockDomain.external("ctrl", config = resetConfig),
      ClockDomain.external("phy", config = resetConfig,
        frequency = FixedFrequency(phyFrequency Hz))
    ).setDefinitionName(netlistName)
  )
}

// phySim, for simulation only (gen-wren/ has it off): shortens the PHY's port reset and resume timers,
// and adds the DMA port's contract checks.
case class UsbOhciWren(p: UsbOhciParameter, dmaOutstanding: Int, frontCd: ClockDomain,
    backCd: ClockDomain, phySim: Boolean = false) extends Component {
  assert(p.dataWidth == 32, "Wren's DMA port is 32 bits")
  assert(dmaOutstanding >= 1)

  // The OHCI's register port: 4 KiB, single 32-bit beats (as UsbOhciWishbone's).
  val ctrlParameter = BmbParameter(
    addressWidth = UsbOhci.ctrlAddressWidth,
    dataWidth = 32,
    sourceWidth = 0,
    contextWidth = 0,
    lengthWidth = 2
  )

  val io = new Bundle {
    // In the ctrl clock domain.
    val dma = master(WrenBus(32))
    val ctrl = slave(WrenBus(UsbOhci.ctrlAddressWidth))
    val interrupt = out Bool()
    // In the PHY clock domain.
    val usb = Vec(master(UsbPhyFsNativeIo()), p.portCount)
    // In the PHY clock domain: power is the port power switch, overcurrent must be synchronised
    // to the PHY clock outside.
    val management = Vec(master(UsbHostManagementIo()), p.portCount)
  }

  val front = frontCd on new Area {
    val ohci = UsbOhci(p, ctrlParameter)
    ohci.io.interrupt <> io.interrupt

    // Control: one BMB access per request. The register file answers in order and is always
    // allowed to (rsp.ready is held high), so a response is never refused.
    val ctrl = new Area {
      val cmd = ohci.io.ctrl.cmd
      cmd.valid := io.ctrl.req
      io.ctrl.gnt := cmd.ready
      cmd.last := True
      cmd.opcode := io.ctrl.we ? B(Bmb.Cmd.Opcode.WRITE, 1 bits) | B(Bmb.Cmd.Opcode.READ, 1 bits)
      cmd.address := io.ctrl.addr(UsbOhci.ctrlAddressWidth - 1 downto 2) @@ U"00"
      cmd.length := 3
      cmd.data := io.ctrl.wdata
      cmd.mask := io.ctrl.we ? io.ctrl.be | B"1111"
      val rsp = ohci.io.ctrl.rsp
      rsp.ready := True
      io.ctrl.rvalid := rsp.valid
      io.ctrl.rdata := rsp.data
      io.ctrl.err := rsp.isError
    }

    // DMA: the OHCI's bursts as single 32-bit beats. BmbUnburstify tags each beat with a context
    // (which beats of a write burst answer, and the burst's last beat) that its responses must
    // carry back; a FIFO holds it per access in flight, which also bounds them to dmaOutstanding.
    // UsbOhci accepts every DMA response at once (rsp.ready is always high), so the responses
    // need no buffer.
    val dma = new Area {
      val unburstify = BmbUnburstify(UsbOhci.dmaParameter(p))
      unburstify.io.input <> ohci.io.dma
      val bmb = unburstify.io.output
      // latency 1: a context pushed with a grant can be popped by a response in the next cycle.
      val contexts = StreamFifo(Bits(bmb.p.access.contextWidth bits), dmaOutstanding, latency = 1)

      val fire = bmb.cmd.valid && io.dma.gnt && contexts.io.push.ready
      io.dma.req := bmb.cmd.valid && contexts.io.push.ready
      bmb.cmd.ready := io.dma.gnt && contexts.io.push.ready
      contexts.io.push.valid := fire
      contexts.io.push.payload := bmb.cmd.context
      io.dma.we := bmb.cmd.isWrite
      io.dma.addr := bmb.cmd.address(31 downto 2) @@ U"00"
      io.dma.wdata := bmb.cmd.data
      io.dma.be := bmb.cmd.isWrite ? bmb.cmd.mask | B"1111"

      bmb.rsp.valid := io.dma.rvalid
      bmb.rsp.last := True
      bmb.rsp.data := io.dma.rdata
      bmb.rsp.context := contexts.io.pop.payload
      bmb.rsp.setSuccess()
      when(io.dma.err) { bmb.rsp.setError() }
      contexts.io.pop.ready := io.dma.rvalid
      // Simulation only (kept out of gen-wren/): a response with no access in flight breaks the
      // port's contract, and UsbOhci must take every response.
      if (phySim) {
        assert(!(io.dma.rvalid && !contexts.io.pop.valid), "DMA response with no access in flight")
        assert(!(bmb.rsp.valid && !bmb.rsp.ready), "UsbOhci refused a DMA response")
      }
    }

    // UsbOhciMocha's two root-hub fixes (see its comments; keep the two in step): the port's
    // reset, resume, suspend and power bits get a hardware reset value, and "connected" clears
    // while the port is off.
    ohci.rework {
      for (port <- ohci.reg.hcRhPortStatus) {
        Seq(port.reset, port.resume, port.suspend, port.PPS).foreach(_.init(False))
        port.connected clearWhen (!port.PPS || ohci.io.phy.usbReset)
      }
    }
  }

  val back = backCd on new Area {
    val phy = UsbLsFsPhy(p.portCount, sim = phySim)
    phy.io.management <> io.management
    val native = phy.io.usb.map(_.toNativeIo())
    val buffer = native.map(_.bufferized())
    io.usb <> Vec(buffer)
  }

  val cc = CtrlCc(p.portCount, frontCd, backCd)
  cc.input <> front.ohci.io.phy
  cc.output <> back.phy.io.ctrl
}
