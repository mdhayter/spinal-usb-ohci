// Copyright (c) 2016 Spinal HDL contributors
// Copyright Mark Hayter.
// SPDX-License-Identifier: MIT

// Testbench for UsbOhciMocha and UsbOhciWren (top "mocha" or "wren"): a wrapper that turns the
// D+/D- pins back into the PHY interface SpinalHDL's USB device models drive, a memory for the DMA
// port and a driver for the control port (AXI for Mocha, req/gnt/rvalid for Wren), and the
// descriptor helpers. TesterUtils and UsbDeviceScoreboard are copied and
// modified from tester/src/test/scala/spinal/tester/scalatest/SpinalSimUsbHostTesterUtils.scala
// in SpinalHDL v1.15.0 (BMB replaced by AXI or Wren's port, port power switched on, the tests' clocks).

package usbohci

import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.bus.amba4.axi._
import spinal.lib.com.usb.ohci._
import spinal.lib.com.usb.phy._
import spinal.lib.com.usb.sim.{UsbDeviceAgent, UsbDeviceAgentListener, UsbLsFsPhyAbstractIoAgent}
import spinal.lib.sim._

import scala.collection.mutable
import scala.collection.Seq
import scala.util.Random

import mocha.UsbOhciMocha
import wren.{UsbOhciWren, WrenBus}

// lineDelay: extra PHY-clock cycles on each direction of D+/D-, standing in for the ULPI bridge
// and the TUSB1210 between the controller and the cable.
// blankEcho: the receive lines read idle (FS J) while the controller transmits and for
// 2 * lineDelay + 4 cycles after, so the controller doesn't hear the delayed echo of its own
// packet (a serial-mode PHY's receivers see the line while it transmits).
case class UsbOhciTb(p: UsbOhciParameter, ctrlIdWidth: Int, phyFrequency: Int,
    lineDelay: Int, blankEcho: Boolean = false, top: String = "mocha") extends Component {
  val resetConfig = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW)
  val ctrlCd = ClockDomain.external("ctrl", config = resetConfig)
  val phyCd = ClockDomain.external("phy", config = resetConfig,
    frequency = FixedFrequency(phyFrequency Hz))

  // The design under test and its parts the tests look at, for either top.
  val (dut, ohci, phy, dutUsb, dutManagement, dutInterrupt, dutCtrl, dutDma) = top match {
    case "mocha" =>
      val d = UsbOhciMocha(p, ctrlIdWidth, ctrlCd, phyCd, phySim = true)
      (d, d.front.ohci, d.back.phy, d.io.usb, d.io.management, d.io.interrupt, d.io.ctrl: Data, d.io.dma: Data)
    case "wren" =>
      val d = UsbOhciWren(p, 2, ctrlCd, phyCd, phySim = true)
      (d, d.front.ohci, d.back.phy, d.io.usb, d.io.management, d.io.interrupt, d.io.ctrl: Data, d.io.dma: Data)
  }
  ohci.reg.hcFmNumber.FN.simPublic()
  phy.ports.foreach(_.fsm.stateReg.simPublic())
  // Signals the --trace option prints on every change (port 0).
  val watched: Seq[(String, Bool)] = {
    val o = ohci
    val ps = o.reg.hcRhPortStatus(0)
    val phyPort = phy.io.ctrl.ports(0)
    Seq(
      "ohci.reset" -> ps.reset, "ohci.connected" -> ps.connected, "ohci.PPS" -> ps.PPS,
      "ohci.port.reset.valid" -> o.io.phy.ports(0).reset.valid,
      "ohci.port.reset.ready" -> o.io.phy.ports(0).reset.ready,
      "ohci.port.connect" -> o.io.phy.ports(0).connect,
      "phy.reset.valid" -> phyPort.reset.valid, "phy.reset.ready" -> phyPort.reset.ready,
      "phy.connect" -> phyPort.connect, "phy.power" -> phyPort.power,
      "phy.usbReset" -> phy.io.ctrl.usbReset
    )
  }
  watched.foreach(_._2.simPublic())

  val dma = dutDma.toIo
  val ctrl = dutCtrl.toIo
  val irq = dutInterrupt.toIo
  val management = dutManagement.toIo
  val usb = Vec(master(UsbLsFsPhyAbstractIo()), p.portCount)
  val txEnableMismatch = out(Bool())

  val lines = phyCd on new Area {
    def d(b: Bool) = Delay(b, lineDelay, init = False)
    for ((a, n) <- usb.zip(dutUsb)) {
      a.tx.enable := d(n.dp.writeEnable)
      a.tx.data := d(n.dp.write)
      a.tx.se0 := d(!n.dp.write && !n.dm.write)
      val txRecent = if (blankEcho) History(n.dp.writeEnable, 2 * lineDelay + 5).orR else False
      n.dp.read := txRecent | d(a.rx.dp)
      n.dm.read := !txRecent & d(a.rx.dm)
    }
  }
  txEnableMismatch := dutUsb.map(n => n.dp.writeEnable =/= n.dm.writeEnable).orR

  def fsRatio = phy.fsRatio
}

// AXI4 memory on the DMA port, backed by the SparseMemory the descriptor helpers use. Random
// ready and response delays. Checks: INCR bursts, at most the bus width, no 4 KB crossing (AXI),
// WLAST on the last beat, and writes only to memory the test allocated.
// What the tests need of the DMA memory and the control driver, whichever bus the top has.
trait DmaMemory {
  def memory: SparseMemory
  def beatsRead: Long
  def beatsWritten: Long
}
trait CtrlDriver {
  def read(addr: BigInt): BigInt
  def write(data: BigInt, addr: BigInt): Unit
}

class AxiDmaMemory(axi: Axi4, cd: ClockDomain, malloc: MemoryRegionAllocator) extends DmaMemory {
  val memory = SparseMemory()
  val bytes = axi.config.bytePerWord
  var beatsRead, beatsWritten = 0L

  def beats(addr: Long, len: Int, size: Int, kind: String): Seq[Long] = {
    val n = 1 << size
    assert(size <= log2Up(bytes), f"$kind: size $size wider than the bus")
    val burst = (if (kind == "ar") axi.ar.burst else axi.aw.burst).toInt
    assert(burst == 1, f"$kind: burst type $burst, not INCR")
    val base = addr & ~(n - 1).toLong
    val last = base + len.toLong * n + n - 1
    assert((addr >> 12) == (last >> 12), f"$kind: burst $addr%x len $len size $size crosses 4 KB")
    (0 to len).map(i => if (i == 0) addr else base + i.toLong * n)
  }

  StreamReadyRandomizer(axi.ar, cd)
  StreamReadyRandomizer(axi.aw, cd)
  StreamReadyRandomizer(axi.w, cd)
  val (rDriver, rQueue) = StreamDriver.queue(axi.r, cd)
  val (bDriver, bQueue) = StreamDriver.queue(axi.b, cd)

  StreamMonitor(axi.ar, cd) { ar =>
    val addrs = beats(ar.addr.toLong, ar.len.toInt, ar.size.toInt, "ar")
    for ((a, i) <- addrs.zipWithIndex) {
      val word = a & ~(bytes - 1).toLong
      var data = BigInt(0)
      for (j <- 0 until bytes) data |= BigInt(memory.read(word + j) & 0xFF) << (8 * j)
      val isLast = i == addrs.size - 1
      rQueue.enqueue { r =>
        r.data #= data
        r.resp #= 0
        r.last #= isLast
      }
      beatsRead += 1
    }
  }

  val awQueue = mutable.Queue[Seq[Long]]()
  val wQueue = mutable.Queue[(BigInt, BigInt, Boolean)]()
  StreamMonitor(axi.aw, cd) { aw =>
    awQueue.enqueue(beats(aw.addr.toLong, aw.len.toInt, aw.size.toInt, "aw"))
    drain()
  }
  StreamMonitor(axi.w, cd) { w =>
    wQueue.enqueue((w.data.toBigInt, w.strb.toBigInt, w.last.toBoolean))
    drain()
  }
  def drain(): Unit = {
    while (awQueue.nonEmpty && wQueue.size >= awQueue.head.size) {
      val addrs = awQueue.dequeue()
      for ((a, i) <- addrs.zipWithIndex) {
        val (data, strb, last) = wQueue.dequeue()
        assert(last == (i == addrs.size - 1), f"w: WLAST $last on beat $i of ${addrs.size}")
        val word = a & ~(bytes - 1).toLong
        for (j <- 0 until bytes if strb.testBit(j)) {
          assert(malloc.isAllocated(word + j), f"w: address ${word + j}%x wasn't allocated")
          memory.write(word + j, ((data >> (8 * j)) & 0xFF).toByte)
        }
        beatsWritten += 1
      }
      bQueue.enqueue(_.resp #= 0)
    }
  }
}

// AXI4 driver for the control port: single 32-bit beats with a random ID, which the response
// must echo. Reads and writes can be in flight together (separate channels); each kind is one at
// a time, which the test's threads share.
class AxiCtrlDriver(axi: Axi4, cd: ClockDomain) extends CtrlDriver {
  private def idle(ax: Axi4Ax): Unit = {
    ax.flatten.foreach {
      case b: Bool => b #= false
      case b: BitVector => b #= 0
      case _ =>
    }
  }
  axi.ar.valid #= false
  axi.aw.valid #= false
  axi.w.valid #= false
  axi.r.ready #= true
  axi.b.ready #= true
  idle(axi.ar.payload)
  idle(axi.aw.payload)
  private val idMax = 1 << axi.config.idWidth
  private var readBusy, writeBusy = false

  private def address(ax: Axi4Ax, addr: BigInt, id: Int): Unit = {
    ax.addr #= addr
    ax.id #= id
    ax.len #= 0
    ax.size #= 2
    ax.burst #= 1
  }

  def read(addr: BigInt): BigInt = {
    while (readBusy) cd.waitSampling()
    readBusy = true
    val id = simRandom.nextInt(idMax)
    address(axi.ar.payload, addr, id)
    axi.ar.valid #= true
    cd.waitSamplingWhere(axi.ar.ready.toBoolean)
    axi.ar.valid #= false
    cd.waitSamplingWhere(axi.r.valid.toBoolean)
    assert(axi.r.id.toInt == id, f"ctrl read $addr%x: id ${axi.r.id.toInt} for $id")
    assert(axi.r.resp.toInt == 0, f"ctrl read $addr%x: resp ${axi.r.resp.toInt}")
    assert(axi.r.last.toBoolean)
    val data = axi.r.data.toBigInt
    readBusy = false
    data
  }

  def write(data: BigInt, addr: BigInt): Unit = {
    while (writeBusy) cd.waitSampling()
    writeBusy = true
    val id = simRandom.nextInt(idMax)
    address(axi.aw.payload, addr, id)
    axi.w.data #= data & 0xFFFFFFFFL
    axi.w.strb #= 0xF
    axi.w.last #= true
    axi.aw.valid #= true
    axi.w.valid #= true
    var awDone, wDone = false
    while (!(awDone && wDone)) {
      cd.waitSampling()
      if (axi.aw.valid.toBoolean && axi.aw.ready.toBoolean) { awDone = true; axi.aw.valid #= false }
      if (axi.w.valid.toBoolean && axi.w.ready.toBoolean) { wDone = true; axi.w.valid #= false }
    }
    cd.waitSamplingWhere(axi.b.valid.toBoolean)
    assert(axi.b.id.toInt == id, f"ctrl write $addr%x: id ${axi.b.id.toInt} for $id")
    assert(axi.b.resp.toInt == 0, f"ctrl write $addr%x: resp ${axi.b.resp.toInt}")
    writeBusy = false
  }
}

// Wren's DMA port (WrenBus, the controller is the master): a memory backed by the SparseMemory
// the descriptor helpers use. Grants at random; each access answers once, in order, at least one
// cycle after its grant and after a random delay, as tlul_adapter_host does. Checks: writes only
// to memory the test allocated, word-aligned addresses.
class WrenDmaMemory(bus: WrenBus, cd: ClockDomain, malloc: MemoryRegionAllocator) extends DmaMemory {
  val memory = SparseMemory()
  var beatsRead, beatsWritten = 0L
  private var cycle = 0L
  private val pending = mutable.Queue[(Long, BigInt)]() // (cycle it may answer, rdata)

  bus.gnt #= false
  bus.rvalid #= false
  bus.rdata #= 0
  bus.err #= false
  cd.onSamplings {
    cycle += 1
    if (bus.req.toBoolean && bus.gnt.toBoolean) {
      val addr = bus.addr.toLong
      assert((addr & 3) == 0, f"dma: address $addr%x not word-aligned")
      var data = BigInt(0)
      if (bus.we.toBoolean) {
        val wdata = bus.wdata.toBigInt
        val be = bus.be.toInt
        for (j <- 0 until 4 if ((be >> j) & 1) != 0) {
          assert(malloc.isAllocated(addr + j), f"dma: write to ${addr + j}%x, which wasn't allocated")
          memory.write(addr + j, ((wdata >> (8 * j)) & 0xFF).toByte)
        }
        beatsWritten += 1
      } else {
        for (j <- 0 until 4) data |= BigInt(memory.read(addr + j) & 0xFF) << (8 * j)
        beatsRead += 1
      }
      pending.enqueue((cycle + Random.nextInt(4), data))
    }
    bus.gnt #= Random.nextInt(4) != 0
    if (pending.nonEmpty && pending.head._1 <= cycle && Random.nextInt(4) != 0) {
      val (_, data) = pending.dequeue()
      bus.rvalid #= true
      bus.rdata #= data
    } else {
      bus.rvalid #= false
      bus.rdata #= BigInt(Random.nextInt()) & 0xFFFFFFFFL
    }
  }
}

// Driver for Wren's control port (WrenBus, the testbench is the master): single 32-bit accesses,
// one at a time, which the test's threads share.
class WrenCtrlDriver(bus: WrenBus, cd: ClockDomain) extends CtrlDriver {
  bus.req #= false
  bus.we #= false
  bus.addr #= 0
  bus.wdata #= 0
  bus.be #= 0
  private var busy = false

  private def access(we: Boolean, data: BigInt, addr: BigInt): BigInt = {
    while (busy) cd.waitSampling()
    busy = true
    bus.req #= true
    bus.we #= we
    bus.addr #= addr
    bus.wdata #= data & 0xFFFFFFFFL
    bus.be #= 0xF
    cd.waitSamplingWhere(bus.gnt.toBoolean)
    bus.req #= false
    cd.waitSamplingWhere(bus.rvalid.toBoolean)
    assert(!bus.err.toBoolean, f"ctrl ${if (we) "write" else "read"} $addr%x: error")
    val rdata = bus.rdata.toBigInt
    busy = false
    rdata
  }
  def read(addr: BigInt): BigInt = access(we = false, 0, addr)
  def write(data: BigInt, addr: BigInt): Unit = access(we = true, data, addr)
}

class TesterUtils(dut: UsbOhciTb, lowSpeedPorts: Boolean = false) {
  val p = dut.p
  val hcControl = 0x04
  val hcCommand = 0x08
  val hcHCCA = 0x18
  val hcPeriodicStart = 0x40
  val hcFmInterval = 0x34
  val hcControlHeadED = 0x20
  val hcBulkHeadED = 0x28
  val hcFmNumber = 0x3C
  val hcRhDescriptorA = 0x48
  val hcRhStatus = 0x50
  def hcRhPortStatus(portId: Int) = 0x54 + portId * 4

  val USB_OPERATIONAL = 2 << 6
  val BLE = 1 << 5
  val BLF = 1 << 2
  val CLF = 1 << 1
  val CLE = 1 << 4
  val IE = 1 << 3
  val PLE = 1 << 2

  val TOCKEN_SETUP = 13
  val TOCKEN_IN = 9
  val TOCKEN_OUT = 1
  val DATA0 = 3
  val DATA1 = 11
  val HANDSHAKE_ACK = 2
  val HANDSHAKE_NACK = 10
  val HANDSHAKE_STALL = 14

  val malloc = MemoryRegionAllocator(0, 1 << 30)

  def HCCA(malloc: MemoryRegionAllocator): HCCA = HCCA(malloc.allocateAligned(0x100).base.toInt)

  case class HCCA(address: Int) {
    var interrupts = Array.fill(32)(0)
    var frameNumber = 0
    var doneHead = 0

    def save(m: SparseMemory): Unit = {
      for (i <- 0 until 32) m.write(address + i * 4, interrupts(i))
      m.write(address + 0x80, frameNumber)
      m.write(address + 0x84, doneHead)
    }
  }

  def ED(malloc: MemoryRegionAllocator): ED = ED(malloc.allocateAligned(0x10).base.toInt)

  case class ED(address: Int) {
    var FA, EN, D, MPS, tailP, headP, nextED = 0
    var C, H, F, K, S = false

    def save(m: SparseMemory): Unit = {
      m.write(address + 0x00, (FA << 0) | (EN << 7) | (D << 11) | (S.toInt << 13) | (K.toInt << 14) | (F.toInt << 15) | (MPS << 16))
      m.write(address + 0x04, tailP)
      m.write(address + 0x08, headP | (C.toInt << 1) | (H.toInt << 0))
      m.write(address + 0x0C, nextED)
    }

    def load(m: SparseMemory): this.type = {
      val w0 = m.readInt(address + 0x00)
      val w2 = m.readInt(address + 0x08)
      FA = (w0 >> 0) & 0x7F
      EN = (w0 >> 7) & 0xF
      D = (w0 >> 11) & 0x3
      S = ((w0 >> 13) & 0x1) != 0
      K = ((w0 >> 14) & 0x1) != 0
      F = ((w0 >> 15) & 0x1) != 0
      MPS = (w0 >> 16) & 0x7FF
      tailP = m.readInt(address + 0x04)
      headP = w2 & ~0xF
      C = ((w2 >> 1) & 0x1) != 0
      H = ((w2 >> 0) & 0x1) != 0
      nextED = m.readInt(address + 0x0C)
      this
    }
  }

  def TD(malloc: MemoryRegionAllocator): TD = TD(malloc.allocateAligned(0x10).base.toInt)

  // OHCI 4.3 Transfer Descriptor
  case class TD(address: Int) {
    var CC, EC, T, DI, DP, currentBuffer, nextTD, bufferEnd = 0
    var R = false

    def save(m: SparseMemory): Unit = {
      m.write(address + 0x00, (CC << 28) | (EC << 26) | (T << 24) | (DI << 21) | (DP << 19) | (R.toInt << 18))
      m.write(address + 0x04, currentBuffer)
      m.write(address + 0x08, nextTD)
      m.write(address + 0x0C, bufferEnd)
    }
    def load(m: SparseMemory): this.type = {
      val flags = m.readInt(address + 0x00)
      R = ((flags >> 18) & 0x1) != 0
      DP = (flags >> 19) & 0x3
      DI = (flags >> 21) & 0x7
      T = (flags >> 24) & 0x3
      EC = (flags >> 26) & 0x3
      CC = (flags >> 28) & 0xF
      currentBuffer = m.readInt(address + 0x04)
      nextTD = m.readInt(address + 0x08)
      bufferEnd = m.readInt(address + 0x0C)
      this
    }
  }

  def TDI(malloc: MemoryRegionAllocator): TDI = TDI(malloc.allocateAligned(0x20).base.toInt)

  case class TDI(address: Int) {
    var CC, FC, DI, SF, currentBuffer, nextTD, bufferEnd = 0
    val offsets = Array.fill(8)(0)

    def save(m: SparseMemory): Unit = {
      m.write(address + 0x00, (CC << 28) | (FC << 24) | (DI << 21) | (SF << 0))
      m.write(address + 0x04, currentBuffer)
      m.write(address + 0x08, nextTD)
      m.write(address + 0x0C, bufferEnd)
      for (i <- 0 until 8 by 2) m.write(address + 0x10 + i * 2, offsets(i) | (offsets(i + 1) << 16))
    }

    def load(m: SparseMemory): this.type = {
      val flags = m.readInt(address + 0x00)
      SF = (flags >> 0) & 0xFFFF
      DI = (flags >> 21) & 0x7
      FC = (flags >> 24) & 0x7
      CC = (flags >> 28) & 0xF
      currentBuffer = m.readInt(address + 0x04)
      nextTD = m.readInt(address + 0x08)
      bufferEnd = m.readInt(address + 0x0C)
      for (i <- 0 until 8) offsets(i) = m.readInt(address + 0x10 + i * 2) & 0xFFFF
      this
    }
  }

  def getCurrentConnectStatus(portId: Int) = (ctrl.read(hcRhPortStatus(portId)) & 1) != 0
  def waitConnected(portId: Int) = while (!getCurrentConnectStatus(portId)) { dut.ctrlCd.waitSampling(simRandom.nextInt(10)) }
  def setPortReset(portId: Int) = ctrl.write(1 << 4, hcRhPortStatus(portId))
  def waitPortReset(portId: Int) = while ((ctrl.read(hcRhPortStatus(portId)) & (1 << 4)) != 0) { dut.ctrlCd.waitSampling(simRandom.nextInt(10)) }
  def setBulkListFilled() = ctrl.write(BLF, hcCommand)
  def setControlListFilled() = ctrl.write(CLF, hcCommand)
  def setGlobalPower() = ctrl.write(1 << 16, hcRhStatus)
  def clearGlobalPower() = ctrl.write(1 << 0, hcRhStatus)
  def portPowered(portId: Int) = (ctrl.read(hcRhPortStatus(portId)) & (1 << 8)) != 0

  dut.management.foreach(_.overcurrent #= false)
  val portAgents = dut.usb.map(new UsbLsFsPhyAbstractIoAgent(_, dut.phyCd, dut.fsRatio))
  val devices = for (i <- 0 until p.portCount) yield new UsbDeviceAgent(portAgents(i))
  val scoreboards = for (i <- 0 until p.portCount) yield new UsbDeviceScoreboard(devices(i))
  def portLowSpeed(portId: Int) = lowSpeedPorts && portId % 2 == 1

  // 50 MHz bus clock (Mocha's and Wren's); the PHY clock is the TUSB1210's 60 MHz ULPI_CLK by
  // default, or the tests' --phy-frequency (48 MHz for a board without a ULPI PHY). Neither is a
  // multiple of the bus clock, so the clock crossings see every phase.
  dut.ctrlCd.forkStimulus(20000)
  dut.phyCd.forkStimulus(scala.math.round(1e12 / dut.phyFrequency))
  val memory: DmaMemory = dut.dma match {
    case axi: Axi4 => new AxiDmaMemory(axi, dut.ctrlCd, malloc)
    case bus: WrenBus => new WrenDmaMemory(bus, dut.ctrlCd, malloc)
  }
  def ram = memory.memory

  val ctrl: CtrlDriver = dut.ctrl match {
    case axi: Axi4 => new AxiCtrlDriver(axi, dut.ctrlCd)
    case bus: WrenBus => new WrenCtrlDriver(bus, dut.ctrlCd)
  }
  dut.ctrlCd.onSamplings {
    assert(!dut.txEnableMismatch.toBoolean, "D+ and D- output enables differ")
  }
  dut.ctrlCd.waitSampling(10)

  // Print every change of dut.watched (debug).
  def traceWatched(): Unit = {
    val last = Array.fill(dut.watched.size)(2)
    def watch(): Unit = for (((n, b), i) <- dut.watched.zipWithIndex) {
      val v = if (b.toBoolean) 1 else 0
      if (v != last(i)) { println(f"${simTime() / 1e6}%.3f us $n = $v"); last(i) = v }
    }
    var lastFsm, lastLine = ""
    def watchPhy(): Unit = {
      val f = dut.phy.ports.toList(0).fsm.stateReg.toEnum.toString
      if (f != lastFsm) { println(f"${simTime() / 1e6}%.3f us phy.fsm = $f"); lastFsm = f }
      val a = dut.usb(0)
      val l = s"tx ${a.tx.enable.toBoolean.toInt}/${a.tx.se0.toBoolean.toInt} rx ${a.rx.dp.toBoolean.toInt}${a.rx.dm.toBoolean.toInt}"
      if (l != lastLine) { println(f"${simTime() / 1e6}%.3f us line $l"); lastLine = l }
    }
    dut.ctrlCd.onSamplings(watch())
    dut.phyCd.onSamplings { watch(); watchPhy() }
  }

  val slowDownFactor = 1.35 // used to ensure the testbench can run a few isochronous transactions
  val interval = 12000 * slowDownFactor toInt
  val intervalWithOverhead = (((interval - 210) * 6) / 7)
  ctrl.write((interval - 1) | intervalWithOverhead << 16, hcFmInterval)
  ctrl.write(interval * 9 / 10, hcPeriodicStart)
}

case class TockenKey(addr: Int, endp: Int)
case class DataPacket(pid: Int, data: Seq[Int])

class UsbDeviceScoreboard(io: UsbDeviceAgent) extends UsbDeviceAgentListener {
  override def reset() = {}

  case class SetupEntry(tockenPid: Int, packet: DataPacket, onCompletion: () => Unit)
  val setupOutRef = mutable.LinkedHashMap[TockenKey, mutable.Queue[SetupEntry]]()
  override def hcToUsb(addr: Int, endp: Int, tockenPid: Int, dataPid: Int, data: Seq[Int]): Unit = {
    val key = TockenKey(addr, endp)
    val packet = DataPacket(dataPid, data)
    val ed = setupOutRef.get(key).get
    val entry = ed.dequeue()
    assert(tockenPid == entry.tockenPid)
    assert(packet == entry.packet, s"\n- got $packet\n- exp ${entry.packet}")
    entry.onCompletion()
  }

  case class InEntry(onCompletion: () => Boolean)
  val inRef = mutable.LinkedHashMap[TockenKey, mutable.Queue[InEntry]]()
  override def usbToHc(addr: Int, endp: Int): Boolean = {
    val key = TockenKey(addr, endp)
    val ed = inRef.get(key).get
    val entry = ed.dequeue()
    entry.onCompletion()
  }

  def pushSetup(key: TockenKey, data: DataPacket)(onCompletion: => Unit) = setupOutRef.getOrElseUpdate(key, mutable.Queue[SetupEntry]()).enqueue(SetupEntry(UsbPid.SETUP, data, () => onCompletion))
  def pushOut(key: TockenKey, data: DataPacket)(onCompletion: => Unit) = setupOutRef.getOrElseUpdate(key, mutable.Queue[SetupEntry]()).enqueue(SetupEntry(UsbPid.OUT, data, () => onCompletion))
  def pushIn(key: TockenKey)(onCompletion: => Boolean) = inRef.getOrElseUpdate(key, mutable.Queue[InEntry]()).enqueue(InEntry(() => onCompletion))

  io.listener = this

  def assertEmpty = {
    assert(setupOutRef.valuesIterator.forall(_.isEmpty))
    assert(inRef.valuesIterator.forall(_.isEmpty))
  }
}
