// Copyright Mark Hayter.
// SPDX-License-Identifier: MIT

// Directed test of the controllers' root-hub port power and overcurrent (UsbOhciMocha or
// UsbOhciWren, by --top), the two signals both bring out (management.power, to the TUSB1210's CPEN
// on the Genesys 2; management.overcurrent, from VBUSOC and the bridge's VBUS fault there). SpinalHDL's own test runs with power switching and overcurrent protection
// off, so this is the only test of them.
//
//   sbt "Test/runMain usbohci.UsbOhciPowerSim [--top mocha|wren] [--phy-frequency HZ] [--seed N] [--wave]"

package usbohci

import spinal.core._
import spinal.core.sim._

object UsbOhciPowerSim extends App {
  var seed = 1
  var wave = false
  var trace = false
  var top = "mocha"
  var phyFrequency = 60000000
  assert(new scopt.OptionParser[Unit]("UsbOhciPowerSim") {
    opt[Int]("seed") action { (v, c) => seed = v }
    opt[Unit]("wave") action { (v, c) => wave = true }
    opt[Unit]("trace") action { (v, c) => trace = true }
    opt[String]("top") action { (v, c) => top = v } text("mocha (default) or wren")
    opt[Int]("phy-frequency") action { (v, c) => phyFrequency = v } text("PHY clock in Hz (default 60000000)")
  }.parse(args, ()).isDefined)

  val param = top match {
    case "mocha" => mocha.UsbOhciMocha.parameter(1, 64)
    case "wren" => wren.UsbOhciWren.parameter(1)
  }
  // -Wno-fatal: newer Verilators (5.054, not 5.048) warn UNOPTPUBLIC on the signals simPublic()
  // marks /*verilator public*/, a speed warning only; SpinalSim passes no -Wno-fatal, so it would
  // stop the build.
  var simConfig = SimConfig.workspacePath("build/sim").withConfig(SpinalConfig())
    .addSimulatorFlag("-Wno-fatal")
  if (wave) simConfig = simConfig.withFstWave
  simConfig.compile(UsbOhciTb(param, 6, phyFrequency, 0, top = top)).doSim(seed = seed) { dut =>
    val utils = new TesterUtils(dut)
    import utils._
    if (trace) traceWatched()

    val HcInterruptStatus = 0x0C
    val HcInterruptEnable = 0x10
    val RHSC = 1 << 6
    val MIE = 1 << 31
    // HcRhPortStatus bits
    val CCS = 1 << 0
    val PES = 1 << 1
    val POCI = 1 << 3
    val PRS = 1 << 4
    val PPS = 1 << 8
    val CSC = 1 << 16
    val PESC = 1 << 17
    val OCIC = 1 << 19
    val PRSC = 1 << 20
    // HcRhStatus bits
    val OCI = 1 << 1

    def port = ctrl.read(hcRhPortStatus(0)).toInt
    def rh = ctrl.read(hcRhStatus).toInt
    def power = dut.management(0).power.toBoolean
    def check(what: String)(cond: => Boolean): Unit = {
      assert(cond, what)
      println(s"ok: $what")
    }
    // Wait up to `cycles` bus clocks for cond.
    def within(what: String, cycles: Int)(cond: => Boolean): Unit = {
      var n = 0
      while (!cond) {
        assert(n < cycles, s"$what: not within $cycles cycles")
        dut.ctrlCd.waitSampling(); n += 1
      }
      println(s"ok: $what (after $n cycles)")
    }
    def mask(v: Int, m: Int) = (v & m) == m
    def none(v: Int, m: Int) = (v & m) == 0

    val descA = ctrl.read(hcRhDescriptorA).toInt
    check(f"HcRhDescriptorA = $descA%08x: NDP 1, NPS 0, PSM 0, OCPM 0, NOCP 0, POTPGT 10") {
      (descA & 0xFF) == 1 && none(descA, (1 << 8) | (1 << 9) | (1 << 11) | (1 << 12)) &&
        (descA >>> 24) == 10
    }
    check("after reset: port unpowered, PHY power off") { none(port, PPS) && !power }

    ctrl.write(MIE | RHSC, HcInterruptEnable)
    // The root hub drives every port to reset while HcControl.HCFS is UsbReset (OHCI 7.1.2), so
    // go to UsbOperational first, with no lists enabled.
    // ... with an HCCA, which the controller writes each frame (frame number at +0x80).
    val hcca = HCCA(malloc)
    hcca.save(ram)
    ctrl.write(hcca.address, hcHCCA)
    ctrl.write(USB_OPERATIONAL, hcControl)
    dut.ctrlCd.waitSampling(20)
    // The unpowered PHY drives SE0, which the device model takes as a bus reset; this test also
    // power-cycles the port, so let the model accept more than one.
    devices(0).allowSporadicReset = true
    val connect = fork { devices(0).connect(lowSpeed = false) }
    dut.ctrlCd.waitSampling(60000) // 1.2 ms in 50 MHz cycles: > 500 us debounce
    check("device attached to an unpowered port: no connect status") { none(port, CCS | CSC) }

    setGlobalPower()
    within("set global power: PPS", 10)(mask(port, PPS))
    within("set global power: PHY power on (crossing to the PHY clock)", 20)(power)
    within("connect seen after power and debounce: CCS and CSC", 100000)(mask(port, CCS | CSC))
    check("CSC raises RHSC and the interrupt") {
      mask(ctrl.read(HcInterruptStatus).toInt, RHSC) && dut.irq.toBoolean
    }
    ctrl.write(CSC, hcRhPortStatus(0))
    ctrl.write(RHSC, HcInterruptStatus)
    check("CSC and RHSC clear") { none(port, CSC) && !dut.irq.toBoolean }
    connect.join()

    setPortReset(0)
    within("port reset completes: PES and PRSC", 400000)(mask(port, PES | PRSC) && none(port, PRS))
    ctrl.write(PRSC, hcRhPortStatus(0))

    // Overcurrent on the port (VBUSOC). Ganged power switching (PSM = 0): the controller removes
    // power only for the global overcurrent (HcRhStatus OCI), which the PHY ties low, so a port
    // overcurrent disables the port and reports, and power stays on until software removes it.
    dut.management(0).overcurrent #= true
    within("overcurrent: POCI and OCIC", 20)(mask(port, POCI | OCIC))
    check("overcurrent: port disabled (PES clear, PESC set)") { val v = port; none(v, PES) && mask(v, PESC) }
    check("overcurrent: RHSC interrupt") { mask(ctrl.read(HcInterruptStatus).toInt, RHSC) }
    check("overcurrent: HcRhStatus OCI stays clear (the PHY ties the global overcurrent low)") { none(rh, OCI) }
    dut.ctrlCd.waitSampling(1000)
    check("overcurrent: PPS and PHY power stay on (no hardware power-off when ganged)") { mask(port, PPS) && power }

    dut.management(0).overcurrent #= false
    within("overcurrent removed: POCI clears", 20)(none(port, POCI))
    ctrl.write(OCIC | PESC, hcRhPortStatus(0))
    check("OCIC and PESC clear") { none(port, OCIC | PESC) }

    clearGlobalPower()
    within("clear global power: PPS clear", 10)(none(port, PPS))
    within("clear global power: PHY power off", 20)(!power)
    check("unpowered: no connect status, port disabled") { none(port, CCS | PES) }

    setGlobalPower()
    within("power again: PHY power on", 30)(power)
    check("power again: connect not reported before the PHY's debounce") { none(port, CCS) }
    within("device seen again after debounce", 100000)(mask(port, CCS | CSC))
    // Unplug while the port is unpowered (an unpowered PHY can't see it), then power on.
    // Report what the controller shows; OHCI expects no connect status without a device.
    ctrl.write(CSC, hcRhPortStatus(0))
    clearGlobalPower()
    within("power off again", 30)(!power)
    portAgents(0).connected = false
    devices(0).connected = false
    dut.ctrlCd.waitSampling(1000)
    setGlobalPower()
    within("power on with no device", 30)(power)
    dut.ctrlCd.waitSampling(60000) // > the 500 us debounce
    check("unplugged while unpowered, then powered: no connect status (CCS clear)") { none(port, CCS) }
    setPortReset(0)
    dut.ctrlCd.waitSampling(100)
    check("port reset of an empty port is refused (PRS clear), CSC set (OHCI 7.4.4)") {
      val v = port; none(v, PRS) && mask(v, CSC)
    }
    ctrl.write(CSC, hcRhPortStatus(0))

    // Plug back in: seen after the debounce, and a port reset completes.
    portAgents(0).connected = true
    devices(0).connected = true
    within("replugged: connect after debounce", 100000)(mask(port, CCS | CSC))
    setPortReset(0)
    within("replugged: port reset completes", 400000)(mask(port, PES | PRSC) && none(port, PRS))
    println(s"UsbOhciPowerSim: $top, PHY ${phyFrequency / 1000000} MHz: PASS")
  }
}
