package mhir.gen.vhdl

import scala.io.Source

/** Settings for VHDL generation.
  *
  * @param library
  *   the name of the library that this entity will be compiled into.
  * @param topName
  *   the name for the top-level entity.
  * @param clock
  *   the name for the clock port.
  * @param reset
  *   the name for the reset port.
  * @param outName
  *   the name for the output stream.
  * @param handshake
  *   whether to use the handshake (ready/valid) protocol. If `false`, the
  *   `ready` and `valid` ports will be omitted for the entire design.
  * @param vendor
  *   the FPGA vendor whose toolchain the generated project targets.
  * @param deviceFamily
  *   value for the FAMILY setting in the .qsf file. Only used for Intel.
  * @param device
  *   value for the DEVICE setting in the .qsf file (Intel), or the part passed
  *   to Vivado (Xilinx).
  * @param fmax
  *   the target Fmax, in MHz.
  * @param virtualPins
  *   whether to mark the ports of the top-level entity as virtual pins. For
  *   Xilinx, this synthesizes the design out of context instead.
  * @param appendQsf
  *   settings to append to the .qsf file. Only used for Intel.
  * @param emitDspIpBlocks
  *   try to emit DSP IP blocks for multiplications, if the [[deviceFamily]] is
  *   supported.
  */
case class VhdlGeneratorOptions(
    library: String = "work",
    topName: String = "top",
    clock: String = "clk",
    reset: String = "rst",
    outName: Option[String] = None,
    handshake: Boolean = true,
    vendor: FpgaVendor = IntelFpga,
    deviceFamily: String = VhdlGeneratorOptions.DEFAULT_FAMILY,
    device: String = VhdlGeneratorOptions.DEFAULT_DEVICE,
    fmax: Int = VhdlGeneratorOptions.DEFAULT_FMAX,
    virtualPins: Boolean = true,
    appendQsf: Seq[String] = Seq(),
    absorbOutReg: Boolean = false,
    emitDspIpBlocks: Boolean = true
) {

  def reservedKeywords: Set[String] = {
    Source.fromResource("mhir/gen/vhdl/reserved_words.txt").getLines().toSet
  }

  def clockPeriod: Double = {
    1000.0 / this.fmax
  }

  def fullyQualify(name: String): String = s"${this.library}.$name"
}

object VhdlGeneratorOptions {

  val DEFAULT_FAMILY: String = "Agilex 7"
  val DEFAULT_DEVICE: String = IntelFpga.defaultDevice
  val DEFAULT_FMAX: Int = IntelFpga.defaultFmax
}
