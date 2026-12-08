package mhir.gen.vhdl

/** The FPGA vendor whose toolchain the generated VHDL project targets.
  *
  * The generated VHDL design itself is mostly vendor-neutral. The vendor
  * determines the project files emitted alongside it (e.g., a Quartus .qsf or a
  * Vivado Tcl script), the simulator used by the generated test script, and
  * which vendor-specific DSP primitives (if any) may be instantiated.
  */
sealed trait FpgaVendor {

  /** The name used on the command line. */
  def name: String

  /** The device (Quartus) or part (Vivado) to target by default. */
  def defaultDevice: String

  /** The default target Fmax, in MHz. */
  def defaultFmax: Int

  /** Whether the optimizer should assume by default that the target's DSPs can
    * compute something like `ax*ay + bx*by` within one cycle.
    */
  def defaultMadd: Boolean

  /** Whether the optimizer should assume by default that the target's DSPs can
    * compute a single multiply-accumulate (`c + x*y`) within one cycle.
    */
  def defaultMac: Boolean
}

/** Intel (Altera) FPGAs, using Quartus for synthesis and Questa for simulation.
  */
case object IntelFpga extends FpgaVendor {
  override val name: String = "intel"
  override val defaultDevice: String = "AGIC040R39A1E1VC"
  override val defaultFmax: Int = 480
  override val defaultMadd: Boolean = true
  override val defaultMac: Boolean = true
}

/** AMD (Xilinx) FPGAs, using Vivado for synthesis and xsim for simulation.
  */
case object XilinxFpga extends FpgaVendor {
  override val name: String = "xilinx"
  // Zynq UltraScale+ K26 SOM (commercial grade), as on the Kria KV260
  override val defaultDevice: String = "xck26-sfvc784-2LV-c"
  override val defaultFmax: Int = 300
  // The DSP48E2 can compute a*b + c, but not ax*ay + bx*by, in a single block
  override val defaultMadd: Boolean = false
  override val defaultMac: Boolean = true
}

object FpgaVendor {

  val all: Seq[FpgaVendor] = Seq(IntelFpga, XilinxFpga)

  def fromName(name: String): Option[FpgaVendor] = {
    name.toLowerCase match {
      case "intel" | "altera" => Some(IntelFpga)
      case "xilinx" | "amd"   => Some(XilinxFpga)
      case _                  => None
    }
  }
}
