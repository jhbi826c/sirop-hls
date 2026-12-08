package mhir.gen.vhdl
package transform

import com.typesafe.scalalogging.Logger
import mhir.gen.vhdl.ir.FlatPipeline
import mhir.logging.time
import mhir.optimize.cost.SimpleDelayCostModel
import mhir.optimize.{EnabledBinOpTreeBalancingPass, StmOutputScheduler}
import org.slf4j.event.Level

/** Apply all the transformations needed before we can straightforwardly emit
  * VHDL: insert bounds checking for array accesses, insert intermediates
  * values, etc.
  */
object ApplyTransformations {

  private implicit val logger: Logger = Logger(getClass.getName)

  def apply(pipe: FlatPipeline, options: VhdlGeneratorOptions): FlatPipeline = {
    val pipe1 = time("classifying vector accumulators", Level.DEBUG) {
      pipe.mapSbuilds(ClassifyVecAccumulators.apply)
    }
    val pipe2 = time("adding vector bounds checks", Level.DEBUG) {
      pipe1.mapSbuilds(BoundsCheckInsertion.apply)
    }
    val pipe3 = (options.vendor, options.deviceFamily) match {
      case _ if !options.emitDspIpBlocks =>
        logger.debug("DSP selection is disabled")
        pipe2
      case (XilinxFpga, _) =>
        // Leave multiplications as the VHDL * operator, which Vivado maps to
        // DSP48 blocks by itself
        logger.debug(
          "DSP selection is not currently implemented for Xilinx devices"
        )
        pipe2
      case (IntelFpga, "Agilex 7") =>
        time(s"mapping multiplications to Agilex 7 DSP blocks", Level.DEBUG) {
          val pass = agilex7.DspSelection(
            StmOutputScheduler(
              EnabledBinOpTreeBalancingPass,
              SimpleDelayCostModel(targetFmaxMHz = options.fmax, madd = true)
            )
          )
          pipe2.mapSbuilds(pass.apply)
        }
      case (IntelFpga, family) =>
        logger.debug(
          s"DSP selection is not currently implemented for FPGA family '$family'"
        )
        pipe2
    }
    val pipe4 = time("inserting intermediate variables", Level.DEBUG) {
      pipe3.mapSbuilds(IntermediateInsertion.apply)
    }
    val pipe5 = time("making all function arguments explicit", Level.DEBUG) {
      pipe4.mapSbuilds(MakeFreeVarsIntoParams.apply)
    }
    pipe5
  }
}
