package mhir.gen.vhdl

import mhir.canonicalize._
import mhir.gen.vhdl.test.{
  DirectTestInput,
  VhdlTestRunner,
  VhdlTestbenchGenerator
}
import mhir.ir._
import mhir.sugar._
import mhir.typecheck._
import org.scalatest.funsuite.AnyFunSuite

/** Tests for the project files (Quartus/Vivado) emitted next to the generated
  * VHDL. These do not need any vendor tools.
  */
class VhdlProjectFilesTests extends AnyFunSuite {

  private def mapPlusFive: Expr =
    TyStm(U8, 64) ::+ (s => SimpleMap(s, x => x + C(5)(U8)))

  /** A design that uses letstm, which pulls in the letstm_buf, RAM, etc.
    * entities that depend on one another.
    */
  private def letStmDesign: Expr = {
    val s = Param("s")(TyStm(I16, 6))
    val x = Param("x")(TyStm(I16, 6))
    Function(s, LetStm(1, x, s, SimpleZip(x, SimpleZip(x, x)))())()
      .tchk()
      .lower
  }

  private def emit(f: Expr, options: VhdlGeneratorOptions): os.Path = {
    val dir = os.temp.dir(prefix = "sirop-vhdl-")
    VhdlGenerator.emitVhdl(f, dir, options)
    dir
  }

  private def readCompileOrder(dir: os.Path): Seq[String] =
    os.read
      .lines(dir / VhdlWriter.COMPILE_ORDER_FILE)
      .filter(_.nonEmpty)
      .map(_.stripPrefix("design/"))

  private def assertBefore(order: Seq[String], a: String, b: String): Unit = {
    assert(order.contains(a), s"$a missing from $order")
    assert(order.contains(b), s"$b missing from $order")
    assert(order.indexOf(a) < order.indexOf(b), s"$a should precede $b")
  }

  test("Intel is the default and emits a Quartus project") {
    val dir = emit(mapPlusFive, VhdlGeneratorOptions(topName = "my_top"))
    assert(os.exists(dir / "my_top.qpf"))
    assert(os.exists(dir / "my_top.qsf"))
    assert(os.exists(dir / "my_top.sdc"))
    assert(!os.exists(dir / "build.tcl"))
    assert(!os.exists(dir / "my_top.xdc"))
  }

  test("Xilinx emits a Vivado project") {
    val options = VhdlGeneratorOptions(
      topName = "my_top",
      vendor = XilinxFpga,
      device = "xc7a100tcsg324-1",
      fmax = 250
    )
    val dir = emit(mapPlusFive, options)
    assert(!os.exists(dir / "my_top.qpf"))
    assert(!os.exists(dir / "my_top.qsf"))
    assert(!os.exists(dir / "my_top.sdc"))

    val xdc = os.read(dir / "my_top.xdc")
    assert(xdc.contains("create_clock -name clk -period 4.000 [get_ports clk]"))

    val tcl = os.read(dir / "create_project.tcl")
    assert(!tcl.contains("%{"), "unreplaced placeholder in create_project.tcl")
    assert(tcl.contains("""set top  "my_top""""))
    assert(tcl.contains("""set part "xc7a100tcsg324-1""""))
    assert(tcl.contains("create_project -force $top ./vivado_proj -part $part"))
    assert(tcl.contains("{-mode out_of_context}"))
    assert(tcl.contains("add_files -fileset constrs_1 -norecurse my_top.xdc"))
    assert(!tcl.contains("set_property library"))
    for (f <- os.list(dir / "design")) {
      assert(tcl.contains(s"design/${f.last}"), s"${f.last} missing")
    }

    val build = os.read(dir / "build.tcl")
    assert(!build.contains("%{"), "unreplaced placeholder in build.tcl")
    assert(build.contains("create_project.tcl"))
    assert(build.contains("launch_runs synth_1"))
    assert(build.contains("launch_runs impl_1"))
    assert(build.contains("vivado vivado_proj/my_top.xpr"))

    val order = readCompileOrder(dir)
    assert(order.toSet == os.list(dir / "design").map(_.last).toSet)
    assertBefore(order, "typedefs.vhd", "conversions.vhd")
    assert(order.last == "my_top.vhd")
  }

  test("Xilinx without virtual pins synthesizes in context") {
    val options = VhdlGeneratorOptions(vendor = XilinxFpga, virtualPins = false)
    val dir = emit(mapPlusFive, options)
    val tcl = os.read(dir / "create_project.tcl")
    assert(!tcl.contains("out_of_context"))
  }

  test("Xilinx with a non-default library") {
    val options = VhdlGeneratorOptions(vendor = XilinxFpga, library = "mylib")
    val dir = emit(mapPlusFive, options)
    val tcl = os.read(dir / "create_project.tcl")
    assert(tcl.contains("set_property library mylib [get_files -all *.vhd]"))
  }

  test("Xilinx compile order respects entity instantiations") {
    val options = VhdlGeneratorOptions(topName = "top", vendor = XilinxFpga)
    val dir = emit(letStmDesign, options)
    val order = readCompileOrder(dir)
    assertBefore(order, "typedefs.vhd", "conversions.vhd")
    assertBefore(order, "conversions.vhd", "letstm_buf.vhd")
    assertBefore(order, "dual_port_ram.vhd", "multi_consumer_ram.vhd")
    assertBefore(order, "multi_consumer_ram.vhd", "letstm_buf.vhd")
    assert(order.last == "top.vhd")
  }

  test("Only Xilinx testbenches wait for GSR") {
    val f = TyStm(U8, 4) ::+ (s => SimpleMap(s, x => x + C(5)(U8)))
    val inputs = Seq(Seq(DirectTestInput((1 to 4).map(i => Some(C(i)(U8))))))
    def testbench(vendor: FpgaVendor): String = {
      val options = VhdlGeneratorOptions(vendor = vendor)
      val dir = emit(f, options)
      VhdlTestbenchGenerator.makeTestbench(inputs, f, dir, options = options)
      os.read(os.list(dir / "test").filter(_.ext == "vhd").head)
    }
    assert(
      """wait for 100 ns;\s*run_test_0;""".r
        .findFirstIn(testbench(XilinxFpga))
        .isDefined
    )
    assert(!testbench(IntelFpga).contains("wait for 100 ns;"))
  }

  test("Xilinx test scripts use xsim") {
    val options = VhdlGeneratorOptions(vendor = XilinxFpga)
    val dir = os.temp.dir(prefix = "sirop-vhdl-")
    VhdlTestRunner.copyTestScripts(dir, options, compileIpBlocks = true)
    val script = os.read(dir / "scripts" / "test_vhdl.sh")
    assert(script.contains("xvhdl"))
    assert(!script.contains("vcom"))
    assert(!script.contains("%{"))
    assert(!os.exists(dir / "scripts" / "compile_ip_blocks.sh"))
    assert(os.read(dir / "Makefile").contains("vivado"))
  }
}
