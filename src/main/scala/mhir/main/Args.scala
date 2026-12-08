package mhir.main

import ch.qos.logback.classic.Level
import mhir.gen.vhdl.{FpgaVendor, IntelFpga, VhdlGeneratorOptions, XilinxFpga}
import mhir.ir.FileError
import mhir.main.shared._
import mhir.optimize.OptimizerOptions
import os.Path

/** Parsed command-line arguments.
  *
  * @param src
  *   the program to compile.
  * @param options
  *   options to pass to the compiler.
  */
case class Args(src: Option[Source], options: CompilerOptions)

/** Companion object for [[Args]].
  */
object Args {

  /** Parses the given command-line arguments.
    *
    * @param args
    *   the raw command-line arguments.
    */
  def apply(args: Seq[String]): Args = {
    if (args.contains("-h") || args.contains("--help")) {
      throw HelpException
    }
    if (args.contains("--version")) {
      throw VersionException
    }

    // Input args
    var sourceLang = "sirop"
    var input: Option[String] = None
    var constOverrides = Map[String, String]()
    // Output args
    var simplifyNames: Boolean = false
    var vhdlDir: Option[String] = None
    var runVhdlSim: Option[Boolean] = None
    var vhdlVendor: FpgaVendor = IntelFpga
    var vhdlFamily: Option[String] = None
    var vhdlDevice: Option[String] = None
    var vhdlFmax: Option[Int] = None
    var vhdlVirtualPins: Option[Boolean] = None
    var vhdlAppendQsf = Seq[String]()
    var vhdlAbsorbOutReg: Option[Boolean] = None
    var vhdlEmitDspIpBlocks: Option[Boolean] = None
    var prettyPrintDest: Option[String] = None
    var prettyPrintLoweredDest: Option[String] = None
    var timeReportFile: Option[String] = None
    var eval: Boolean = false
    var traceOutDir: Option[String] = None
    var traceTestIdx: Option[Int] = None
    var runTests: Boolean = false
    var testExpectedPath: Option[String] = None
    var testActualPath: Option[String] = None
    var testActualShowPhysicalPrefix: Boolean = false
    var maxInvalidSteps: Option[Int] = None
    var overwrite = false
    var mutArgs = args
    var logLevel = Level.INFO
    // Optimizer args
    var simplifyStmBuild = true
    var shrinkShiftRegisters = true
    var inlineLetStm = true
    var fuse = true
    var fission = true
    var matchLatency = true
    var matchLatencyInTests = true
    var removeUnusedData = true
    var staticallyShrinkLetStmBuffers = true
    var maxLetStmBufSize: Option[Int] = None
    var balanceBinOpTrees = true
    var madd: Option[Boolean] = None
    var assumeThroughputsMatch = false

    while (mutArgs.nonEmpty) {
      var numToDrop = 1
      mutArgs.head match {
        // Input args
        case positionalArg if !positionalArg.startsWith("-") =>
          input match {
            case Some(_) =>
              throw new BadArgsException(
                s"at most one input file is allowed, but more than one was given"
              )
            case None => ()
          }
          input = Some(positionalArg)
        case "-i" =>
          mutArgs.drop(1).headOption match {
            case Some(in) =>
              input match {
                case Some(_) =>
                  throw new BadArgsException(
                    s"at most one input file is allowed, but more than one was given"
                  )
                case None => ()
              }
              input = Some(in)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "-s" =>
          mutArgs.drop(1).headOption match {
            case Some(lang) =>
              sourceLang = lang
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "-c" =>
          mutArgs.drop(1).headOption match {
            case Some(in) =>
              val indexOfEquals = in.indexOf('=')
              if (indexOfEquals < 0) {
                throw new BadArgsException(
                  s"bad format for $mutArgs: expected 'IDENTIFIER=expression'"
                )
              }
              val ident = in.take(indexOfEquals)
              val expr = in.drop(indexOfEquals + 1)
              constOverrides += (ident.strip() -> expr.strip())
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        // Output args
        case "--simplify-names" =>
          simplifyNames = true
        case "--out:vhdl" =>
          mutArgs.drop(1).headOption match {
            case Some(dirName) =>
              vhdlDir = Some(dirName)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:run-sim" =>
          runVhdlSim = Some(true)
        case "--out:vhdl:vendor" =>
          mutArgs.drop(1).headOption match {
            case Some(name) =>
              vhdlVendor = FpgaVendor.fromName(name).getOrElse {
                throw new BadArgsException(
                  s"unknown value for ${mutArgs.head}: '$name'" +
                    s" (expected one of: ${FpgaVendor.all.map(_.name).mkString(", ")})"
                )
              }
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:family" =>
          mutArgs.drop(1).headOption match {
            case Some(family) =>
              vhdlFamily = Some(family)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:device" =>
          mutArgs.drop(1).headOption match {
            case Some(device) =>
              vhdlDevice = Some(device)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:fmax" =>
          mutArgs.drop(1).headOption match {
            case Some(fmaxStr) =>
              val fmaxInt =
                try {
                  fmaxStr.toInt
                } catch {
                  case _: NumberFormatException =>
                    throw new BadArgsException(
                      s"value for ${mutArgs.head} must be an integer (found $fmaxStr)"
                    )
                }
              vhdlFmax = Some(fmaxInt)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:no-virtual-pins" =>
          vhdlVirtualPins = Some(false)
        case "--out:vhdl:append-qsf" =>
          mutArgs.drop(1).headOption match {
            case Some(setting) =>
              vhdlAppendQsf = vhdlAppendQsf :+ setting
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:vhdl:absorb-out-reg" =>
          vhdlAbsorbOutReg = Some(true)
        case "--out:vhdl:no-dsp-ip-blocks" =>
          vhdlEmitDspIpBlocks = Some(false)
        case "--out:pp" =>
          mutArgs.drop(1).headOption match {
            case Some(path) =>
              prettyPrintDest = Some(path)
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
          numToDrop = 2
        case "--out:pp:lowered" =>
          mutArgs.drop(1).headOption match {
            case Some(path) =>
              prettyPrintLoweredDest = Some(path)
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
          numToDrop = 2
        case "--out:ctime" =>
          mutArgs.drop(1).headOption match {
            case Some(fName) =>
              timeReportFile = Some(fName)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:eval" =>
          eval = true
        case "--out:eval:max-invalid-steps" =>
          mutArgs.drop(1).headOption match {
            case Some(num) =>
              val stepsInt =
                try {
                  num.toInt
                } catch {
                  case _: NumberFormatException =>
                    throw new BadArgsException(
                      s"value for ${mutArgs.head} must be an integer (found $num)"
                    )
                }
              maxInvalidSteps = Some(stepsInt)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:trace" =>
          mutArgs.drop(1).headOption match {
            case Some(dirName) =>
              traceOutDir = Some(dirName)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:trace:test" =>
          mutArgs.drop(1).headOption match {
            case Some(num) =>
              val testIdx =
                try {
                  num.toInt
                } catch {
                  case _: NumberFormatException =>
                    throw new BadArgsException(
                      s"value for ${mutArgs.head} must be an integer (found $num)"
                    )
                }
              traceTestIdx = Some(testIdx)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:test" =>
          runTests = true
        case "--out:test:expected" =>
          mutArgs.drop(1).headOption match {
            case Some(path) =>
              runTests = true
              testExpectedPath = Some(path)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:test:actual" =>
          mutArgs.drop(1).headOption match {
            case Some(path) =>
              runTests = true
              testActualPath = Some(path)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--out:test:actual:show-prefix" |
            "--out:test:actual:show-physical" =>
          testActualShowPhysicalPrefix = true
        case "--overwrite" =>
          overwrite = true
        case "-q" | "--quiet" =>
          logLevel = Level.WARN
        case "-v" | "--verbose" =>
          logLevel = Level.DEBUG
        // Optimizer args
        case "--opt:no-simplify-sbuild" =>
          simplifyStmBuild = false
        case "--opt:no-shrink-shift-reg" =>
          shrinkShiftRegisters = false
        case "--opt:no-inline-letstm" =>
          inlineLetStm = false
        case "--opt:no-fuse" =>
          fuse = false
        case "--opt:no-fission" =>
          fission = false
        case "--opt:no-latmatch" =>
          matchLatency = false
        case "--opt:no-latmatch-in-tests" =>
          matchLatencyInTests = false
        case "--opt:no-remove-unused-data" =>
          removeUnusedData = false
        case "--opt:no-static-buf-shrink" =>
          staticallyShrinkLetStmBuffers = false
        case "--opt:max-let-buf-size" =>
          mutArgs.drop(1).headOption match {
            case Some(sizeStr) =>
              val sizeInt =
                try {
                  sizeStr.toInt
                } catch {
                  case _: NumberFormatException =>
                    throw new BadArgsException(
                      s"value for ${mutArgs.head} must be an integer (found $sizeStr)"
                    )
                }
              if (sizeInt < 0) {
                throw new BadArgsException(
                  s"value for ${mutArgs.head} must be non-negative (got $sizeInt)"
                )
              }
              maxLetStmBufSize = Some(sizeInt)
              numToDrop = 2
            case None =>
              throw new BadArgsException(s"missing value for ${mutArgs.head}")
          }
        case "--opt:no-balance-binop-trees" =>
          balanceBinOpTrees = false
        case "--opt:no-madd" =>
          madd = Some(false)
        case "--opt:assume-throughputs-match" =>
          assumeThroughputsMatch = true
        case a =>
          throw new BadArgsException(s"unknown argument: $a")
      }
      mutArgs = mutArgs.drop(numToDrop)
    }

    val targets: Set[CompilerTarget] = {
      val evalTarget = if (eval) {
        Some(EvalTarget(maxInvalidSteps))
      } else {
        if (maxInvalidSteps.isDefined) {
          throw new BadArgsException(
            s"--out:eval:max-invalid-steps is only valid when --out:eval is also given"
          )
        }
        None
      }
      val traceTarget = traceOutDir.map({ path =>
        checkDoesNotExist(path, "--out:trace", overwrite = overwrite)
        TraceTarget(
          Path(path, base = os.pwd),
          testIdx = traceTestIdx.getOrElse(0),
          overwrite = overwrite
        )
      })
      val testTarget = if (runTests) {
        testExpectedPath.foreach(
          checkDoesNotExist(_, "--out:test:expected", overwrite = overwrite)
        )
        testActualPath.foreach(
          checkDoesNotExist(_, "--out:test:actual", overwrite = overwrite)
        )
        Some(
          TestTarget(
            testExpectedPath.map(Path(_, base = os.pwd)),
            testActualPath.map(Path(_, base = os.pwd)),
            showPhysicalPrefix = testActualShowPhysicalPrefix,
            overwrite = overwrite
          )
        )
      } else {
        None
      }
      val vhdlTarget = vhdlDir match {
        case Some(vhdlDir) =>
          checkDoesNotExist(vhdlDir, "--out:vhdl", overwrite = overwrite)
          Some(
            VhdlTarget(
              Path(vhdlDir, base = os.pwd),
              overwrite = overwrite,
              runSim = runVhdlSim.getOrElse(false)
            )
          )
        case None =>
          if (runVhdlSim.isDefined) {
            throw new BadArgsException(
              "--out:vhdl:run-sim is only valid when --out:vhdl is also given"
            )
          }
          if (vhdlAbsorbOutReg.isDefined) {
            throw new BadArgsException(
              "--out:vhdl:absorb-out-reg is only valid when --out:vhdl is also given"
            )
          }
          if (vhdlEmitDspIpBlocks.isDefined) {
            throw new BadArgsException(
              "--out:vhdl:no-dsp-ip-blocks is only valid when --out:vhdl is also given"
            )
          }
          None
      }
      val ppTarget = prettyPrintDest.map({
        case "-" =>
          PrettyPrintTarget(PPStdout, overwrite = overwrite)
        case path =>
          checkDoesNotExist(path, "--out:pp", overwrite = overwrite)
          PrettyPrintTarget(
            PPFile(Path(path, base = os.pwd)),
            overwrite = overwrite
          )
      })
      val ppLoweredTarget = prettyPrintLoweredDest.map(
        {
          case "-" =>
            PrettyPrintAfterLoweringTarget(PPStdout, overwrite = overwrite)
          case path =>
            checkDoesNotExist(path, "--out:pp:lowered", overwrite = overwrite)
            PrettyPrintAfterLoweringTarget(
              PPFile(Path(path, base = os.pwd)),
              overwrite = overwrite
            )
        }
      )
      val timeReportTarget = timeReportFile.map({ path =>
        checkDoesNotExist(path, "--out:ctime", overwrite = overwrite)
        CompileTimeTarget(Path(path, base = os.pwd), overwrite = overwrite)
      })
      (evalTarget.toSet
        ++ traceTarget.toSet
        ++ testTarget.toSet
        ++ vhdlTarget.toSet
        ++ ppTarget.toSet
        ++ ppLoweredTarget.toSet
        ++ timeReportTarget.toSet)
    }
    if (constOverrides.nonEmpty && sourceLang != "sirop") {
      throw new BadArgsException(
        "const overrides (-c) are only available for source language Sirop"
      )
    }
    val src: Option[Source] = (sourceLang, input) match {
      case ("sirop", None) =>
        None
      case ("sirop", Some(f)) =>
        checkSourceIsFile(f)
        Some(SiropSource(Path(f, base = os.pwd), constOverrides))
      case ("aetherling", Some(f)) =>
        checkSourceIsFile(f)
        Some(AetherlingSource(Path(f, base = os.pwd)))
      case ("stored", Some(progName)) =>
        Some(StoredSource(progName))
      case (lang @ ("aetherling" | "stored"), None) =>
        throw new BadArgsException(
          s"REPL is not available for language '$lang'"
        )
      case (lang, _) =>
        throw new BadArgsException(s"unknown language: '$lang'")
    }
    if (targets.isEmpty && src.nonEmpty) {
      throw new BadArgsException("no compilation targets specified")
    }
    if (vhdlVendor == XilinxFpga) {
      if (vhdlFamily.isDefined) {
        throw new BadArgsException(
          "--out:vhdl:family is only valid for Intel devices." +
            " For Xilinx, give the part with --out:vhdl:device instead."
        )
      }
      if (vhdlAppendQsf.nonEmpty) {
        throw new BadArgsException(
          "--out:vhdl:append-qsf is only valid for Intel devices"
        )
      }
    }
    val vhdlOptions = {
      val opt0 = VhdlGeneratorOptions(
        appendQsf = vhdlAppendQsf,
        vendor = vhdlVendor,
        device = vhdlVendor.defaultDevice,
        fmax = vhdlVendor.defaultFmax
      )
      val opt1 = vhdlFamily match {
        case Some(family) => opt0.copy(deviceFamily = family)
        case None         => opt0
      }
      val opt2 = vhdlDevice match {
        case Some(device) => opt1.copy(device = device)
        case None         => opt1
      }
      val opt3 = vhdlFmax match {
        case Some(fmax) => opt2.copy(fmax = fmax)
        case None       => opt2
      }
      val opt4 = vhdlVirtualPins match {
        case Some(b) => opt3.copy(virtualPins = b)
        case None    => opt3
      }
      val opt5 = vhdlAbsorbOutReg match {
        case Some(b) => opt4.copy(absorbOutReg = b)
        case None    => opt4
      }
      val opt6 = vhdlEmitDspIpBlocks match {
        case Some(b) => opt5.copy(emitDspIpBlocks = b)
        case None    => opt5
      }
      opt6
    }
    val options = CompilerOptions(
      targets = targets,
      vhdl = vhdlOptions,
      optFlags = OptimizerOptions(
        simplifyStmBuild = simplifyStmBuild,
        shrinkShiftRegisters = shrinkShiftRegisters,
        inlineLetStm = inlineLetStm,
        fuse = fuse,
        fission = fission,
        matchLatency = matchLatency,
        matchLatencyInTests = matchLatencyInTests,
        removeUnusedData = removeUnusedData,
        staticallyShrinkLetStmBuffers = staticallyShrinkLetStmBuffers,
        maxLetStmBufSize = maxLetStmBufSize,
        balanceBinOpTrees = balanceBinOpTrees,
        madd = madd.getOrElse(vhdlVendor.defaultMadd),
        // --opt:no-madd also disables single multiply-accumulates (c + x*y)
        mac = madd.getOrElse(vhdlVendor.defaultMac),
        targetFmaxMHz = vhdlOptions.fmax,
        assumeThroughputsMatch = (
          // The Aetherling compiler guarantees that each producer/consumer pair
          // has the same "time."
          assumeThroughputsMatch || src.exists(_.isInstanceOf[AetherlingSource])
        )
      ),
      logLevel = Some(logLevel),
      simplifyNames = simplifyNames
    )
    new Args(src = src, options = options)
  }

  private def checkSourceIsFile(path: String): Unit = {
    if (os.isDir(Path(path, base = os.pwd))) {
      throw FileError(s"input should be a file, but is a directory: '$path'")
    }
    if (!os.exists(Path(path, base = os.pwd))) {
      throw FileError(s"input file does not exist: '$path'")
    }
  }

  private def checkDoesNotExist(
      path: String,
      flagName: String,
      overwrite: Boolean
  ): Unit = {
    // TODO: Also check for cases where you expect a file but it's a directory?
    // TODO: Allow empty directories?
    if (!overwrite && os.exists(Path(path, base = os.pwd))) {
      throw FileError(
        s"$flagName path already exists: '$path'."
          + " Add the --overwrite flag if you want to overwrite it."
      )
    }
  }

  private[main] def printShortUsage(): Unit = {
    println(
      s"Usage: sirop [[-i] INPUT] [OPTION]... [-h|--help] [--version]"
    )
  }

  private[main] def printFullUsage(): Unit = {
    val defaultFamily = VhdlGeneratorOptions.DEFAULT_FAMILY
    this.printShortUsage()
    println()
    val longHelpText = scala.io.Source
      .fromResource("mhir/main/long_help.txt")
      .getLines
      .mkString("\n")
    println(
      longHelpText
        .replace("%{OUT_VHDL_FAMILY_DEFAULT}%", defaultFamily)
        .replace("%{OUT_VHDL_DEVICE_DEFAULT}%", IntelFpga.defaultDevice)
        .replace("%{OUT_VHDL_FMAX_DEFAULT}%", IntelFpga.defaultFmax.toString)
        .replace("%{OUT_VHDL_XILINX_DEVICE_DEFAULT}%", XilinxFpga.defaultDevice)
        .replace(
          "%{OUT_VHDL_XILINX_FMAX_DEFAULT}%",
          XilinxFpga.defaultFmax.toString
        )
    )
  }
}
