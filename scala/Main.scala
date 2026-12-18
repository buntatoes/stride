package stride

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

object Main:
  def main(args: Array[String]): Unit =
    args.toList match
      case "inspect" :: rest  => handleInspect(rest)
      case "diff" :: rest     => handleDiff(rest)
      case "optimize" :: rest => handleOptimize(rest)
      case _ =>
        printUsage()
        sys.exit(1)

  private def parseTargetsArg(rawOpt: Option[String]): Vector[AbiTarget] =
    rawOpt match
      case None        => AbiTarget.defaultTargets
      case Some("all") => AbiTarget.all
      case Some(csv) =>
        val names = csv.split(",").map(_.trim).filter(_.nonEmpty).toVector
        names.map { n =>
          AbiTarget.byName(n).getOrElse {
            System.err.println(s"Unknown target '$n'. Available: ${AbiTarget.all.map(_.name).mkString(", ")}")
            sys.exit(2)
          }
        }

  private def loadSchema(pathStr: String): HeaderSchema =
    val p = Paths.get(pathStr)
    if !Files.exists(p) then
      System.err.println(s"File not found: $pathStr")
      sys.exit(2)
    val content = Files.readString(p, StandardCharsets.UTF_8)
    HeaderParser.parse(content) match
      case Left(err) =>
        System.err.println(s"Parse error in $pathStr: $err")
        sys.exit(2)
      case Right(s) => s

  private def handleInspect(args: List[String]): Unit =
    var fileOpt: Option[String] = None
    var targetsOpt: Option[String] = None
    var outOpt: Option[String] = None

    val vec = args.toVector
    var i = 0
    while i < vec.length do
      vec(i) match
        case "--targets" if i + 1 < vec.length => targetsOpt = Some(vec(i + 1)); i += 2
        case "--out" if i + 1 < vec.length     => outOpt = Some(vec(i + 1)); i += 2
        case s if !s.startsWith("-") && fileOpt.isEmpty => fileOpt = Some(s); i += 1
        case other =>
          System.err.println(s"Unknown argument: $other"); sys.exit(2)

    val filePath = fileOpt.getOrElse { System.err.println("Missing header file"); sys.exit(2) }
    val schema = loadSchema(filePath)
    val targets = parseTargetsArg(targetsOpt)
    val report = LayoutSolver.solveAll(Paths.get(filePath).getFileName.toString, schema, targets) match
      case Left(err) => System.err.println(s"Layout error: $err"); sys.exit(2)
      case Right(r)  => r

    outOpt.foreach { out =>
      val p = Paths.get(out)
      Option(p.getParent).foreach(Files.createDirectories(_))
      Files.writeString(p, JsonCodec.stringify(LayoutSolver.encodeReport(report)) + "\n", StandardCharsets.UTF_8)
      println(s"Wrote layout JSON: $out")
    }

    for tr <- report.targets do
      println(s"=== Target: ${tr.target} (${tr.dataModel}, ${tr.endianness}-endian) ===")
      for r <- tr.records do
        val kind = if r.isUnion then "union" else "struct"
        val saveNote =
          if r.bytesSaveable > 0 then s" [can save ${r.bytesSaveable}B -> ${r.optimalSize}B]"
          else ""
        println(f"  $kind ${r.name}: size=${r.size}B, align=${r.align}B, padding=${r.totalPadding}B (${r.efficiencyPct}%.1f%% dense)$saveNote")
        for f <- r.fields do
          val padNote = if f.paddingBefore > 0 then s"  (+${f.paddingBefore}B pad before)" else ""
          println(f"    +${f.offset}%4d  ${f.name}%-20s ${f.typeName}%-18s size=${f.size}%3d align=${f.align}%2d$padNote")

  private def handleDiff(args: List[String]): Unit =
    var oldOpt: Option[String] = None
    var newOpt: Option[String] = None
    var targetsOpt: Option[String] = None
    var outOpt: Option[String] = None
    var strict = false

    val vec = args.toVector
    var i = 0
    while i < vec.length do
      vec(i) match
        case "--targets" if i + 1 < vec.length => targetsOpt = Some(vec(i + 1)); i += 2
        case "--out" if i + 1 < vec.length     => outOpt = Some(vec(i + 1)); i += 2
        case "--strict"                        => strict = true; i += 1
        case s if !s.startsWith("-") && oldOpt.isEmpty => oldOpt = Some(s); i += 1
        case s if !s.startsWith("-") && newOpt.isEmpty => newOpt = Some(s); i += 1
        case other => System.err.println(s"Unknown argument: $other"); sys.exit(2)

    val (oldFile, newFile) = (oldOpt, newOpt) match
      case (Some(o), Some(n)) => (o, n)
      case _                  => System.err.println("Usage: diff <old.h> <new.h>"); sys.exit(2)

    val targets = parseTargetsArg(targetsOpt)
    val oldRep = LayoutSolver.solveAll(Paths.get(oldFile).getFileName.toString, loadSchema(oldFile), targets).fold(
      e => { System.err.println(e); sys.exit(2) },
      identity
    )
    val newRep = LayoutSolver.solveAll(Paths.get(newFile).getFileName.toString, loadSchema(newFile), targets).fold(
      e => { System.err.println(e); sys.exit(2) },
      identity
    )
    val diffRep = AbiDiffer.diff(oldRep, newRep)

    outOpt.foreach { out =>
      val p = Paths.get(out)
      Option(p.getParent).foreach(Files.createDirectories(_))
      Files.writeString(p, JsonCodec.stringify(AbiDiffer.encodeDiff(diffRep)) + "\n", StandardCharsets.UTF_8)
      println(s"Wrote diff JSON: $out")
    }

    println(s"ABI Diff (${diffRep.oldSource} -> ${diffRep.newSource}): ${diffRep.breakingCount} breaking, ${diffRep.warningCount} warning, ${diffRep.infoCount} info")
    for f <- diffRep.findings do
      val loc = f.field.map(fn => s"${f.record}.$fn").getOrElse(f.record)
      println(f"  [${f.severity}%-8s] [${f.target}%-14s] $loc (${f.code}): ${f.message}")

    if strict && diffRep.breakingCount > 0 then sys.exit(1)

  private def handleOptimize(args: List[String]): Unit =
    var fileOpt: Option[String] = None
    var targetName = "x86_64-sysv"
    val vec = args.toVector
    var i = 0
    while i < vec.length do
      vec(i) match
        case "--target" if i + 1 < vec.length => targetName = vec(i + 1); i += 2
        case s if !s.startsWith("-") && fileOpt.isEmpty => fileOpt = Some(s); i += 1
        case other => System.err.println(s"Unknown argument: $other"); sys.exit(2)

    val filePath = fileOpt.getOrElse { System.err.println("Missing header file"); sys.exit(2) }
    val target = AbiTarget.byName(targetName).getOrElse { System.err.println(s"Unknown target: $targetName"); sys.exit(2) }
    val report = LayoutSolver.solve(loadSchema(filePath), target).fold(
      e => { System.err.println(e); sys.exit(2) },
      identity
    )
    println(s"Padding optimization report (${target.name}):")
    for r <- report.records do
      if r.bytesSaveable > 0 then
        println(s"  ${r.name}: ${r.size}B -> ${r.optimalSize}B (saves ${r.bytesSaveable}B per instance)")
        println(s"    suggested field order: ${r.optimalFieldOrder.mkString(", ")}")
      else
        println(s"  ${r.name}: ${r.size}B (already optimal)")

  private def printUsage(): Unit =
    println(
      """stride ABI solver (Scala 3)
        |Usage:
        |  inspect <file.h> [--targets x86_64-sysv,x86_64-msvc,aarch64-aapcs|all] [--out layout.json]
        |  diff <old.h> <new.h> [--targets ...] [--out diff.json] [--strict]
        |  optimize <file.h> [--target x86_64-sysv]""".stripMargin
    )
