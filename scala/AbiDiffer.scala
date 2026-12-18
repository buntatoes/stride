package stride

final case class AbiFinding(
    severity: String,
    target: String,
    record: String,
    field: Option[String],
    code: String,
    message: String
)

final case class DiffReport(
    schemaVersion: Int,
    oldSource: String,
    newSource: String,
    breakingCount: Int,
    warningCount: Int,
    infoCount: Int,
    findings: Vector[AbiFinding]
)

object AbiDiffer:
  def diff(oldReport: LayoutReport, newReport: LayoutReport): DiffReport =
    val findings = Vector.newBuilder[AbiFinding]

    val oldByTarget = oldReport.targets.map(t => t.target -> t).toMap
    for newT <- newReport.targets do
      oldByTarget.get(newT.target).foreach { oldT =>
        val oldRecs = oldT.records.map(r => r.name -> r).toMap
        val newRecs = newT.records.map(r => r.name -> r).toMap

        for (name, oldR) <- oldRecs do
          newRecs.get(name) match
            case None =>
              findings += AbiFinding("BREAKING", newT.target, name, None, "RECORD_REMOVED", s"Struct/union '$name' was removed")
            case Some(newR) =>
              if oldR.isUnion != newR.isUnion then
                findings += AbiFinding("BREAKING", newT.target, name, None, "KIND_CHANGED", s"'$name' changed between struct and union")
              if oldR.size != newR.size then
                findings += AbiFinding("BREAKING", newT.target, name, None, "SIZE_CHANGED", s"sizeof($name) changed from ${oldR.size} to ${newR.size} bytes")
              if oldR.align != newR.align then
                findings += AbiFinding("BREAKING", newT.target, name, None, "ALIGN_CHANGED", s"alignof($name) changed from ${oldR.align} to ${newR.align} bytes")

              val oldFields = oldR.fields.map(f => f.name -> f).toMap
              val newFields = newR.fields.map(f => f.name -> f).toMap
              val newByOffset = newR.fields.map(f => (f.offset, f.size, f.primitiveKind) -> f).toMap

              for of <- oldR.fields do
                newFields.get(of.name) match
                  case None =>
                    newByOffset.get((of.offset, of.size, of.primitiveKind)) match
                      case Some(renamed) if !oldFields.contains(renamed.name) =>
                        findings += AbiFinding(
                          "WARNING",
                          newT.target,
                          name,
                          Some(of.name),
                          "FIELD_RENAMED",
                          s"Field '${of.name}' appears renamed to '${renamed.name}' at offset ${of.offset} (ABI compatible)"
                        )
                      case _ =>
                        findings += AbiFinding("BREAKING", newT.target, name, Some(of.name), "FIELD_REMOVED", s"Field '${of.name}' (offset ${of.offset}) was removed")
                  case Some(nf) =>
                    if of.offset != nf.offset then
                      findings += AbiFinding("BREAKING", newT.target, name, Some(of.name), "OFFSET_SHIFTED", s"offsetof($name.${of.name}) shifted from ${of.offset} to ${nf.offset}")
                    if of.size != nf.size then
                      findings += AbiFinding("BREAKING", newT.target, name, Some(of.name), "FIELD_SIZE_CHANGED", s"Field '${of.name}' size changed from ${of.size} to ${nf.size} bytes")
                    else if of.primitiveKind != nf.primitiveKind then
                      findings += AbiFinding("BREAKING", newT.target, name, Some(of.name), "FIELD_TYPE_CHANGED", s"Field '${of.name}' type changed from '${of.typeName}' (${of.primitiveKind}) to '${nf.typeName}' (${nf.primitiveKind})")

              for nf <- newR.fields if !oldFields.contains(nf.name) do
                val matchedRename = oldR.fields.exists(of => !newFields.contains(of.name) && of.offset == nf.offset && of.size == nf.size && of.primitiveKind == nf.primitiveKind)
                if !matchedRename then
                  findings += AbiFinding("INFO", newT.target, name, Some(nf.name), "FIELD_ADDED", s"Field '${nf.name}' (${nf.typeName}) added at offset ${nf.offset}")

        for (name, _) <- newRecs if !oldRecs.contains(name) do
          findings += AbiFinding("INFO", newT.target, name, None, "RECORD_ADDED", s"New struct/union '$name' added")
      }

    // Cross-target portability check on the new schema (struct size + per-field size/offset)
    if newReport.targets.size > 1 then
      val recNames = newReport.targets.head.records.map(_.name)
      for rName <- recNames do
        val recsByTarget = newReport.targets.flatMap { tr =>
          tr.records.find(_.name == rName).map(r => tr.target -> r)
        }
        val distinctSizes = recsByTarget.map(_._2.size).distinct
        if distinctSizes.size > 1 then
          val detail = recsByTarget.map { (t, r) => s"$t=${r.size}B" }.mkString(", ")
          findings += AbiFinding(
            "WARNING",
            "cross-target",
            rName,
            None,
            "CROSS_TARGET_DIVERGENCE",
            s"sizeof($rName) differs across targets: $detail"
          )
        recsByTarget.headOption.foreach { (_, firstRec) =>
          for f <- firstRec.fields do
            val fieldLayouts = recsByTarget.flatMap { (t, r) =>
              r.fields.find(_.name == f.name).map(fl => (t, fl.offset, fl.size))
            }
            val distinctFieldShapes = fieldLayouts.map { (_, off, sz) => (off, sz) }.distinct
            if distinctFieldShapes.size > 1 then
              val detail = fieldLayouts.map { (t, off, sz) => s"$t=@$off(${sz}B)" }.mkString(", ")
              findings += AbiFinding(
                "WARNING",
                "cross-target",
                rName,
                Some(f.name),
                "CROSS_TARGET_DIVERGENCE",
                s"Field '$rName.${f.name}' layout differs across targets: $detail"
              )
        }

    val all = findings.result()
    DiffReport(
      schemaVersion = 1,
      oldSource = oldReport.sourceName,
      newSource = newReport.sourceName,
      breakingCount = all.count(_.severity == "BREAKING"),
      warningCount = all.count(_.severity == "WARNING"),
      infoCount = all.count(_.severity == "INFO"),
      findings = all
    )

  def encodeDiff(d: DiffReport): Json =
    Json.Obj(
      Vector(
        "schemaVersion" -> Json.Num(d.schemaVersion.toDouble),
        "oldSource" -> Json.Str(d.oldSource),
        "newSource" -> Json.Str(d.newSource),
        "breakingCount" -> Json.Num(d.breakingCount.toDouble),
        "warningCount" -> Json.Num(d.warningCount.toDouble),
        "infoCount" -> Json.Num(d.infoCount.toDouble),
        "findings" -> Json.Arr(
          d.findings.map { f =>
            Json.Obj(
              Vector(
                "severity" -> Json.Str(f.severity),
                "target" -> Json.Str(f.target),
                "record" -> Json.Str(f.record),
                "field" -> f.field.map(Json.Str(_)).getOrElse(Json.Null),
                "code" -> Json.Str(f.code),
                "message" -> Json.Str(f.message)
              )
            )
          }
        )
      )
    )
