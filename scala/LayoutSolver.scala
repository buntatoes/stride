package stride

final case class FieldLayout(
    name: String,
    typeName: String,
    primitiveKind: String,
    offset: Int,
    size: Int,
    align: Int,
    paddingBefore: Int,
    arrayLen: Int
)

final case class RecordLayout(
    name: String,
    isUnion: Boolean,
    target: String,
    dataModel: String,
    endianness: String,
    size: Int,
    align: Int,
    internalPadding: Int,
    tailPadding: Int,
    totalPadding: Int,
    efficiencyPct: Double,
    optimalSize: Int,
    bytesSaveable: Int,
    optimalFieldOrder: Vector[String],
    packed: Boolean,
    fields: Vector[FieldLayout]
)

final case class TargetLayoutReport(
    target: String,
    dataModel: String,
    endianness: String,
    records: Vector[RecordLayout]
)

final case class LayoutReport(
    schemaVersion: Int,
    sourceName: String,
    targets: Vector[TargetLayoutReport]
)

object LayoutSolver:
  private def alignUp(offset: Int, align: Int): Int =
    if align <= 1 then offset
    else
      val rem = offset % align
      if rem == 0 then offset else offset + (align - rem)

  def solve(schema: HeaderSchema, target: AbiTarget): Either[String, TargetLayoutReport] =
    val recordMap = schema.records.map(r => r.name -> r).toMap
    val solvedCache = scala.collection.mutable.Map.empty[String, RecordLayout]
    val visiting = scala.collection.mutable.Set.empty[String]

    def resolveType(ref: TypeRef): Either[String, (Int, Int, String, Int)] =
      ref match
        case TypeRef.Primitive(p) =>
          val (sz, al) = p match
            case "i8" | "u8" | "bool" => (1, 1)
            case "i16" | "u16"        => (2, 2)
            case "i32" | "u32" | "f32" => (4, 4)
            case "long" | "ulong"     => (target.longSize, target.longAlign)
            case "i64" | "u64"        => (8, target.i64Align)
            case "f64"                => (8, target.doubleAlign)
            case "long_double"        => (target.longDoubleSize, target.longDoubleAlign)
            case "usize" | "isize"    => (target.pointerSize, target.pointerAlign)
            case "void"               => (0, 1)
            case other                => return Left(s"Unsupported primitive '$other'")
          Right((sz, al, p, 1))
        case TypeRef.Pointer(_) =>
          Right((target.pointerSize, target.pointerAlign, s"ptr${target.pointerSize * 8}", 1))
        case TypeRef.FixedArray(elem, count) =>
          resolveType(elem).map { case (eSz, eAl, kind, innerLen) =>
            (eSz * count, eAl, s"array:$kind", count * innerLen)
          }
        case TypeRef.Named(nm) =>
          schema.typedefs.get(nm) match
            case Some(aliased) => resolveType(aliased)
            case None =>
              recordMap.get(nm) match
                case Some(rec) =>
                  solveRecord(rec).map(rl => (rl.size, rl.align, if rec.isUnion then "union" else "struct", 1))
                case None =>
                  Left(s"Unknown type '$nm'")

    def computeFieldPlan(
        fields: Vector[FieldDecl],
        isUnion: Boolean,
        packAlign: Option[Int],
        explicitRecordAlign: Option[Int]
    ): Either[String, (Int, Int, Int, Int, Vector[FieldLayout])] =
      var offset = 0
      var maxAlign = 1
      var maxUnionSize = 0
      var internalPad = 0
      val laidOut = Vector.newBuilder[FieldLayout]

      var idx = 0
      while idx < fields.length do
        val f = fields(idx)
        val (fSize, naturalAlign, primKind, arrLen) = resolveType(f.typeRef) match
          case Left(err) => return Left(s"Field '${f.name}': $err")
          case Right(v)  => v
        val withExplicit = f.explicitAlign.map(a => math.max(naturalAlign, a)).getOrElse(naturalAlign)
        val effAlign = packAlign.map(p => math.min(withExplicit, p)).getOrElse(withExplicit)
        maxAlign = math.max(maxAlign, effAlign)

        if isUnion then
          maxUnionSize = math.max(maxUnionSize, fSize)
          laidOut += FieldLayout(f.name, f.displayType, primKind, 0, fSize, effAlign, 0, arrLen)
        else
          val alignedOff = alignUp(offset, effAlign)
          val padBefore = alignedOff - offset
          internalPad += padBefore
          laidOut += FieldLayout(f.name, f.displayType, primKind, alignedOff, fSize, effAlign, padBefore, arrLen)
          offset = alignedOff + fSize
        idx += 1

      val recordAlign = explicitRecordAlign.map(a => math.max(maxAlign, a)).getOrElse(maxAlign)
      val rawEnd = if isUnion then maxUnionSize else offset
      val finalSize = alignUp(rawEnd, recordAlign)
      val tailPad = finalSize - rawEnd
      Right((finalSize, recordAlign, internalPad, tailPad, laidOut.result()))

    def solveRecord(rec: RecordDecl): Either[String, RecordLayout] =
      solvedCache.get(rec.name) match
        case Some(cached) => Right(cached)
        case None =>
          if visiting.contains(rec.name) then return Left(s"Recursive record cycle involving '${rec.name}'")
          visiting += rec.name
          val res = computeFieldPlan(rec.fields, rec.isUnion, rec.packAlign, rec.explicitAlign).map {
            case (size, align, internalPad, tailPad, fields) =>
              val totalPad = internalPad + tailPad
              val effPct =
                if size == 0 then 100.0
                else ((size - totalPad).toDouble / size.toDouble) * 100.0

              // Compute optimal field order (descending alignment, then descending size)
              val (optSize, optOrder) =
                if rec.isUnion || rec.packAlign.contains(1) || fields.size <= 1 then
                  (size, fields.map(_.name))
                else
                  val sortedDecls = rec.fields
                    .zip(fields)
                    .sortBy { case (_, fl) => (-fl.align, -fl.size) }
                    .map(_._1)
                  computeFieldPlan(sortedDecls, isUnion = false, rec.packAlign, rec.explicitAlign) match
                    case Right((os, _, _, _, ofields)) => (os, ofields.map(_.name))
                    case Left(_)                       => (size, fields.map(_.name))

              RecordLayout(
                name = rec.name,
                isUnion = rec.isUnion,
                target = target.name,
                dataModel = target.dataModel,
                endianness = target.endianness,
                size = size,
                align = align,
                internalPadding = internalPad,
                tailPadding = tailPad,
                totalPadding = totalPad,
                efficiencyPct = math.round(effPct * 100.0) / 100.0,
                optimalSize = math.min(size, optSize),
                bytesSaveable = math.max(0, size - optSize),
                optimalFieldOrder = optOrder,
                packed = rec.packAlign.contains(1),
                fields = fields
              )
          }
          visiting -= rec.name
          res.foreach(rl => solvedCache(rec.name) = rl)
          res

    val layouts = schema.records.foldLeft[Either[String, Vector[RecordLayout]]](Right(Vector.empty)) { (acc, rec) =>
      acc.flatMap(vec => solveRecord(rec).map(rl => vec :+ rl))
    }
    layouts.map(ls => TargetLayoutReport(target.name, target.dataModel, target.endianness, ls))

  def solveAll(sourceName: String, schema: HeaderSchema, targets: Vector[AbiTarget]): Either[String, LayoutReport] =
    targets
      .foldLeft[Either[String, Vector[TargetLayoutReport]]](Right(Vector.empty)) { (acc, t) =>
        acc.flatMap(vec => solve(schema, t).map(r => vec :+ r))
      }
      .map(rs => LayoutReport(1, sourceName, rs))

  def encodeReport(report: LayoutReport): Json =
    Json.Obj(
      Vector(
        "schemaVersion" -> Json.Num(report.schemaVersion.toDouble),
        "sourceName" -> Json.Str(report.sourceName),
        "targets" -> Json.Arr(
          report.targets.map { tr =>
            Json.Obj(
              Vector(
                "target" -> Json.Str(tr.target),
                "dataModel" -> Json.Str(tr.dataModel),
                "endianness" -> Json.Str(tr.endianness),
                "records" -> Json.Arr(tr.records.map(encodeRecord))
              )
            )
          }
        )
      )
    )

  private def encodeRecord(r: RecordLayout): Json =
    Json.Obj(
      Vector(
        "name" -> Json.Str(r.name),
        "isUnion" -> Json.Bool(r.isUnion),
        "target" -> Json.Str(r.target),
        "dataModel" -> Json.Str(r.dataModel),
        "endianness" -> Json.Str(r.endianness),
        "size" -> Json.Num(r.size.toDouble),
        "align" -> Json.Num(r.align.toDouble),
        "internalPadding" -> Json.Num(r.internalPadding.toDouble),
        "tailPadding" -> Json.Num(r.tailPadding.toDouble),
        "totalPadding" -> Json.Num(r.totalPadding.toDouble),
        "efficiencyPct" -> Json.Num(r.efficiencyPct),
        "optimalSize" -> Json.Num(r.optimalSize.toDouble),
        "bytesSaveable" -> Json.Num(r.bytesSaveable.toDouble),
        "optimalFieldOrder" -> Json.Arr(r.optimalFieldOrder.map(Json.Str(_))),
        "packed" -> Json.Bool(r.packed),
        "fields" -> Json.Arr(
          r.fields.map { f =>
            Json.Obj(
              Vector(
                "name" -> Json.Str(f.name),
                "typeName" -> Json.Str(f.typeName),
                "primitiveKind" -> Json.Str(f.primitiveKind),
                "offset" -> Json.Num(f.offset.toDouble),
                "size" -> Json.Num(f.size.toDouble),
                "align" -> Json.Num(f.align.toDouble),
                "paddingBefore" -> Json.Num(f.paddingBefore.toDouble),
                "arrayLen" -> Json.Num(f.arrayLen.toDouble)
              )
            )
          }
        )
      )
    )
