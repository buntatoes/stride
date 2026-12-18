package stride

import scala.collection.mutable

enum TypeRef:
  case Primitive(canonical: String)
  case Pointer(target: String)
  case Named(name: String)
  case FixedArray(elem: TypeRef, count: Int)

final case class FieldDecl(
    name: String,
    typeRef: TypeRef,
    displayType: String,
    explicitAlign: Option[Int] = None
)

final case class RecordDecl(
    name: String,
    isUnion: Boolean,
    fields: Vector[FieldDecl],
    packAlign: Option[Int] = None,
    explicitAlign: Option[Int] = None
)

final case class HeaderSchema(
    records: Vector[RecordDecl],
    typedefs: Map[String, TypeRef]
)

object HeaderParser:
  private enum Tok:
    case Ident(v: String)
    case Num(v: Long)
    case Sym(c: Char)
    case PragmaPack(action: String, value: Option[Int])

  def parse(source: String): Either[String, HeaderSchema] =
    val tokens = tokenize(source)
    parseTokens(tokens)

  private def stripComments(src: String): String =
    val sb = new StringBuilder(src.length)
    var i = 0
    val n = src.length
    while i < n do
      if i + 1 < n && src.charAt(i) == '/' && src.charAt(i + 1) == '/' then
        i += 2
        while i < n && src.charAt(i) != '\n' do i += 1
      else if i + 1 < n && src.charAt(i) == '/' && src.charAt(i + 1) == '*' then
        i += 2
        while i + 1 < n && !(src.charAt(i) == '*' && src.charAt(i + 1) == '/') do
          if src.charAt(i) == '\n' then sb.append('\n')
          i += 1
        i = math.min(n, i + 2)
      else
        sb.append(src.charAt(i))
        i += 1
    sb.toString

  private def tokenize(raw: String): Vector[Tok] =
    val clean = stripComments(raw)
    val out = mutable.ArrayBuffer.empty[Tok]
    for line <- clean.linesIterator do
      val trimmed = line.trim
      if trimmed.startsWith("#") then
        parsePragmaLine(trimmed).foreach(out += _)
      else
        var i = 0
        val n = trimmed.length
        while i < n do
          val c = trimmed.charAt(i)
          if c.isWhitespace then i += 1
          else if c.isLetter || c == '_' then
            val start = i
            while i < n && (trimmed.charAt(i).isLetterOrDigit || trimmed.charAt(i) == '_') do i += 1
            out += Tok.Ident(trimmed.substring(start, i))
          else if c.isDigit then
            val start = i
            if c == '0' && i + 1 < n && (trimmed.charAt(i + 1) == 'x' || trimmed.charAt(i + 1) == 'X') then
              i += 2
              while i < n && isHexDigit(trimmed.charAt(i)) do i += 1
              out += Tok.Num(java.lang.Long.parseLong(trimmed.substring(start + 2, i), 16))
            else
              while i < n && trimmed.charAt(i).isDigit do i += 1
              out += Tok.Num(trimmed.substring(start, i).toLong)
          else if "{};,[]()*:=@".indexOf(c) >= 0 then
            out += Tok.Sym(c)
            i += 1
          else
            i += 1
    out.toVector

  private def isHexDigit(c: Char): Boolean =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

  private def parsePragmaLine(line: String): Option[Tok.PragmaPack] =
    val packRe = """^#\s*pragma\s+pack\s*\(([^)]*)\).*""".r
    line match
      case packRe(inner) =>
        val parts = inner.split(",").map(_.trim).filter(_.nonEmpty).toList
        parts match
          case Nil                                    => Some(Tok.PragmaPack("reset", None))
          case List("pop")                            => Some(Tok.PragmaPack("pop", None))
          case List("push")                           => Some(Tok.PragmaPack("push", None))
          case List("push", num) if num.forall(_.isDigit) => Some(Tok.PragmaPack("push", Some(num.toInt)))
          case List(num) if num.forall(_.isDigit)     => Some(Tok.PragmaPack("set", Some(num.toInt)))
          case _                                      => None
      case _ => None

  private def parseTokens(tokens: Vector[Tok]): Either[String, HeaderSchema] =
    var pos = 0
    val len = tokens.length
    val packStack = mutable.Stack[Option[Int]]()
    var currentPack: Option[Int] = None
    val records = mutable.ArrayBuffer.empty[RecordDecl]
    val typedefs = mutable.Map.empty[String, TypeRef]

    def peek(offset: Int = 0): Option[Tok] =
      if pos + offset < len then Some(tokens(pos + offset)) else None

    def next(): Tok =
      val t = tokens(pos)
      pos += 1
      t

    def skipBalanced(open: Char, close: Char): Unit =
      if peek().contains(Tok.Sym(open)) then
        next()
        var depth = 1
        while pos < len && depth > 0 do
          next() match
            case Tok.Sym(c) if c == open  => depth += 1
            case Tok.Sym(c) if c == close => depth -= 1
            case _                        => ()

    def parseAttributes(): (Option[Int], Option[Int]) =
      var packed: Option[Int] = None
      var aligned: Option[Int] = None
      var cont = true
      while cont && pos < len do
        peek() match
          case Some(Tok.Ident("__attribute__")) =>
            next()
            if peek().contains(Tok.Sym('(')) then
              next()
              if peek().contains(Tok.Sym('(')) then next()
              var depth = 2
              while pos < len && depth > 0 do
                next() match
                  case Tok.Ident("packed") | Tok.Ident("__packed__") => packed = Some(1)
                  case Tok.Ident("aligned") | Tok.Ident("__aligned__") =>
                    if peek().contains(Tok.Sym('(')) then
                      next()
                      peek() match
                        case Some(Tok.Num(n)) => aligned = Some(n.toInt); next()
                        case _                => ()
                      if peek().contains(Tok.Sym(')')) then next()
                  case Tok.Sym('(') => depth += 1
                  case Tok.Sym(')') => depth -= 1
                  case _            => ()
          case Some(Tok.Ident("_Alignas")) | Some(Tok.Ident("alignas")) =>
            next()
            if peek().contains(Tok.Sym('(')) then
              next()
              peek() match
                case Some(Tok.Num(n)) => aligned = Some(n.toInt); next()
                case _                => ()
              if peek().contains(Tok.Sym(')')) then next()
          case Some(Tok.Sym('@')) =>
            next()
            peek() match
              case Some(Tok.Ident("packed")) =>
                next(); packed = Some(1)
              case Some(Tok.Ident("align")) =>
                next()
                if peek().contains(Tok.Sym('(')) then
                  next()
                  peek() match
                    case Some(Tok.Num(n)) => aligned = Some(n.toInt); next()
                    case _                => ()
                  if peek().contains(Tok.Sym(')')) then next()
              case _ => ()
          case _ => cont = false
      (packed, aligned)

    def normalizeBaseType(words: Vector[String]): (TypeRef, String) =
      val filtered = words.filterNot(w => w == "const" || w == "volatile" || w == "restrict" || w == "struct" || w == "union" || w == "enum")
      val joined = filtered.mkString(" ")
      val primOpt = joined match
        case "char" | "signed char" | "int8_t" | "i8"               => Some("i8")
        case "unsigned char" | "uint8_t" | "u8"                     => Some("u8")
        case "bool" | "_Bool"                                       => Some("bool")
        case "short" | "short int" | "signed short" | "int16_t" | "i16" => Some("i16")
        case "unsigned short" | "unsigned short int" | "uint16_t" | "u16" => Some("u16")
        case "int" | "signed" | "signed int" | "int32_t" | "i32"    => Some("i32")
        case "unsigned" | "unsigned int" | "uint32_t" | "u32"       => Some("u32")
        case "long" | "long int" | "signed long" | "signed long int" => Some("long")
        case "unsigned long" | "unsigned long int"                  => Some("ulong")
        case "long long" | "long long int" | "signed long long" | "int64_t" | "i64" => Some("i64")
        case "unsigned long long" | "unsigned long long int" | "uint64_t" | "u64"   => Some("u64")
        case "size_t" | "uintptr_t" | "usize"                       => Some("usize")
        case "ssize_t" | "ptrdiff_t" | "intptr_t" | "isize"         => Some("isize")
        case "float" | "f32"                                        => Some("f32")
        case "double" | "f64"                                       => Some("f64")
        case "long double"                                          => Some("long_double")
        case "void"                                                 => Some("void")
        case _                                                      => None

      primOpt match
        case Some(p) => (TypeRef.Primitive(p), if joined.nonEmpty then joined else p)
        case None =>
          val typeName = filtered.lastOption.getOrElse("int32_t")
          (TypeRef.Named(typeName), typeName)

    def parseFieldDecl(): Either[String, Vector[FieldDecl]] =
      val (_, preAlign) = parseAttributes()
      val typeWords = mutable.ArrayBuffer.empty[String]
      var ptrDepth = 0
      var fnPtrName: Option[String] = None

      // Collect type specifiers up to declarator name
      var readingType = true
      while readingType && pos < len do
        peek() match
          case Some(Tok.Sym('*')) =>
            ptrDepth += 1; next()
          case Some(Tok.Sym('(')) =>
            // Function pointer: ret (*name)(args)
            next()
            if peek().contains(Tok.Sym('*')) then next()
            peek() match
              case Some(Tok.Ident(nm)) => fnPtrName = Some(nm); next()
              case _                   => ()
            if peek().contains(Tok.Sym(')')) then next()
            skipBalanced('(', ')')
            ptrDepth = math.max(1, ptrDepth)
            readingType = false
          case Some(Tok.Ident(w)) =>
            val isTypeKeyword = Set(
              "const", "volatile", "restrict", "unsigned", "signed",
              "char", "short", "int", "long", "float", "double", "void", "bool", "_Bool",
              "struct", "union", "enum"
            ).contains(w)
            // If we already have type words and this identifier is followed by ';', '[', ',', or ':', it is the field name
            val lookNext = peek(1)
            val isFieldName =
              typeWords.nonEmpty && !isTypeKeyword && (
                lookNext.contains(Tok.Sym(';')) ||
                  lookNext.contains(Tok.Sym('[')) ||
                  lookNext.contains(Tok.Sym(',')) ||
                  lookNext.contains(Tok.Sym(':')) ||
                  lookNext.contains(Tok.Ident("__attribute__")) ||
                  ptrDepth > 0
              )
            if isFieldName then readingType = false
            else
              typeWords += w
              next()
          case _ => readingType = false

      if fnPtrName.isDefined then
        while pos < len && !peek().contains(Tok.Sym(';')) do next()
        if peek().contains(Tok.Sym(';')) then next()
        val display = s"${typeWords.mkString(" ")} (*)(...)"
        return Right(Vector(FieldDecl(fnPtrName.get, TypeRef.Pointer("fn"), display, preAlign)))

      val (baseRef, baseDisplay) = normalizeBaseType(typeWords.toVector)
      val outFields = mutable.ArrayBuffer.empty[FieldDecl]

      var moreNames = true
      var firstPtr = ptrDepth
      while moreNames && pos < len do
        var localPtr = firstPtr
        firstPtr = 0
        while peek().contains(Tok.Sym('*')) do
          localPtr += 1; next()
        val fieldName = peek() match
          case Some(Tok.Ident(nm)) => next(); nm
          case _                   => ""

        val dims = mutable.ArrayBuffer.empty[Int]
        while peek().contains(Tok.Sym('[')) do
          next()
          peek() match
            case Some(Tok.Num(cnt)) => dims += cnt.toInt; next()
            case _                  => dims += 0
          while pos < len && !peek().contains(Tok.Sym(']')) do next()
          if peek().contains(Tok.Sym(']')) then next()

        // Skip bitfield width if present (e.g. `: 4`)
        if peek().contains(Tok.Sym(':')) then
          next()
          if peek().exists(_.isInstanceOf[Tok.Num]) then next()

        val (_, postAlign) = parseAttributes()
        val finalAlign = postAlign.orElse(preAlign)

        if fieldName.nonEmpty then
          val ptrRef =
            if localPtr > 0 then TypeRef.Pointer(baseDisplay)
            else baseRef
          val fullRef = dims.foldRight(ptrRef)((cnt, acc) => TypeRef.FixedArray(acc, cnt))
          val ptrStr = if localPtr > 0 then "*" * localPtr else ""
          val dimStr = dims.map(d => s"[$d]").mkString
          val disp = s"$baseDisplay$ptrStr$dimStr"
          outFields += FieldDecl(fieldName, fullRef, disp, finalAlign)

        peek() match
          case Some(Tok.Sym(',')) => next()
          case Some(Tok.Sym(';')) => next(); moreNames = false
          case _                  => moreNames = false

      Right(outFields.toVector)

    def parseRecordBody(isUnion: Boolean, tagOpt: Option[String], isTypedef: Boolean, prePack: Option[Int], preAlign: Option[Int]): Either[String, Unit] =
      if !peek().contains(Tok.Sym('{')) then
        return Left("Expected '{' for struct/union body")
      next() // '{'
      val fields = mutable.ArrayBuffer.empty[FieldDecl]
      while pos < len && !peek().contains(Tok.Sym('}')) do
        peek() match
          case Some(Tok.PragmaPack(act, v)) =>
            next()
            act match
              case "push"  => packStack.push(currentPack); v.foreach(x => currentPack = Some(x))
              case "pop"   => currentPack = if packStack.nonEmpty then packStack.pop() else None
              case "set"   => currentPack = v
              case "reset" => currentPack = None
              case _       => ()
          case Some(Tok.Sym(';')) => next()
          case _ =>
            parseFieldDecl() match
              case Left(err) => return Left(err)
              case Right(fs) => fields ++= fs
      if peek().contains(Tok.Sym('}')) then next()
      val (postPack, postAlign) = parseAttributes()
      val aliasOpt =
        if isTypedef then
          peek() match
            case Some(Tok.Ident(nm)) => next(); Some(nm)
            case _                   => None
        else None
      val (postPack2, postAlign2) = parseAttributes()
      if peek().contains(Tok.Sym(';')) then next()

      val name = aliasOpt.orElse(tagOpt).getOrElse(s"anonymous_${records.size}")
      val effPack = postPack2.orElse(postPack).orElse(prePack).orElse(currentPack)
      val effAlign = postAlign2.orElse(postAlign).orElse(preAlign)
      records += RecordDecl(name, isUnion, fields.toVector, effPack, effAlign)
      // If both tag and typedef alias exist and differ, register tag as typedef to canonical name
      (tagOpt, aliasOpt) match
        case (Some(tag), Some(alias)) if tag != alias =>
          typedefs(tag) = TypeRef.Named(alias)
        case _ => ()
      Right(())

    while pos < len do
      val (prePack, preAlign) = parseAttributes()
      peek() match
        case None => ()
        case Some(Tok.PragmaPack(act, v)) =>
          next()
          act match
            case "push"  => packStack.push(currentPack); v.foreach(x => currentPack = Some(x))
            case "pop"   => currentPack = if packStack.nonEmpty then packStack.pop() else None
            case "set"   => currentPack = v
            case "reset" => currentPack = None
            case _       => ()
        case Some(Tok.Ident("extern")) =>
          next()
          if peek().contains(Tok.Ident("C")) then next()
          if peek().contains(Tok.Sym('{')) then next()
        case Some(Tok.Sym('}')) | Some(Tok.Sym(';')) =>
          next()
        case Some(Tok.Ident("typedef")) =>
          next()
          val (tpPack, tpAlign) = parseAttributes()
          val mergedPack = tpPack.orElse(prePack)
          val mergedAlign = tpAlign.orElse(preAlign)
          peek() match
            case Some(Tok.Ident("struct")) | Some(Tok.Ident("union")) =>
              val isUnion = next() == Tok.Ident("union")
              val (midPack, midAlign) = parseAttributes()
              val tagOpt = peek() match
                case Some(Tok.Ident(nm)) if peek(1).contains(Tok.Sym('{')) => next(); Some(nm)
                case _                                                     => None
              if peek().contains(Tok.Sym('{')) then
                parseRecordBody(isUnion, tagOpt, isTypedef = true, midPack.orElse(mergedPack), midAlign.orElse(mergedAlign)) match
                  case Left(err) => return Left(err)
                  case Right(_)  => ()
              else
                // Forward typedef: typedef struct Foo Bar;
                val parts = mutable.ArrayBuffer.empty[String]
                while pos < len && !peek().contains(Tok.Sym(';')) do
                  next() match
                    case Tok.Ident(w) => parts += w
                    case _            => ()
                if peek().contains(Tok.Sym(';')) then next()
                if parts.length >= 2 then
                  typedefs(parts.last) = TypeRef.Named(parts.head)
            case Some(Tok.Ident("enum")) =>
              next()
              if peek().exists(_.isInstanceOf[Tok.Ident]) && peek(1).contains(Tok.Sym('{')) then next()
              skipBalanced('{', '}')
              peek() match
                case Some(Tok.Ident(alias)) =>
                  next()
                  typedefs(alias) = TypeRef.Primitive("i32")
                case _ => ()
              if peek().contains(Tok.Sym(';')) then next()
            case _ =>
              val parts = mutable.ArrayBuffer.empty[String]
              var ptrs = 0
              while pos < len && !peek().contains(Tok.Sym(';')) do
                next() match
                  case Tok.Ident(w) => parts += w
                  case Tok.Sym('*') => ptrs += 1
                  case _            => ()
              if peek().contains(Tok.Sym(';')) then next()
              if parts.length >= 2 then
                val alias = parts.last
                val baseWords = parts.dropRight(1).toVector
                val (ref, disp) = normalizeBaseType(baseWords)
                typedefs(alias) = if ptrs > 0 then TypeRef.Pointer(disp) else ref
        case Some(Tok.Ident("struct")) | Some(Tok.Ident("union")) =>
          val isUnion = next() == Tok.Ident("union")
          val (midPack, midAlign) = parseAttributes()
          val tagOpt = peek() match
            case Some(Tok.Ident(nm)) => next(); Some(nm)
            case _                   => None
          if peek().contains(Tok.Sym('{')) then
            parseRecordBody(isUnion, tagOpt, isTypedef = false, midPack.orElse(prePack), midAlign.orElse(preAlign)) match
              case Left(err) => return Left(err)
              case Right(_)  => ()
          else
            while pos < len && !peek().contains(Tok.Sym(';')) do next()
            if peek().contains(Tok.Sym(';')) then next()
        case Some(Tok.Ident("enum")) =>
          next()
          val tagOpt = peek() match
            case Some(Tok.Ident(nm)) => next(); Some(nm)
            case _                   => None
          skipBalanced('{', '}')
          if peek().contains(Tok.Sym(';')) then next()
          tagOpt.foreach(t => typedefs(t) = TypeRef.Primitive("i32"))
        case _ =>
          next()

    Right(HeaderSchema(records.toVector, typedefs.toMap))
