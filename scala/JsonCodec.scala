package stride

import scala.collection.mutable

enum Json:
  case Obj(fields: Vector[(String, Json)])
  case Arr(items: Vector[Json])
  case Str(value: String)
  case Num(value: Double)
  case Bool(value: Boolean)
  case Null

object JsonCodec:
  def stringify(json: Json, pretty: Boolean = true): String =
    val sb = new StringBuilder
    write(json, sb, if pretty then 0 else -1)
    sb.toString

  private def write(j: Json, sb: StringBuilder, indent: Int): Unit =
    val pretty = indent >= 0
    j match
      case Json.Null    => sb.append("null")
      case Json.Bool(b) => sb.append(if b then "true" else "false")
      case Json.Num(d) =>
        if d.isWhole && d >= Long.MinValue.toDouble && d <= Long.MaxValue.toDouble then
          sb.append(d.toLong.toString)
        else sb.append(d.toString)
      case Json.Str(s) => writeEscaped(s, sb)
      case Json.Arr(items) =>
        if items.isEmpty then sb.append("[]")
        else
          sb.append("[")
          items.zipWithIndex.foreach { (item, idx) =>
            if idx > 0 then sb.append(",")
            if pretty then sb.append("\n").append("  " * (indent + 1))
            write(item, sb, if pretty then indent + 1 else -1)
          }
          if pretty then sb.append("\n").append("  " * indent)
          sb.append("]")
      case Json.Obj(fields) =>
        if fields.isEmpty then sb.append("{}")
        else
          sb.append("{")
          fields.zipWithIndex.foreach { case ((k, v), idx) =>
            if idx > 0 then sb.append(",")
            if pretty then sb.append("\n").append("  " * (indent + 1))
            writeEscaped(k, sb)
            sb.append(if pretty then ": " else ":")
            write(v, sb, if pretty then indent + 1 else -1)
          }
          if pretty then sb.append("\n").append("  " * indent)
          sb.append("}")

  private def writeEscaped(s: String, sb: StringBuilder): Unit =
    sb.append('"')
    var i = 0
    while i < s.length do
      s.charAt(i) match
        case '"'  => sb.append("\\\"")
        case '\\' => sb.append("\\\\")
        case '\n' => sb.append("\\n")
        case '\r' => sb.append("\\r")
        case '\t' => sb.append("\\t")
        case c if c < 0x20 => sb.append(f"\\u${c.toInt}%04x")
        case c    => sb.append(c)
      i += 1
    sb.append('"')
