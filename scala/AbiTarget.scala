package stride

final case class AbiTarget(
    name: String,
    dataModel: String,
    endianness: String,
    pointerSize: Int,
    pointerAlign: Int,
    longSize: Int,
    longAlign: Int,
    i64Align: Int,
    doubleAlign: Int,
    longDoubleSize: Int,
    longDoubleAlign: Int
)

object AbiTarget:
  val X86_64SysV: AbiTarget = AbiTarget(
    name = "x86_64-sysv",
    dataModel = "LP64",
    endianness = "little",
    pointerSize = 8,
    pointerAlign = 8,
    longSize = 8,
    longAlign = 8,
    i64Align = 8,
    doubleAlign = 8,
    longDoubleSize = 16,
    longDoubleAlign = 16
  )

  val X86_64Msvc: AbiTarget = AbiTarget(
    name = "x86_64-msvc",
    dataModel = "LLP64",
    endianness = "little",
    pointerSize = 8,
    pointerAlign = 8,
    longSize = 4,
    longAlign = 4,
    i64Align = 8,
    doubleAlign = 8,
    longDoubleSize = 8,
    longDoubleAlign = 8
  )

  val Aarch64Aapcs: AbiTarget = AbiTarget(
    name = "aarch64-aapcs",
    dataModel = "LP64",
    endianness = "little",
    pointerSize = 8,
    pointerAlign = 8,
    longSize = 8,
    longAlign = 8,
    i64Align = 8,
    doubleAlign = 8,
    longDoubleSize = 16,
    longDoubleAlign = 16
  )

  val I386SysV: AbiTarget = AbiTarget(
    name = "i386-sysv",
    dataModel = "ILP32",
    endianness = "little",
    pointerSize = 4,
    pointerAlign = 4,
    longSize = 4,
    longAlign = 4,
    i64Align = 4,
    doubleAlign = 4,
    longDoubleSize = 12,
    longDoubleAlign = 4
  )

  val I386Msvc: AbiTarget = AbiTarget(
    name = "i386-msvc",
    dataModel = "ILP32",
    endianness = "little",
    pointerSize = 4,
    pointerAlign = 4,
    longSize = 4,
    longAlign = 4,
    i64Align = 8,
    doubleAlign = 8,
    longDoubleSize = 8,
    longDoubleAlign = 8
  )

  val Wasm32: AbiTarget = AbiTarget(
    name = "wasm32",
    dataModel = "ILP32",
    endianness = "little",
    pointerSize = 4,
    pointerAlign = 4,
    longSize = 4,
    longAlign = 4,
    i64Align = 8,
    doubleAlign = 8,
    longDoubleSize = 16,
    longDoubleAlign = 16
  )

  val all: Vector[AbiTarget] = Vector(
    X86_64SysV,
    X86_64Msvc,
    Aarch64Aapcs,
    I386SysV,
    I386Msvc,
    Wasm32
  )

  val defaultTargets: Vector[AbiTarget] = Vector(X86_64SysV, X86_64Msvc, Aarch64Aapcs)

  def byName(raw: String): Option[AbiTarget] =
    all.find(_.name.equalsIgnoreCase(raw.trim))
