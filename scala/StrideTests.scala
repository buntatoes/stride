package stride

object StrideTests:
  private var passed = 0
  private var failed = 0

  private def check(name: String, cond: Boolean, detail: String = ""): Unit =
    if cond then
      passed += 1
      println(s"  PASS $name")
    else
      failed += 1
      println(s"  FAIL $name${if detail.nonEmpty then s": $detail" else ""}")

  def main(args: Array[String]): Unit =
    testBasicPaddingAndOptimize()
    testCrossTargetLP64vsLLP64vsI386()
    testNestedPackedAndUnion()
    testAbiDiffDetection()
    println(s"stride Scala tests: $passed passed, $failed failed")
    if failed > 0 then sys.exit(1)

  private def testBasicPaddingAndOptimize(): Unit =
    val header =
      """typedef struct {
        |  uint8_t flag;
        |  uint64_t id;
        |  uint16_t tag;
        |  uint32_t count;
        |} Packet;""".stripMargin
    val schema = HeaderParser.parse(header).fold(e => throw new RuntimeException(e), identity)
    val rep = LayoutSolver.solve(schema, AbiTarget.X86_64SysV).fold(e => throw new RuntimeException(e), identity)
    val p = rep.records.head
    // flag@0 (1), pad 7, id@8 (8), tag@16 (2), pad 2, count@20 (4) => size 24, align 8
    check("Packet size=24 on x86_64-sysv", p.size == 24, s"got ${p.size}")
    check("Packet align=8", p.align == 8, s"got ${p.align}")
    check("Packet id offset=8", p.fields(1).offset == 8, s"got ${p.fields(1).offset}")
    check("Packet count offset=20", p.fields(3).offset == 20, s"got ${p.fields(3).offset}")
    // Optimal order: id(8)@0, count(4)@8, tag(2)@12, flag(1)@14 => 16B! Saves 8B!
    check("Packet optimalSize=16 (saves 8B)", p.optimalSize == 16 && p.bytesSaveable == 8, s"opt=${p.optimalSize} save=${p.bytesSaveable}")

  private def testCrossTargetLP64vsLLP64vsI386(): Unit =
    val header =
      """struct PlatformMsg {
        |  uint8_t kind;
        |  long handle;
        |  uint64_t timestamp;
        |};""".stripMargin
    val schema = HeaderParser.parse(header).fold(e => throw new RuntimeException(e), identity)
    val sysv = LayoutSolver.solve(schema, AbiTarget.X86_64SysV).toOption.get.records.head
    val msvc = LayoutSolver.solve(schema, AbiTarget.X86_64Msvc).toOption.get.records.head
    val i386s = LayoutSolver.solve(schema, AbiTarget.I386SysV).toOption.get.records.head
    val i386m = LayoutSolver.solve(schema, AbiTarget.I386Msvc).toOption.get.records.head

    // x86_64-sysv (LP64): kind@0, long@8(8), ts@16(8) => 24B
    check("PlatformMsg x86_64-sysv size=24", sysv.size == 24, s"got ${sysv.size}")
    // x86_64-msvc (LLP64): kind@0, long@4(4), ts@8(8) => 16B
    check("PlatformMsg x86_64-msvc size=16", msvc.size == 16, s"got ${msvc.size}")
    // i386-sysv: kind@0, long@4(4), ts@8(8, align 4) => 16B, align 4
    check("PlatformMsg i386-sysv size=16 align=4", i386s.size == 16 && i386s.align == 4, s"sz=${i386s.size} al=${i386s.align}")
    // i386-msvc: kind@0, long@4(4), ts@8(8, align 8) => 16B, align 8
    check("PlatformMsg i386-msvc size=16 align=8", i386m.size == 16 && i386m.align == 8, s"sz=${i386m.size} al=${i386m.align}")

  private def testNestedPackedAndUnion(): Unit =
    val header =
      """#pragma pack(push, 1)
        |struct WireHdr {
        |  uint8_t ver;
        |  uint32_t len;
        |};
        |#pragma pack(pop)
        |
        |union Payload {
        |  uint64_t u64_val;
        |  uint8_t raw[12];
        |};
        |
        |struct Envelope {
        |  struct WireHdr hdr;
        |  union Payload body;
        |};""".stripMargin
    val schema = HeaderParser.parse(header).fold(e => throw new RuntimeException(e), identity)
    val recs = LayoutSolver.solve(schema, AbiTarget.X86_64SysV).toOption.get.records
    val hdr = recs.find(_.name == "WireHdr").get
    val pay = recs.find(_.name == "Payload").get
    val env = recs.find(_.name == "Envelope").get

    check("WireHdr packed size=5 align=1", hdr.size == 5 && hdr.align == 1 && hdr.packed, s"sz=${hdr.size} al=${hdr.align}")
    check("Payload union size=16 align=8", pay.size == 16 && pay.align == 8 && pay.isUnion, s"sz=${pay.size} al=${pay.align}")
    check("Envelope size=24 body offset=8", env.size == 24 && env.fields(1).offset == 8, s"sz=${env.size} off=${env.fields(1).offset}")

  private def testAbiDiffDetection(): Unit =
    val v1 =
      """struct Frame {
        |  uint32_t magic;
        |  uint32_t flags;
        |  uint64_t seq;
        |};""".stripMargin
    val v2 =
      """struct Frame {
        |  uint32_t magic;
        |  uint16_t flags;
        |  uint64_t seq;
        |  long handle;
        |};""".stripMargin
    val r1 = LayoutSolver.solveAll("v1.h", HeaderParser.parse(v1).toOption.get, Vector(AbiTarget.X86_64SysV, AbiTarget.X86_64Msvc)).toOption.get
    val r2 = LayoutSolver.solveAll("v2.h", HeaderParser.parse(v2).toOption.get, Vector(AbiTarget.X86_64SysV, AbiTarget.X86_64Msvc)).toOption.get
    val diff = AbiDiffer.diff(r1, r2)
    check("diff detects breaking changes", diff.breakingCount >= 2, s"breaking=${diff.breakingCount}")
    check("diff detects cross-target divergence on long", diff.findings.exists(_.code == "CROSS_TARGET_DIVERGENCE"))
