namespace Stride

open System

module Tests =
    let mutable private passed = 0
    let mutable private failed = 0

    let private check (name: string) (cond: bool) (detail: string) =
        if cond then
            passed <- passed + 1
            printfn "  PASS %s" name
        else
            failed <- failed + 1
            printfn "  FAIL %s%s" name (if String.IsNullOrEmpty detail then "" else ": " + detail)

    let runAll () : int =
        passed <- 0
        failed <- 0

        check "units bytesToBits" (Units.bytesToBits 4<byte> = 32<bit>) ""
        check "units isAligned" (Units.isAligned 16<byte> 8<byte> && not (Units.isAligned 12<byte> 8<byte>)) ""

        let sampleRec = {
            Name = "Packet"
            IsUnion = false
            Target = "x86_64-sysv"
            DataModel = "LP64"
            Endianness = "little"
            Size = 16<byte>
            Align = 8<byte>
            InternalPadding = 3<byte>
            TailPadding = 0<byte>
            TotalPadding = 3<byte>
            EfficiencyPct = 81.25
            OptimalSize = 16<byte>
            BytesSaveable = 0<byte>
            OptimalFieldOrder = [| "seq"; "len"; "tag" |]
            Packed = false
            Fields = [|
                { Name = "tag"; TypeName = "uint8_t"; PrimitiveKind = "u8"; Offset = 0<byte>; Size = 1<byte>; Align = 1<byte>; PaddingBefore = 0<byte>; ArrayLen = 1 }
                { Name = "len"; TypeName = "uint32_t"; PrimitiveKind = "u32"; Offset = 4<byte>; Size = 4<byte>; Align = 4<byte>; PaddingBefore = 3<byte>; ArrayLen = 1 }
                { Name = "seq"; TypeName = "uint64_t"; PrimitiveKind = "u64"; Offset = 8<byte>; Size = 8<byte>; Align = 8<byte>; PaddingBefore = 0<byte>; ArrayLen = 1 }
            |]
        }

        // Clean buffer (zeroed padding at offsets 1..3): tag=0x2a, len=256 (00 01 00 00), seq=1 (01 00...)
        let cleanHex = "2a 00 00 00  00 01 00 00  01 00 00 00 00 00 00 00"
        match DumpValidator.parseHex cleanHex with
        | Error e -> check "parse clean hex" false e
        | Ok bytes ->
            let res = DumpValidator.validate sampleRec bytes
            check "clean dump size matches" res.SizeMatched ""
            check "clean dump has 0 padding leaks" (res.PaddingLeaks.Length = 0) ""
            check "clean dump decodes tag=42" (res.DecodedFields[0].ValueText.StartsWith("42 ")) res.DecodedFields[0].ValueText
            check "clean dump decodes len=256" (res.DecodedFields[1].ValueText.StartsWith("256 ")) res.DecodedFields[1].ValueText
            check "clean dump decodes seq=1" (res.DecodedFields[2].ValueText.StartsWith("1 ")) res.DecodedFields[2].ValueText

        // Leaky buffer: non-zero byte 0xde at internal padding offset 2
        let leakyHex = "2a 00 de 00  00 01 00 00  01 00 00 00 00 00 00 00"
        match DumpValidator.parseHex leakyHex with
        | Error e -> check "parse leaky hex" false e
        | Ok bytes ->
            let res = DumpValidator.validate sampleRec bytes
            check "leaky dump detects padding byte at +2" (res.PaddingLeaks.Length = 1 && res.PaddingLeaks[0].Offset = 2<byte> && res.PaddingLeaks[0].Value = 0xdeuy) ""

        // Codegen checks
        let tl = { Target = "x86_64-sysv"; DataModel = "LP64"; Endianness = "little"; Records = [| sampleRec |] }
        let c11 = Codegen.generateC11 tl
        let rust = Codegen.generateRust tl
        let fs = Codegen.generateFSharp tl
        let h = Codegen.generateH tl
        check "codegen c11 static_assert" (c11.Contains("_Static_assert(sizeof(struct Packet) == 16") && c11.Contains("offsetof(struct Packet, seq) == 8")) ""
        check "codegen rust offset_of" (rust.Contains("offset_of!(Packet, seq) == 8")) ""
        check "codegen fsharp FieldOffset" (fs.Contains("[<FieldOffset(8)>] val mutable seq: uint64")) ""
        check "codegen h constants" (h.Contains("const packet_off_seq: Usize = 8")) ""

        // SVG byte-map check
        let svg = ByteMapSvg.renderRecordSvg sampleRec
        check "svg renders valid byte-map" (svg.StartsWith("<svg") && svg.Contains("PAD") && svg.EndsWith("</svg>")) ""

        printfn "stride F# tests: %d passed, %d failed" passed failed
        if failed > 0 then 1 else 0
