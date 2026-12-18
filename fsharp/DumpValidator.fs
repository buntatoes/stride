namespace Stride

open System
open System.Buffers.Binary

type DecodedField = {
    Name: string
    TypeName: string
    Offset: int<byte>
    Size: int<byte>
    RawHex: string
    ValueText: string
}

type PaddingLeak = {
    Offset: int<byte>
    Value: uint8
    Kind: string
}

type DumpValidationResult = {
    RecordName: string
    Target: string
    ExpectedSize: int<byte>
    ActualSize: int<byte>
    SizeMatched: bool
    DecodedFields: DecodedField array
    PaddingLeaks: PaddingLeak array
}

module DumpValidator =
    let parseHex (raw: string) : Result<uint8 array, string> =
        let cleaned =
            raw.Replace("0x", "").Replace("0X", "")
            |> Seq.filter (fun c -> not (Char.IsWhiteSpace c || c = ':' || c = ',' || c = '-' || c = '_'))
            |> Seq.toArray
            |> String
        if cleaned.Length % 2 <> 0 then
            Error (sprintf "Hex input must have an even number of hex digits (got %d)" cleaned.Length)
        else
            try
                let out = Array.zeroCreate<uint8> (cleaned.Length / 2)
                for i = 0 to out.Length - 1 do
                    out[i] <- Convert.ToByte(cleaned.Substring(i * 2, 2), 16)
                Ok out
            with ex ->
                Error (sprintf "Invalid hex byte sequence: %s" ex.Message)

    let private toHex (span: ReadOnlySpan<uint8>) : string =
        let chars = Array.zeroCreate<char> (span.Length * 2)
        let hexDigits = "0123456789abcdef"
        for i = 0 to span.Length - 1 do
            let b = int span[i]
            chars[i * 2] <- hexDigits[b >>> 4]
            chars[i * 2 + 1] <- hexDigits[b &&& 0xF]
        String(chars)

    let private decodeFieldValue (kind: string) (littleEndian: bool) (span: ReadOnlySpan<uint8>) : string =
        let le = littleEndian
        match kind, span.Length with
        | "u8", 1 -> sprintf "%u (0x%02x)" span[0] span[0]
        | "i8", 1 -> sprintf "%d" (sbyte span[0])
        | "bool", 1 ->
            if span[0] = 0uy then "false"
            elif span[0] = 1uy then "true"
            else sprintf "INVALID_BOOL(0x%02x)" span[0]
        | "u16", 2 ->
            let v = if le then BinaryPrimitives.ReadUInt16LittleEndian(span) else BinaryPrimitives.ReadUInt16BigEndian(span)
            sprintf "%u (0x%04x)" v v
        | "i16", 2 ->
            let v = if le then BinaryPrimitives.ReadInt16LittleEndian(span) else BinaryPrimitives.ReadInt16BigEndian(span)
            sprintf "%d" v
        | ("u32" | "ulong" | "usize" | "ptr32"), 4 ->
            let v = if le then BinaryPrimitives.ReadUInt32LittleEndian(span) else BinaryPrimitives.ReadUInt32BigEndian(span)
            sprintf "%u (0x%08x)" v v
        | ("i32" | "long" | "isize"), 4 ->
            let v = if le then BinaryPrimitives.ReadInt32LittleEndian(span) else BinaryPrimitives.ReadInt32BigEndian(span)
            sprintf "%d" v
        | ("u64" | "ulong" | "usize" | "ptr64"), 8 ->
            let v = if le then BinaryPrimitives.ReadUInt64LittleEndian(span) else BinaryPrimitives.ReadUInt64BigEndian(span)
            sprintf "%u (0x%016x)" v v
        | ("i64" | "long" | "isize"), 8 ->
            let v = if le then BinaryPrimitives.ReadInt64LittleEndian(span) else BinaryPrimitives.ReadInt64BigEndian(span)
            sprintf "%d" v
        | "f32", 4 ->
            let v = if le then BinaryPrimitives.ReadSingleLittleEndian(span) else BinaryPrimitives.ReadSingleBigEndian(span)
            sprintf "%.6g" v
        | "f64", 8 ->
            let v = if le then BinaryPrimitives.ReadDoubleLittleEndian(span) else BinaryPrimitives.ReadDoubleBigEndian(span)
            sprintf "%.12g" v
        | _ -> sprintf "bytes[%d] 0x%s" span.Length (toHex span)

    let validate (recLayout: RecordLayout) (bytes: uint8 array) : DumpValidationResult =
        let le = recLayout.Endianness.Equals("little", StringComparison.OrdinalIgnoreCase)
        let decoded =
            recLayout.Fields
            |> Array.map (fun f ->
                let off = int f.Offset
                let sz = int f.Size
                if off + sz <= bytes.Length then
                    let sp = ReadOnlySpan<uint8>(bytes, off, sz)
                    {
                        Name = f.Name
                        TypeName = f.TypeName
                        Offset = f.Offset
                        Size = f.Size
                        RawHex = toHex sp
                        ValueText = decodeFieldValue f.PrimitiveKind le sp
                    }
                else
                    {
                        Name = f.Name
                        TypeName = f.TypeName
                        Offset = f.Offset
                        Size = f.Size
                        RawHex = "<truncated>"
                        ValueText = "<out of bounds>"
                    })

        let cellMap = JsonLoader.buildByteMap recLayout
        let leaks = ResizeArray<PaddingLeak>()
        let inspectLen = min cellMap.Length bytes.Length
        for i = 0 to inspectLen - 1 do
            match cellMap[i] with
            | InternalPadCell when bytes[i] <> 0uy ->
                leaks.Add({ Offset = i * 1<byte>; Value = bytes[i]; Kind = "internal padding" })
            | TailPadCell when bytes[i] <> 0uy ->
                leaks.Add({ Offset = i * 1<byte>; Value = bytes[i]; Kind = "tail padding" })
            | _ -> ()

        {
            RecordName = recLayout.Name
            Target = recLayout.Target
            ExpectedSize = recLayout.Size
            ActualSize = bytes.Length * 1<byte>
            SizeMatched = bytes.Length = int recLayout.Size
            DecodedFields = decoded
            PaddingLeaks = leaks.ToArray()
        }
