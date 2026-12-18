namespace Stride

open System
open System.IO
open System.Text.Json

type FieldLayout = {
    Name: string
    TypeName: string
    PrimitiveKind: string
    Offset: int<byte>
    Size: int<byte>
    Align: int<byte>
    PaddingBefore: int<byte>
    ArrayLen: int
}

type RecordLayout = {
    Name: string
    IsUnion: bool
    Target: string
    DataModel: string
    Endianness: string
    Size: int<byte>
    Align: int<byte>
    InternalPadding: int<byte>
    TailPadding: int<byte>
    TotalPadding: int<byte>
    EfficiencyPct: float
    OptimalSize: int<byte>
    BytesSaveable: int<byte>
    OptimalFieldOrder: string array
    Packed: bool
    Fields: FieldLayout array
}

type TargetLayout = {
    Target: string
    DataModel: string
    Endianness: string
    Records: RecordLayout array
}

type LayoutReport = {
    SchemaVersion: int
    SourceName: string
    Targets: TargetLayout array
}

type AbiFinding = {
    Severity: string
    Target: string
    Record: string
    Field: string option
    Code: string
    Message: string
}

type DiffReport = {
    SchemaVersion: int
    OldSource: string
    NewSource: string
    BreakingCount: int
    WarningCount: int
    InfoCount: int
    Findings: AbiFinding array
}

type ByteCell =
    | FieldCell of fieldIdx: int * fieldName: string
    | InternalPadCell
    | TailPadCell

module JsonLoader =
    let private reqStr (el: JsonElement) (k: string) (fb: string) =
        let mutable v = Unchecked.defaultof<JsonElement>
        if el.TryGetProperty(k, &v) && v.ValueKind = JsonValueKind.String then v.GetString() else fb

    let private optStr (el: JsonElement) (k: string) =
        let mutable v = Unchecked.defaultof<JsonElement>
        if el.TryGetProperty(k, &v) && v.ValueKind = JsonValueKind.String then Some (v.GetString()) else None

    let private reqInt (el: JsonElement) (k: string) (fb: int) =
        let mutable v = Unchecked.defaultof<JsonElement>
        if el.TryGetProperty(k, &v) && v.ValueKind = JsonValueKind.Number then v.GetInt32() else fb

    let private reqFloat (el: JsonElement) (k: string) (fb: float) =
        let mutable v = Unchecked.defaultof<JsonElement>
        if el.TryGetProperty(k, &v) && v.ValueKind = JsonValueKind.Number then v.GetDouble() else fb

    let private reqBool (el: JsonElement) (k: string) (fb: bool) =
        let mutable v = Unchecked.defaultof<JsonElement>
        if el.TryGetProperty(k, &v) && (v.ValueKind = JsonValueKind.True || v.ValueKind = JsonValueKind.False) then v.GetBoolean() else fb

    let parseLayoutJson (json: string) : Result<LayoutReport, string> =
        try
            use doc = JsonDocument.Parse(json)
            let root = doc.RootElement
            let targets =
                root.GetProperty("targets").EnumerateArray()
                |> Seq.map (fun tEl ->
                    let recs =
                        tEl.GetProperty("records").EnumerateArray()
                        |> Seq.map (fun rEl ->
                            let order =
                                rEl.GetProperty("optimalFieldOrder").EnumerateArray()
                                |> Seq.map (fun x -> x.GetString())
                                |> Seq.toArray
                            let fields =
                                rEl.GetProperty("fields").EnumerateArray()
                                |> Seq.map (fun fEl -> {
                                    Name = reqStr fEl "name" ""
                                    TypeName = reqStr fEl "typeName" ""
                                    PrimitiveKind = reqStr fEl "primitiveKind" ""
                                    Offset = reqInt fEl "offset" 0 * 1<byte>
                                    Size = reqInt fEl "size" 0 * 1<byte>
                                    Align = reqInt fEl "align" 1 * 1<byte>
                                    PaddingBefore = reqInt fEl "paddingBefore" 0 * 1<byte>
                                    ArrayLen = reqInt fEl "arrayLen" 1
                                })
                                |> Seq.toArray
                            {
                                Name = reqStr rEl "name" ""
                                IsUnion = reqBool rEl "isUnion" false
                                Target = reqStr rEl "target" ""
                                DataModel = reqStr rEl "dataModel" ""
                                Endianness = reqStr rEl "endianness" "little"
                                Size = reqInt rEl "size" 0 * 1<byte>
                                Align = reqInt rEl "align" 1 * 1<byte>
                                InternalPadding = reqInt rEl "internalPadding" 0 * 1<byte>
                                TailPadding = reqInt rEl "tailPadding" 0 * 1<byte>
                                TotalPadding = reqInt rEl "totalPadding" 0 * 1<byte>
                                EfficiencyPct = reqFloat rEl "efficiencyPct" 100.0
                                OptimalSize = reqInt rEl "optimalSize" 0 * 1<byte>
                                BytesSaveable = reqInt rEl "bytesSaveable" 0 * 1<byte>
                                OptimalFieldOrder = order
                                Packed = reqBool rEl "packed" false
                                Fields = fields
                            })
                        |> Seq.toArray
                    {
                        Target = reqStr tEl "target" ""
                        DataModel = reqStr tEl "dataModel" ""
                        Endianness = reqStr tEl "endianness" "little"
                        Records = recs
                    })
                |> Seq.toArray
            Ok {
                SchemaVersion = reqInt root "schemaVersion" 1
                SourceName = reqStr root "sourceName" "unknown"
                Targets = targets
            }
        with ex ->
            Error (sprintf "Failed to parse layout JSON: %s" ex.Message)

    let loadLayoutFile (path: string) : Result<LayoutReport, string> =
        if not (File.Exists path) then Error (sprintf "Layout file not found: %s" path)
        else parseLayoutJson (File.ReadAllText path)

    let parseDiffJson (json: string) : Result<DiffReport, string> =
        try
            use doc = JsonDocument.Parse(json)
            let root = doc.RootElement
            let findings =
                root.GetProperty("findings").EnumerateArray()
                |> Seq.map (fun fEl -> {
                    Severity = reqStr fEl "severity" "INFO"
                    Target = reqStr fEl "target" ""
                    Record = reqStr fEl "record" ""
                    Field = optStr fEl "field"
                    Code = reqStr fEl "code" ""
                    Message = reqStr fEl "message" ""
                })
                |> Seq.toArray
            Ok {
                SchemaVersion = reqInt root "schemaVersion" 1
                OldSource = reqStr root "oldSource" ""
                NewSource = reqStr root "newSource" ""
                BreakingCount = reqInt root "breakingCount" 0
                WarningCount = reqInt root "warningCount" 0
                InfoCount = reqInt root "infoCount" 0
                Findings = findings
            }
        with ex ->
            Error (sprintf "Failed to parse diff JSON: %s" ex.Message)

    let loadDiffFile (path: string) : Result<DiffReport, string> =
        if not (File.Exists path) then Error (sprintf "Diff file not found: %s" path)
        else parseDiffJson (File.ReadAllText path)

    let buildByteMap (recLayout: RecordLayout) : ByteCell array =
        let sz = int recLayout.Size
        let cells = Array.create sz TailPadCell
        if recLayout.IsUnion then
            if recLayout.Fields.Length > 0 then
                let f0 = recLayout.Fields[0]
                for i = 0 to min (sz - 1) (int f0.Size - 1) do
                    cells[i] <- FieldCell(0, f0.Name)
            cells
        else
            let mutable maxEnd = 0
            recLayout.Fields
            |> Array.iteri (fun idx f ->
                let off = int f.Offset
                let fsz = int f.Size
                for p = off - int f.PaddingBefore to off - 1 do
                    if p >= 0 && p < sz then cells[p] <- InternalPadCell
                for b = off to off + fsz - 1 do
                    if b >= 0 && b < sz then cells[b] <- FieldCell(idx, f.Name)
                if off + fsz > maxEnd then maxEnd <- off + fsz)
            for t = maxEnd to sz - 1 do
                cells[t] <- TailPadCell
            cells
