namespace Stride

open System
open System.Text

module ByteMapSvg =
    let private palette = [|
        "#3b82f6"; "#10b981"; "#8b5cf6"; "#06b6d4"
        "#ec4899"; "#14b8a6"; "#6366f1"; "#84cc16"
    |]

    let private esc (s: string) =
        s.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;").Replace("\"", "&quot;")

    let renderRecordSvg (r: RecordLayout) : string =
        let cells = JsonLoader.buildByteMap r
        let cols = 8
        let rows = max 1 ((cells.Length + cols - 1) / cols)
        let cellW = 74
        let cellH = 38
        let leftPad = 68
        let topPad = 62
        let width = leftPad + cols * cellW + 24
        let height = topPad + rows * cellH + 42

        let sb = StringBuilder()
        sb.Append(sprintf """<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d" font-family="ui-monospace, SFMono-Regular, Menlo, monospace">""" width height width height) |> ignore
        sb.Append(sprintf """<rect width="%d" height="%d" rx="10" fill="#0f172a"/>""" width height) |> ignore
        sb.Append(sprintf """<text x="16" y="24" fill="#f8fafc" font-size="14" font-weight="bold">%s %s [%s / %s]</text>"""
            (if r.IsUnion then "union" else "struct") (esc r.Name) (esc r.Target) (esc r.DataModel)) |> ignore
        let saveTxt =
            if int r.BytesSaveable > 0 then sprintf " | reorder saves %dB -> %dB" (int r.BytesSaveable) (int r.OptimalSize)
            else " | optimal"
        sb.Append(sprintf """<text x="16" y="42" fill="#94a3b8" font-size="11">size=%dB  align=%dB  padding=%dB (%.1f%% dense)%s</text>"""
            (int r.Size) (int r.Align) (int r.TotalPadding) r.EfficiencyPct (esc saveTxt)) |> ignore

        // Column headers
        for c = 0 to cols - 1 do
            let x = leftPad + c * cellW + cellW / 2
            sb.Append(sprintf """<text x="%d" y="%d" fill="#64748b" font-size="10" text-anchor="middle">+%d</text>""" x (topPad - 6) c) |> ignore

        // Rows and cells
        for row = 0 to rows - 1 do
            let y = topPad + row * cellH
            sb.Append(sprintf """<text x="%d" y="%d" fill="#94a3b8" font-size="11" text-anchor="end">0x%02x</text>""" (leftPad - 10) (y + 23) (row * cols)) |> ignore
            for col = 0 to cols - 1 do
                let idx = row * cols + col
                if idx < cells.Length then
                    let x = leftPad + col * cellW
                    let (fill, textColor, label) =
                        match cells[idx] with
                        | FieldCell (fIdx, fname) ->
                            let shortName = if fname.Length > 8 then fname.Substring(0, 7) + "." else fname
                            (palette[fIdx % palette.Length], "#f8fafc", shortName)
                        | InternalPadCell -> ("#b45309", "#fef3c7", "PAD")
                        | TailPadCell -> ("#475569", "#cbd5e1", "TAIL")
                    sb.Append(sprintf """<rect x="%d" y="%d" width="%d" height="%d" rx="4" fill="%s" stroke="#0f172a" stroke-width="2"/>"""
                        x y (cellW - 2) (cellH - 2) fill) |> ignore
                    sb.Append(sprintf """<text x="%d" y="%d" fill="%s" font-size="10" text-anchor="middle">%s</text>"""
                        (x + (cellW - 2) / 2) (y + 22) textColor (esc label)) |> ignore

        // Legend
        let ly = height - 14
        sb.Append(sprintf """<rect x="16" y="%d" width="12" height="12" rx="2" fill="#3b82f6"/><text x="34" y="%d" fill="#94a3b8" font-size="10">Field byte</text>""" (ly - 10) ly) |> ignore
        sb.Append(sprintf """<rect x="120" y="%d" width="12" height="12" rx="2" fill="#b45309"/><text x="138" y="%d" fill="#94a3b8" font-size="10">Internal padding</text>""" (ly - 10) ly) |> ignore
        sb.Append(sprintf """<rect x="260" y="%d" width="12" height="12" rx="2" fill="#475569"/><text x="278" y="%d" fill="#94a3b8" font-size="10">Tail padding</text>""" (ly - 10) ly) |> ignore
        sb.Append("</svg>") |> ignore
        sb.ToString()
