namespace Stride

open System
open System.Net
open System.Text
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http

module Server =
    let private renderPage (layout: LayoutReport) (diffOpt: DiffReport option) (targetQ: string option) (recordQ: string option) (hexQ: string option) : string =
        let chosenTarget =
            targetQ
            |> Option.bind (fun tn -> layout.Targets |> Array.tryFind (fun t -> t.Target = tn))
            |> Option.orElse (layout.Targets |> Array.tryHead)
        let targetOpts =
            layout.Targets
            |> Array.map (fun t ->
                let sel = if chosenTarget |> Option.exists (fun ct -> ct.Target = t.Target) then " selected" else ""
                sprintf """<option value="%s"%s>%s (%s)</option>""" (WebUtility.HtmlEncode t.Target) sel (WebUtility.HtmlEncode t.Target) (WebUtility.HtmlEncode t.DataModel))
            |> String.concat ""

        let recHtml, recOpts =
            match chosenTarget with
            | None -> ("""<div class="card">No targets in layout JSON.</div>""", "")
            | Some tl ->
                let chosenRec =
                    recordQ
                    |> Option.bind (fun rn -> tl.Records |> Array.tryFind (fun r -> r.Name = rn))
                    |> Option.orElse (tl.Records |> Array.tryHead)
                let rOpts =
                    tl.Records
                    |> Array.map (fun r ->
                        let sel = if chosenRec |> Option.exists (fun cr -> cr.Name = r.Name) then " selected" else ""
                        sprintf """<option value="%s"%s>%s (%dB)</option>""" (WebUtility.HtmlEncode r.Name) sel (WebUtility.HtmlEncode r.Name) (int r.Size))
                    |> String.concat ""

                let body =
                    match chosenRec with
                    | None -> """<div class="card">No structs found.</div>"""
                    | Some r ->
                        let svg = ByteMapSvg.renderRecordSvg r
                        let fieldRows =
                            r.Fields
                            |> Array.map (fun f ->
                                sprintf """<tr><td>+%d</td><td><code>%s</code></td><td><code>%s</code></td><td>%dB</td><td>%dB</td><td>%dB</td></tr>"""
                                    (int f.Offset) (WebUtility.HtmlEncode f.Name) (WebUtility.HtmlEncode f.TypeName)
                                    (int f.Size) (int f.Align) (int f.PaddingBefore))
                            |> String.concat "\n"

                        let hexResultHtml =
                            match hexQ with
                            | Some hx when not (String.IsNullOrWhiteSpace hx) ->
                                match DumpValidator.parseHex hx with
                                | Error err -> sprintf """<p class="err">%s</p>""" (WebUtility.HtmlEncode err)
                                | Ok bytes ->
                                    let res = DumpValidator.validate r bytes
                                    let leakHtml =
                                        if res.PaddingLeaks.Length = 0 then
                                            """<p class="ok">All padding bytes are zeroed (no info leaks).</p>"""
                                        else
                                            let items =
                                                res.PaddingLeaks
                                                |> Array.map (fun l -> sprintf "offset +%d: 0x%02x (%s)" (int l.Offset) l.Value l.Kind)
                                                |> String.concat ", "
                                            sprintf """<p class="warn">Non-zero padding detected: %s</p>""" (WebUtility.HtmlEncode items)
                                    let dRows =
                                        res.DecodedFields
                                        |> Array.map (fun df ->
                                            sprintf """<tr><td>+%d</td><td><code>%s</code></td><td><code>%s</code></td><td>%s</td></tr>"""
                                                (int df.Offset) (WebUtility.HtmlEncode df.Name) (WebUtility.HtmlEncode df.RawHex) (WebUtility.HtmlEncode df.ValueText))
                                        |> String.concat "\n"
                                    sprintf """<p>Buffer size: %dB (expected %dB — %s)</p>%s<table><thead><tr><th>Offset</th><th>Field</th><th>Raw Hex</th><th>Decoded Value</th></tr></thead><tbody>%s</tbody></table>"""
                                        (int res.ActualSize) (int res.ExpectedSize) (if res.SizeMatched then "MATCH" else "MISMATCH") leakHtml dRows
                            | _ -> ""

                        let c11 = Codegen.generateC11 { tl with Records = [| r |] }
                        let rust = Codegen.generateRust { tl with Records = [| r |] }
                        let fsCode = Codegen.generateFSharp { tl with Records = [| r |] }
                        let hCode = Codegen.generateH { tl with Records = [| r |] }

                        sprintf """
                        <div class="card">%s</div>
                        <div class="card">
                          <h3>Field Offsets</h3>
                          <table>
                            <thead><tr><th>Offset</th><th>Field</th><th>Type</th><th>Size</th><th>Align</th><th>Pad Before</th></tr></thead>
                            <tbody>%s</tbody>
                          </table>
                        </div>
                        <div class="card">
                          <h3>Live Binary / Hex Dump Decoder</h3>
                          <form method="get" action="/">
                            <input type="hidden" name="target" value="%s"/>
                            <input type="hidden" name="record" value="%s"/>
                            <input type="text" name="hex" style="flex:1;min-width:340px" placeholder="Paste hex bytes (e.g. 01 00 00 00 ...)" value="%s"/>
                            <button type="submit">Decode</button>
                          </form>
                          %s
                        </div>
                        <div class="card">
                          <h3>Generated ABI Assertions</h3>
                          <h4>C11</h4><pre>%s</pre>
                          <h4>Rust</h4><pre>%s</pre>
                          <h4>F#</h4><pre>%s</pre>
                          <h4>H</h4><pre>%s</pre>
                        </div>"""
                            svg fieldRows
                            (WebUtility.HtmlEncode tl.Target) (WebUtility.HtmlEncode r.Name)
                            (WebUtility.HtmlEncode (hexQ |> Option.defaultValue ""))
                            hexResultHtml
                            (WebUtility.HtmlEncode c11) (WebUtility.HtmlEncode rust)
                            (WebUtility.HtmlEncode fsCode) (WebUtility.HtmlEncode hCode)
                (body, rOpts)

        let diffHtml =
            match diffOpt with
            | None -> ""
            | Some d ->
                let rows =
                    d.Findings
                    |> Array.map (fun f ->
                        let cls = if f.Severity = "BREAKING" then "err" elif f.Severity = "WARNING" then "warn" else "ok"
                        sprintf """<tr><td class="%s"><b>%s</b></td><td><code>%s</code></td><td><code>%s</code></td><td><code>%s</code></td><td>%s</td></tr>"""
                            cls (WebUtility.HtmlEncode f.Severity) (WebUtility.HtmlEncode f.Target)
                            (WebUtility.HtmlEncode (f.Field |> Option.map (fun fn -> f.Record + "." + fn) |> Option.defaultValue f.Record))
                            (WebUtility.HtmlEncode f.Code) (WebUtility.HtmlEncode f.Message))
                    |> String.concat "\n"
                sprintf """<div class="card"><h3>ABI Diff (%s &rarr; %s): %d breaking, %d warning, %d info</h3><table><thead><tr><th>Severity</th><th>Target</th><th>Location</th><th>Code</th><th>Message</th></tr></thead><tbody>%s</tbody></table></div>"""
                    (WebUtility.HtmlEncode d.OldSource) (WebUtility.HtmlEncode d.NewSource)
                    d.BreakingCount d.WarningCount d.InfoCount rows

        sprintf """<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8"/>
  <title>stride — Cross-Platform ABI & Struct Layout Verifier</title>
  <style>
    body { font-family: system-ui, -apple-system, sans-serif; background: #020617; color: #e2e8f0; margin: 0; padding: 24px; }
    .wrap { max-width: 1080px; margin: 0 auto; }
    h1 { margin: 0 0 12px; font-size: 24px; }
    form { display: flex; gap: 10px; flex-wrap: wrap; align-items: end; margin-bottom: 14px; }
    label { display: flex; flex-direction: column; gap: 4px; font-size: 12px; color: #94a3b8; }
    select, input, button { background: #0f172a; color: #f8fafc; border: 1px solid #334155; border-radius: 6px; padding: 8px 10px; }
    button { background: #2563eb; border-color: #2563eb; cursor: pointer; font-weight: 600; }
    .card { background: #0f172a; border: 1px solid #1e293b; border-radius: 10px; padding: 16px; margin-bottom: 16px; overflow-x: auto; }
    table { width: 100%%; border-collapse: collapse; font-size: 13px; }
    th, td { text-align: left; padding: 8px 10px; border-bottom: 1px solid #1e293b; }
    th { color: #94a3b8; }
    pre { background: #020617; padding: 12px; border-radius: 6px; overflow-x: auto; font-size: 12px; }
    .err { color: #f87171; } .warn { color: #fbbf24; } .ok { color: #4ade80; }
  </style>
</head>
<body>
  <div class="wrap">
    <h1>stride — ABI &amp; Binary Struct Layout Verifier (<code>%s</code>)</h1>
    <form method="get" action="/">
      <label>Target ABI<select name="target">%s</select></label>
      <label>Struct / Union<select name="record">%s</select></label>
      <button type="submit">Inspect</button>
    </form>
    %s
    %s
  </div>
</body>
</html>""" (WebUtility.HtmlEncode layout.SourceName) targetOpts recOpts diffHtml recHtml

    let start (layout: LayoutReport) (diffOpt: DiffReport option) (port: int) : unit =
        let builder = WebApplication.CreateBuilder()
        builder.WebHost.UseUrls(sprintf "http://127.0.0.1:%d" port) |> ignore
        let app = builder.Build()

        app.MapGet("/", Func<HttpContext, IResult>(fun ctx ->
            let q (k: string) =
                let v = ctx.Request.Query[k].ToString()
                if String.IsNullOrWhiteSpace v then None else Some v
            Results.Content(renderPage layout diffOpt (q "target") (q "record") (q "hex"), "text/html", Encoding.UTF8)
        )) |> ignore

        printfn "stride UI listening on http://127.0.0.1:%d (source: %s)" port layout.SourceName
        app.Run()
