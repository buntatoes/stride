namespace Stride

open System
open System.IO

module Program =
    let private printUsage () =
        printfn "stride binary validator & codegen (F# / .NET)"
        printfn "Usage:"
        printfn "  decode <layout.json> --record <Name> [--target x86_64-sysv] (--hex <hex> | --bin <file>)"
        printfn "  codegen <layout.json> --lang <c11|rust|fsharp|h> [--target x86_64-sysv] [--out <file>]"
        printfn "  svg <layout.json> --record <Name> [--target x86_64-sysv] --out <file.svg>"
        printfn "  serve <layout.json> [--diff <diff.json>] [--port 8089]"
        printfn "  self-test"

    let private parseFlag (args: string array) (flag: string) : string option =
        args
        |> Array.tryFindIndex ((=) flag)
        |> Option.bind (fun i -> if i + 1 < args.Length then Some args[i + 1] else None)

    let private optToResult (err: string) = function
        | Some v -> Ok v
        | None -> Error err

    let private findTarget (layout: LayoutReport) (nameOpt: string option) : Result<TargetLayout, string> =
        match nameOpt with
        | Some tn ->
            layout.Targets
            |> Array.tryFind (fun t -> t.Target.Equals(tn, StringComparison.OrdinalIgnoreCase))
            |> optToResult (sprintf "Target '%s' not found in layout" tn)
        | None ->
            layout.Targets
            |> Array.tryHead
            |> optToResult "Layout JSON contains no targets"

    let private findRecord (tl: TargetLayout) (name: string) : Result<RecordLayout, string> =
        tl.Records
        |> Array.tryFind (fun r -> r.Name = name)
        |> optToResult (sprintf "Record '%s' not found for target '%s'" name tl.Target)

    [<EntryPoint>]
    let main argv =
        if argv.Length = 0 then
            printUsage ()
            1
        else
            match argv[0] with
            | "self-test" -> Tests.runAll ()
            | "decode" when argv.Length >= 2 ->
                let layoutPath = argv[1]
                let rest = argv[2..]
                let recName = parseFlag rest "--record" |> Option.defaultValue ""
                let targetName = parseFlag rest "--target"
                let bytesRes =
                    match parseFlag rest "--hex", parseFlag rest "--bin" with
                    | Some hx, _ -> DumpValidator.parseHex hx
                    | _, Some binPath when File.Exists binPath -> Ok (File.ReadAllBytes binPath)
                    | _, Some binPath -> Error (sprintf "Binary file not found: %s" binPath)
                    | None, None -> Error "Provide either --hex <bytes> or --bin <file>"
                match JsonLoader.loadLayoutFile layoutPath, bytesRes with
                | Error e, _ | _, Error e ->
                    eprintfn "Error: %s" e; 2
                | Ok layout, Ok bytes ->
                    match findTarget layout targetName |> Result.bind (fun tl -> findRecord tl recName) with
                    | Error e -> eprintfn "Error: %s" e; 2
                    | Ok r ->
                        let res = DumpValidator.validate r bytes
                        printfn "Decoded %s [%s] (%dB / expected %dB):" res.RecordName res.Target (int res.ActualSize) (int res.ExpectedSize)
                        for f in res.DecodedFields do
                            printfn "  +%3d  %-18s %-14s %-22s -> %s" (int f.Offset) f.Name f.TypeName f.RawHex f.ValueText
                        if res.PaddingLeaks.Length > 0 then
                            printfn "WARNING: %d non-zero padding byte(s) detected:" res.PaddingLeaks.Length
                            for l in res.PaddingLeaks do
                                printfn "  offset +%d: 0x%02x (%s)" (int l.Offset) l.Value l.Kind
                        if res.SizeMatched && res.PaddingLeaks.Length = 0 then 0 else 1
            | "codegen" when argv.Length >= 2 ->
                let layoutPath = argv[1]
                let rest = argv[2..]
                let lang = parseFlag rest "--lang" |> Option.defaultValue "c11"
                let targetName = parseFlag rest "--target"
                let outOpt = parseFlag rest "--out"
                match JsonLoader.loadLayoutFile layoutPath |> Result.bind (fun l -> findTarget l targetName) |> Result.bind (Codegen.generate lang) with
                | Error e -> eprintfn "Error: %s" e; 2
                | Ok code ->
                    match outOpt with
                    | Some p ->
                        File.WriteAllText(p, code)
                        printfn "Wrote %s assertions to %s" lang p
                    | None -> printf "%s" code
                    0
            | "svg" when argv.Length >= 2 ->
                let layoutPath = argv[1]
                let rest = argv[2..]
                let recName = parseFlag rest "--record" |> Option.defaultValue ""
                let targetName = parseFlag rest "--target"
                let outPath = parseFlag rest "--out" |> Option.defaultValue (recName + ".svg")
                match JsonLoader.loadLayoutFile layoutPath |> Result.bind (fun l -> findTarget l targetName) |> Result.bind (fun tl -> findRecord tl recName) with
                | Error e -> eprintfn "Error: %s" e; 2
                | Ok r ->
                    File.WriteAllText(outPath, ByteMapSvg.renderRecordSvg r + "\n")
                    printfn "Wrote SVG byte-map: %s" outPath
                    0
            | "serve" when argv.Length >= 2 ->
                let layoutPath = argv[1]
                let rest = argv[2..]
                let diffPathOpt = parseFlag rest "--diff"
                let port =
                    parseFlag rest "--port"
                    |> Option.bind (fun s -> match Int32.TryParse s with true, v -> Some v | _ -> None)
                    |> Option.defaultValue 8089
                match JsonLoader.loadLayoutFile layoutPath with
                | Error e -> eprintfn "Error: %s" e; 2
                | Ok layout ->
                    let diffOpt =
                        diffPathOpt
                        |> Option.bind (fun dp ->
                            match JsonLoader.loadDiffFile dp with
                            | Ok d -> Some d
                            | Error e -> eprintfn "Warning: ignoring diff file (%s)" e; None)
                    Server.start layout diffOpt port
                    0
            | _ ->
                printUsage ()
                1
