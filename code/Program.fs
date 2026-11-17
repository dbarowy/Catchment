module Program

open System

let rec printLines (lines: string list) : unit =
    match lines with
    | [] -> ()
    | line :: rest ->
        printfn "%s" line
        printLines rest

[<EntryPoint>]
let main args =
    if args.Length <> 1 || not (IO.File.Exists args[0]) then
        printfn "Usage: dotnet run <file>"
        1
    else
        let text = IO.File.ReadAllText args[0]
        match Parser.parse text with
        | Some prog ->
            printfn "%A" prog
            let world = Evaluator.buildWorld prog
            printfn "%A" world
            if List.contains AST.Display prog then
                printLines (Evaluator.report world)
            0
        | None ->
            printfn "Invalid Input"
            1
