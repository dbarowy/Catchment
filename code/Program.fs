module Program

open System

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
            0
        | None ->
            printfn "Invalid Input"
            1
