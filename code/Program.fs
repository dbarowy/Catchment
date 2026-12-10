module Program
open Parser
open System
open Evaluator
open AST


// how many WHATIF blocks this line opens, minus how many it closes with END
let depthChange (line: string) : int =
    let words = line.Split([| ' '; '\t' |], StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
    List.length (List.filter ((=) "WHATIF") words) - List.length (List.filter ((=) "END") words)


let rec readBlock (text: string) (depth: int) : string option =
    if depth <= 0 then Some text
    else
        printf ".. "
        match Console.ReadLine() with
        | null -> None
        | line -> readBlock (text + "\n" + line) (depth + depthChange line)

let rec repl (world: World) : unit =
    printf ">> "
    match  Console.ReadLine() with
    |null | "exit" -> ()
    |"" -> repl world
    |first ->
      match readBlock first (depthChange first) with
      |None -> ()
      |Some line ->
        match parse line with
        |Some prog->
            match run world prog with // run applies the line; DISPLAY prints
            |None ->
                repl world
            |Some world' ->
                repl world'
        |None ->
            printfn "Invalid input"
            repl world

[<EntryPoint>]
let main args =
    if args.Length = 0 then
        repl emptyWorld
        0
    elif args.Length <> 1 || not (IO.File.Exists args[0]) then
        printfn "Usage: dotnet run [file]"
        1
    else
        let text = IO.File.ReadAllText args[0]
        match parse text with
        | Some prog ->
            match run emptyWorld prog with
            | None -> 1
            | Some _ -> 0
        | None ->
            printfn "Invalid Input"
            1
