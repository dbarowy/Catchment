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
    |"help" ->
        printfn "Statements:"
        printfn "  GRID <w> BY <h>                        set the grid size (once)"
        printfn "  POPULATION <n> PER CELL                people in every cell"
        printfn "  ADD <type> <name> AT (<x>, <y>)        type is site, clinic, hospital or school"
        printfn "  BLOCK <name> AT (<x>, <y>) RADIUS <r>  mark cells nobody can cross"
        printfn "  WHATIF ... END                         try changes without keeping them"
        printfn "  DISPLAY                                print the map and report"
        printfn "Commands: help, exit"
        repl world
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
        printfn "Catchment interactive mode"
        printfn "Type a statement, e.g. GRID 10 BY 10, and press Enter."
        printfn "Type 'help' for the list of statements, or 'exit' to quit (Ctrl-D also works)."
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
