module Program
open Parser
open System
open Evaluator
open AST


let rec printLines (lines: string list) : unit =
    match lines with
    | [] -> ()
    | line :: rest ->
        printfn "%s" line
        printLines rest

let rec repl (world: World) : unit =
    printf ">> "
    match  Console.ReadLine() with
    |null | "exit" -> ()
    |"" -> repl world
    |line -> 
        match parse line with 
        |Some prog->
            match applyAll world prog with // applyAll returns a World
            |None -> 
                repl world
            |Some world' ->
                // printf "%A\n" prog
                // printf "%A\n" world
                if List.contains Display prog then
                    match display world' with // displays world
                    | [] -> printfn "No sites yet"
                    | lines -> printLines lines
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
            match buildWorld prog with
            | None -> 1                    
            | Some world ->
                if List.contains Display prog then
                    printLines (display world)
                0
        | None ->
            printfn "Invalid Input"
            1
