module Evaluator

open AST

type Site = { Kind: string; Name: string; Pos: int * int }

type World = { Width: int; Height: int; PopPerCell: int; Sites: Site list }

let emptyWorld : World = { Width = 0; Height = 0; PopPerCell = 0; Sites = [] }

let applyStatement (world: World) (stmt: Statement) : World =
    match stmt with
    | Grid (w, h) -> { world with Width = w; Height = h }
    | Population n -> { world with PopPerCell = n }
    | Add (kind, name, pos) ->
        { world with Sites = world.Sites @ [ { Kind = kind; Name = name; Pos = pos } ] }
    | Display -> world

let buildWorld (prog: Program) : World = List.fold applyStatement emptyWorld prog

let computeCatchments (world: World) : int[,] =
    let dist (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

    let rec nearest (x, y) (i: int) (sites: Site list) (bestI: int) (bestD: int) : int =
        match sites with
        | [] -> bestI
        | site :: rest ->
            let d = dist (x, y) site.Pos
            if d < bestD then 
                nearest (x, y) (i + 1) rest i d
            else 
                nearest (x, y) (i + 1) rest bestI bestD

    let cells : int[,] = Array2D.zeroCreate world.Width world.Height
    for x in 0 .. world.Width - 1 do
        for y in 0 .. world.Height - 1 do
            cells[x, y] <- nearest (x, y) 0 world.Sites -1 System.Int32.MaxValue
    cells

let countPeople (world: World) (catchments: int[,]) : (Site * int) list =
    let rec go (i: int) (sites: Site list) : (Site * int) list =
        match sites with
        | [] -> []
        | site :: rest ->
            let mutable cells = 0
            for x in 0 .. world.Width - 1 do
                for y in 0 .. world.Height - 1 do
                    if catchments[x, y] = i then cells <- cells + 1
            (site, cells * world.PopPerCell) :: go (i + 1) rest
    go 0 world.Sites

let report (world: World) : string list =
    countPeople world (computeCatchments world)
    |> List.map (fun (site, people) ->
        site.Kind + " " + site.Name + " serves " + string people + " people")
