module Evaluator

open AST
open System.Threading.Tasks.Dataflow

type Site = { Kind: string; Name: string; Pos: int * int }

type World = { Width: int; Height: int; PopPerCell: int; Sites: Site list }

let emptyWorld : World = { Width = 0; Height = 0; PopPerCell = 0; Sites = [] }

let fail msg: World option =
    printfn "Error: %s" msg
    None
let applyStatement (world: World) (stmt: Statement) : World option=
    match stmt with
    | Grid (w, h) ->
        if world.Width <> 0 then fail "grid can only be set once"
        elif w <= 0|| h <= 0 then fail "grid size must be positive"
        elif w > 200 || h > 200 then fail " grid can be at most 200 by 200"
        else Some { world with Width = w; Height = h }

    | Population n -> Some { world with PopPerCell = n }
    | Add (kind, name, (x,y)) ->
        if world.Width = 0 then
            fail "GRID must come before ADD"
        elif x < 0 || x >= world.Width || y < 0 || y >= world.Height then
            fail (sprintf "%s at (%d, %d) is outside the %d by %d grid" name x y world.Width world.Height)
        elif List.exists (fun s -> s.Name = name) world.Sites then
            fail (sprintf "a site named %s already exists" name)
        elif List.exists (fun s -> s.Pos = (x, y)) world.Sites then
            fail (sprintf "there is already a site at (%d, %d)" x y)
        else
            Some { world with Sites = world.Sites @ [ { Kind = kind; Name = name; Pos = (x, y) } ] }
    | Display -> 
        if world.Width = 0 then fail "DISPLAY needs a GRID"
        else Some world

let rec applyAll (world: World) (prog: Program) : World option =
    match prog with
    | [] -> Some world
    | stmt :: rest ->
        match applyStatement world stmt with
        | None -> None // stop at first error
        | Some world' -> applyAll world' rest

let buildWorld (prog: Program) : World option = applyAll emptyWorld prog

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

    // every cell in column x, from y down to the bottom
    let rec column (x: int) (y: int) : int list =
        if y >= world.Height then []
        else nearest (x, y) 0 world.Sites -1 System.Int32.MaxValue :: column x (y + 1)

    // every column, from x to the right edge
    let rec columns (x: int) : int list list =
        if x >= world.Width then []
        else column x 0 :: columns (x + 1)

    array2D (columns 0)

let countPeople (world: World) (catchments: int[,]) : (Site * int) list =
    let rec count (i: int) (sites: Site list) : (Site * int) list =
        match sites with
        | [] -> []
        | site :: rest ->
            let mutable cells = 0
            for x in 0 .. world.Width - 1 do
                for y in 0 .. world.Height - 1 do
                    if catchments[x, y] = i then cells <- cells + 1
            (site, cells * world.PopPerCell) :: count (i + 1) rest
    count 0 world.Sites



let report (world: World)(c) : string list =
    countPeople world c
    |> List.map (fun (site, people) ->
        site.Kind + " " + site.Name + " serves " + string people + " people")

let cellChar (world: World) (catchments: int[,]) (x: int) (y: int) : char =
    let i = catchments[x, y]
    if i = -1 then '.'
    else
        let letter = char (int 'A' + i)          // 0 → 'A', 1 → 'B', ...
        if List.exists (fun s -> s.Pos = (x, y)) world.Sites then letter
        else System.Char.ToLower letter

let renderMap (world: World) (catchments: int[,]) : string list =
    let rec rowChars (x: int) (y: int) : char list =
        if x >= world.Width then []
        else cellChar world catchments x y :: rowChars (x + 1) y

    let rec rows (y: int) : string list =
        if y >= world.Height then []
        else System.String (Array.ofList (rowChars 0 y)) :: rows (y + 1)

    rows 0
let display world =
    let catchments= computeCatchments world
    let legend = report world catchments
    renderMap world catchments @ [ "" ] @ legend