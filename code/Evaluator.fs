module Evaluator

open AST

type Site = { Kind: string; Name: string; Pos: int * int }

type Zone = { ZName: string; Center: int * int; Radius: int }

type World = { Width: int; Height: int; PopPerCell: int; Sites: Site list; Blocks: Zone list; Displays: int }

let emptyWorld : World = { Width = 0; Height = 0; PopPerCell = 0; Sites = []; Blocks = []; Displays = 0 }

let inZone (x, y) (z: Zone) : bool =
    let (cx, cy) = z.Center
    (x - cx) * (x - cx) + (y - cy) * (y - cy) <= z.Radius * z.Radius

let isBlocked (world: World) (x, y) : bool =
    List.exists (inZone (x, y)) world.Blocks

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

    | Population n ->
        if n < 0 then fail "population can't be negative"
        else Some { world with PopPerCell = n }
    | Add (kind, name, (x,y)) ->
        if world.Width = 0 then
            fail "GRID must come before ADD"
        elif not (List.isEmpty world.Sites) && kind <> (List.head world.Sites).Kind then
            fail (sprintf "this plan is for %ss; cannot add a %s" (List.head world.Sites).Kind kind)
        elif x < 0 || x >= world.Width || y < 0 || y >= world.Height then
            fail (sprintf "%s at (%d, %d) is outside the %d by %d grid" name x y world.Width world.Height)
        elif List.exists (fun s -> s.Name = name) world.Sites then
            fail (sprintf "a site named %s already exists" name)
        elif List.exists (fun s -> s.Pos = (x, y)) world.Sites then
            fail (sprintf "there is already a site at (%d, %d)" x y)
        elif isBlocked world (x, y) then
            fail (sprintf "%s at (%d, %d) is inside a blocked area" name x y)
        else
            Some { world with Sites = world.Sites @ [ { Kind = kind; Name = name; Pos = (x, y) } ] }
    | Block (name, (x, y), r) ->
        let zone = { ZName = name; Center = (x, y); Radius = r }
        if world.Width = 0 then
            fail "GRID must come before BLOCK"
        elif x < 0 || x >= world.Width || y < 0 || y >= world.Height then
            fail (sprintf "block %s at (%d, %d) is outside the %d by %d grid" name x y world.Width world.Height)
        elif r <= 0 then
            fail "block radius must be positive"
        elif List.exists (fun z -> z.ZName = name) world.Blocks then
            fail (sprintf "a block named %s already exists" name)
        elif List.exists (fun s -> inZone s.Pos zone) world.Sites then
            fail (sprintf "block %s would cover an existing site" name)
        else
            Some { world with Blocks = world.Blocks @ [ zone ] }
    | WhatIf _ -> Some world   // a WHATIF block is run by run, below
    | Display ->
        if world.Width = 0 then fail "DISPLAY needs a GRID"
        else Some world

let computeCatchments (world: World) : int[,] =
    let inside (x, y) = x >= 0 && x < world.Width && y >= 0 && y < world.Height

    let neighbors (x, y) = [ (x, y - 1); (x - 1, y); (x + 1, y); (x, y + 1) ]

    let free (owners: Map<int * int, int>) cell =
        inside cell && not (isBlocked world cell) && not (Map.containsKey cell owners)

    let claim (owners: Map<int * int, int>, found: ((int * int) * int) list list) (cell, i) =
        let newCells = neighbors cell |> List.filter (free owners)
        let owners' = List.fold (fun m c -> Map.add c i m) owners newCells
        (owners', List.map (fun c -> (c, i)) newCells :: found)

    let rec spread (owners: Map<int * int, int>) (frontier: ((int * int) * int) list) =
        match frontier with
        | [] -> owners
        | _ ->
            let (owners', found) = List.fold claim (owners, []) frontier
            spread owners' (List.concat (List.rev found))

    let start = world.Sites |> List.mapi (fun i s -> (s.Pos, i))
    let owners = spread (Map.ofList start) start

    Array2D.init world.Width world.Height (fun x y ->
        match Map.tryFind (x, y) owners with
        | Some i -> i
        | None -> -1)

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

let cellChar (world: World) (catchments: int[,]) (x: int) (y: int) : char =
    let i = catchments[x, y]
    if isBlocked world (x, y) then '#'
    elif i = -1 then '.'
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

let legendLines (counts: (Site * int) list) (note: Site -> int -> string) : string list =
    counts
    |> List.mapi (fun i (site, people) ->
        string (char (int 'A' + i)) + " = " + site.Kind + " " + site.Name
        + " (" + Plot.colorName i + "), serves " + string people + " people" + note site people)


type Scope = { Before: World option; EntryPath: string list; Path: string list }

let topScope : Scope = { Before = None; EntryPath = []; Path = [] }

let describe (stmt: Statement) : string =
    match stmt with
    | Add (kind, name, (x, y)) -> sprintf "+ %s %s at (%d, %d)" kind name x y
    | Block (name, (x, y), r) -> sprintf "+ block %s at (%d, %d) radius %d" name x y r
    | Population n -> sprintf "population %d per cell" n
    | _ -> ""


let showWorld (title: string list) (w: World) (note: Site -> int -> string) : string list =
    let catchments = computeCatchments w
    title @ renderMap w catchments @ [ "" ] @ legendLines (countPeople w catchments) note


let display (scope: Scope) (now: World) : string list =
    match scope.Before with
    | None -> showWorld [] now (fun _ _ -> "")
    | Some before ->
        let beforeCounts = countPeople before (computeCatchments before)
        let change (site: Site) (people: int) =
            match List.tryFind (fun (s: Site, _) -> s.Name = site.Name) beforeCounts with
            | Some (_, was) -> sprintf "   (%+d)" (people - was)
            | None -> "   (new)"
        let beforeTitle =
            if List.isEmpty scope.EntryPath then "Base plan"
            else "Before: " + String.concat ", " scope.EntryPath
        let nowTitle =
            if List.isEmpty scope.Path then "What if: (no changes)"
            else "What if: " + String.concat ", " scope.Path
        showWorld [ beforeTitle ] before (fun _ _ -> "")
        @ [ "" ] @ showWorld [ nowTitle ] now change


let saveDisplay (scope: Scope) (now: World) (n: int) : string =
    let grid (w: World) : Plot.MapGrid =
        { Catchments = computeCatchments w
          Sites = List.map (fun s -> s.Pos) w.Sites
          Blocked = isBlocked w }
    let beforeGrid =
        match scope.Before with
        | Some before -> [ grid before ]
        | None -> []
    Plot.savePng n (beforeGrid @ [ grid now ])


let rec runIn (scope: Scope) (world: World) (prog: Program) : World option =
    match prog with
    | [] -> Some world
    | WhatIf body :: rest ->
        let inner = { Before = Some world; EntryPath = scope.Path; Path = scope.Path }
        match runIn inner world body with
        | None -> None                                   // error inside the block
        | Some after -> runIn scope { world with Displays = after.Displays } rest
    | stmt :: rest ->
        match applyStatement world stmt with
        | None -> None                                   // stop at the first error
        | Some world' ->
            match stmt with
            | Display ->
                List.iter (printfn "%s") (display scope world')
                let n = world'.Displays + 1
                printfn "Map saved to %s" (saveDisplay scope world' n)
                runIn scope { world' with Displays = n } rest
            | _ when scope.Before.IsSome ->              // inside a block: remember the change
                runIn { scope with Path = scope.Path @ [ describe stmt ] } world' rest
            | _ -> runIn scope world' rest

// run a whole program (or one REPL line), starting outside any block
let run (world: World) (prog: Program) : World option = runIn topScope world prog
