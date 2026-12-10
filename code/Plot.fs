module Plot

open SixLabors.ImageSharp
open SixLabors.ImageSharp.PixelFormats

let private palette =
    [| ("red", Rgba32(230uy, 25uy, 75uy)); ("green", Rgba32(60uy, 180uy, 75uy))
       ("blue", Rgba32(0uy, 130uy, 200uy)); ("orange", Rgba32(245uy, 130uy, 48uy))
       ("purple", Rgba32(145uy, 30uy, 180uy)); ("cyan", Rgba32(70uy, 240uy, 240uy))
       ("magenta", Rgba32(240uy, 50uy, 230uy)); ("lime", Rgba32(210uy, 245uy, 60uy))
       ("pink", Rgba32(250uy, 190uy, 212uy)); ("teal", Rgba32(0uy, 128uy, 128uy))
       ("brown", Rgba32(170uy, 110uy, 40uy)); ("navy", Rgba32(0uy, 0uy, 128uy)) |]

let colorName (i: int) : string = fst palette[i % palette.Length]

let private siteColor (i: int) : Rgba32 = snd palette[i % palette.Length]
let private white = Rgba32(255uy, 255uy, 255uy)
let private gray = Rgba32(150uy, 150uy, 150uy)       
let private dark = Rgba32(20uy, 20uy, 20uy)          
let private line = Rgba32(220uy, 220uy, 220uy)       

let private cell = 10   
let private gap = 20    

type MapGrid = { Catchments: int[,]; Sites: (int * int) list; Blocked: (int * int) -> bool }

// color of one cell of one map
let private cellColor (g: MapGrid) (x: int) (y: int) : Rgba32 =
    if List.contains (x, y) g.Sites then dark
    elif g.Blocked (x, y) then gray
    elif g.Catchments[x, y] = -1 then white
    else siteColor g.Catchments[x, y]

let rec private pixelColor (grids: MapGrid list) (offset: int) (px: int) (py: int) : Rgba32 =
    match grids with
    | [] -> white
    | g :: rest ->
        let w = Array2D.length1 g.Catchments
        let h = Array2D.length2 g.Catchments
        if px >= offset + w * cell then pixelColor rest (offset + w * cell + gap) px py
        elif px < offset || py >= h * cell then white                  // in a gap or below a short map
        elif (px - offset) % cell = 0 || py % cell = 0 then line       // grid line
        else cellColor g ((px - offset) / cell) (py / cell)

let savePng (n: int) (grids: MapGrid list) : string =
    let widths = List.map (fun g -> Array2D.length1 g.Catchments * cell) grids
    let width = List.sum widths + gap * (List.length grids - 1)
    let height = grids |> List.map (fun g -> Array2D.length2 g.Catchments * cell) |> List.max
    let pixels = Array.init (width * height) (fun i -> pixelColor grids 0 (i % width) (i / width))
    let file = sprintf "map%d.png" n
    use image = Image.LoadPixelData<Rgba32>(pixels, width, height)
    image.SaveAsPng file
    file
