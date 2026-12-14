module Parser

open Combinator
open AST

// ---- primitives ----
let pnumber : Parser<int> =
    pmany1 pdigit |>> (fun ds -> int (stringify ds)) <!> "number"

let pname : Parser<string> =
    pmany1 pletter |>> stringify <!> "name"

let ptype : Parser<string> =
    pstr "site" <|> pstr "clinic" <|> pstr "hospital" <|> pstr "school" <!> "type"

let pcoord : Parser<int * int> =
    // whitespace is allowed anywhere inside the brackets: ( 1 , 1 )
    pbetween (pleft (pchar '(') pws0)
             (pseq (pleft pnumber (pright pws0 (pright (pchar ',') pws0)))
                   (pleft pnumber pws0)
                   id)
             (pchar ')') <!> "coord"

//statement
let pgrid : Parser<Statement> =
    pseq (pright (pstr "GRID" ) (pright pws1 pnumber))
         (pright pws1 (pright (pstr "BY") (pright pws1 pnumber)))
         Grid <!> "grid"

let ppopulation : Parser<Statement> =
    pright (pstr "POPULATION")
           (pright pws1
                   (pleft pnumber (pseq pws1 (pseq (pstr "PER") (pright pws1 (pstr "CELL")) id) id)))
    |>> Population <!> "population"

let padd : Parser<Statement> =
    pseq (pright (pstr "ADD") (pright pws1 ptype))
         (pseq (pright pws1 pname)(pright pws1 (pright (pstr "AT") (pright pws1 pcoord)))
               id)
         (fun (t, (n, c)) -> Add (t, n, c))
    <!> "add"

let pdisplay : Parser<Statement> = pstr "DISPLAY" |>> (fun _ -> Display) <!> "display"

let pblock : Parser<Statement> =
    pseq (pright (pstr "BLOCK") (pright pws1 pname))
         (pseq (pright pws1 (pright (pstr "AT") (pright pws1 pcoord)))
               (pright pws1 (pright (pstr "RADIUS") (pright pws1 pnumber)))
               id)
         (fun (n, (c, r)) -> Block (n, c, r))
    <!> "block"

let pwhatif, pwhatifImpl = recparser()

let pinner : Parser<Statement> = ppopulation <|> padd <|> pdisplay <|> pblock <|> pwhatif

pwhatifImpl := pbetween (pleft (pstr "WHATIF") pws1) (pmany1 (pleft pinner pws0))  (pstr "END")|>> WhatIf <!> "whatif"

let pstatement : Parser<Statement> = pgrid <|> pinner

let pprogram : Parser<Program> = pright pws0 (pmany1 (pleft pstatement pws0))

let grammar = pleft pprogram peof

let parse (text: string) : Program option =
    match grammar (prepare text) with
    | Success(prog, _) -> Some prog
    | Failure(pos, rule) -> None
