module AST

type Statement =
    | Grid of int * int
    | Population of int
    | Add of string * string * (int * int)   // type, name, (coord)
    | Block of string * (int * int) * int // name, coord(center) and radius 
    | WhatIf of Statement   // a change to try on a copy of the base plan (ADD or BLOCK)
    | Display

type Program = Statement list
