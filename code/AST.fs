module AST


type Coord = int * int 
type Name = string 

type Statement =
    | Grid of int * int
    | Population of int
    | Add of string * Name * Coord        // type, name, position
    | Block of Name * Coord * int         // name, center, radius
    | WhatIf of Statement   // a change to try on a copy of the base plan (ADD)
    | Display

type Program = Statement list
