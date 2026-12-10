module AST


type Coord = int * int 
type Name = string 

type Statement =
    | Grid of int * int
    | Population of int
    | Add of string * Name * Coord        // type, name, position
    | Block of Name * Coord * int         // name, center, radius
    | WhatIf of Statement list   // a scenario: statements run on a copy of the world, up to END
    | Display

type Program = Statement list
