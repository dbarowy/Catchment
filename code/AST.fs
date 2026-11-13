module AST

type Statement =
    | Grid of int * int
    | Population of int
    | Add of string * string * (int * int)   // type, name, (x, y)
    | Display

type Program = Statement list
