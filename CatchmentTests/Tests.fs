namespace CatchmentTests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open AST
open Parser

[<TestClass>]
type TestClass () =

    [<TestMethod>]
    member this.ValidProgramParses () =
        let input = "GRID 10 BY 10\nADD clinic A AT (1, 1)\nDISPLAY"
        let expected = [ Grid (10, 10); Add ("clinic", "A", (1, 1)); Display ]
        let result = parse input
        match result with
        | Some ast -> Assert.AreEqual(expected, ast)
        | None     -> Assert.IsTrue false
