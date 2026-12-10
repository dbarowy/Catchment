namespace CatchmentTests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open AST
open Parser
open Evaluator

// ---------------------------------------------------------------- parser

[<TestClass>]
type ParserTests () =

    [<TestMethod>]
    member this.ValidProgramParses () =
        let input = "GRID 10 BY 10\nADD clinic A AT (1, 1)\nDISPLAY"
        let expected = [ Grid (10, 10); Add ("clinic", "A", (1, 1)); Display ]
        let result = parse input
        match result with
        | Some ast -> Assert.AreEqual(expected, ast)
        | None     -> Assert.IsTrue false

    [<TestMethod>]
    member this.BlockAndPopulationParse () =
        let input = "POPULATION 5 PER CELL\nBLOCK lake AT (6, 4) RADIUS 2"
        let expected = [ Population 5; Block ("lake", (6, 4), 2) ]
        match parse input with
        | Some ast -> Assert.AreEqual(expected, ast)
        | None     -> Assert.IsTrue false

    [<TestMethod>]
    member this.NestedWhatIfParses () =
        let input =
            "WHATIF\n  ADD clinic B AT (8, 8)\n  WHATIF\n    BLOCK road AT (5, 5) RADIUS 1\n    DISPLAY\n  END\nEND"
        let expected =
            [ WhatIf [ Add ("clinic", "B", (8, 8))
                       WhatIf [ Block ("road", (5, 5), 1); Display ] ] ]
        match parse input with
        | Some ast -> Assert.AreEqual(expected, ast)
        | None     -> Assert.IsTrue false

    [<TestMethod>]
    member this.WhatIfWithoutEndIsRejected () =
        Assert.IsTrue((parse "WHATIF ADD clinic B AT (8, 8)").IsNone)

    [<TestMethod>]
    member this.GridInsideWhatIfIsRejected () =
        Assert.IsTrue((parse "WHATIF GRID 5 BY 5 END").IsNone)

    [<TestMethod>]
    member this.OneLineWhatIfBlockParses () =
        let expected = [ WhatIf [ Add ("clinic", "B", (8, 8)); Display ] ]
        match parse "WHATIF ADD clinic B AT (8, 8) DISPLAY END" with
        | Some ast -> Assert.AreEqual(expected, ast)
        | None     -> Assert.IsTrue false

    [<TestMethod>]
    member this.EmptyWhatIfIsRejected () =
        Assert.IsTrue((parse "WHATIF END").IsNone)


[<TestClass>]
type InterpreterTests () =

    let build (prog: Program) : World option = run emptyWorld prog

    let row (c: int[,]) (y: int) : int list = List.init (Array2D.length1 c) (fun x -> c[x, y])

    let twoClinics =
        [ Grid (4, 1); Population 10; Add ("clinic", "A", (0, 0)); Add ("clinic", "B", (3, 0)) ]

    [<TestMethod>]
    member this.AddBeforeGridFails () =
        Assert.IsTrue((build [ Add ("clinic", "A", (0, 0)) ]).IsNone)

    [<TestMethod>]
    member this.EachCellGoesToTheNearestSite () =
        match build twoClinics with
        | Some w -> Assert.AreEqual([ 0; 0; 1; 1 ], row (computeCatchments w) 0)
        | None -> Assert.IsTrue false

    [<TestMethod>]
    member this.BlockedCellsBelongToNoSite () =
        // the rock blocks (2,0) (1,1) (2,1) (3,1) (2,2), splitting the grid in two
        let prog =
            [ Grid (5, 3); Block ("rock", (2, 1), 1)
              Add ("clinic", "A", (0, 1)); Add ("clinic", "B", (4, 1)) ]
        match build prog with
        | Some w ->
            let c = computeCatchments w
            Assert.AreEqual([ 0; 0; -1; 1; 1 ], row c 0)
            Assert.AreEqual([ 0; -1; -1; -1; 1 ], row c 1)
        | None -> Assert.IsTrue false

    [<TestMethod>]
    member this.PeopleAreCellsTimesPopulation () =
        match build twoClinics with
        | Some w ->
            let people = countPeople w (computeCatchments w) |> List.map snd
            Assert.AreEqual([ 20; 20 ], people)
        | None -> Assert.IsTrue false

    [<TestMethod>]
    member this.WhatIfDoesNotChangeThePlan () =
        let prog = twoClinics @ [ WhatIf [ Add ("clinic", "C", (1, 0)) ] ]
        match build prog with
        | Some w -> Assert.AreEqual([ "A"; "B" ], List.map (fun s -> s.Name) w.Sites)
        | None -> Assert.IsTrue false

    [<TestMethod>]
    member this.SiblingWhatIfsDoNotSeeEachOther () =
        // both blocks add a site called C on the same cell; this only works if the
        // second block does not see the first block's change
        let prog =
            twoClinics
            @ [ WhatIf [ Add ("clinic", "C", (1, 0)) ]
                WhatIf [ Add ("clinic", "C", (1, 0)) ] ]
        Assert.IsTrue((build prog).IsSome)

    [<TestMethod>]
    member this.ErrorInsideWhatIfStopsTheProgram () =
        // clinic A already exists, so adding it again inside the block fails
        let prog = twoClinics @ [ WhatIf [ Add ("clinic", "A", (1, 0)) ] ]
        Assert.IsTrue((build prog).IsNone)
