# Catchment

Catchment is a small language for planning service coverage on a grid. You place sites such as hospitals or schools, and Catchment works out which cells each site serves and how many people that is. `WHATIF` blocks let you try changes without keeping them.

It is written in F# for CS334. The full specification is in [spec/project.pdf](spec/project.pdf).

## Video presentation

Watch the presentation here: [VIDEO LINK](https://drive.google.com/file/d/1KlSt_F0YjGGrj83aIulqgVOikpKSddfJ/view?usp=sharing)

## Running

You need the .NET 10 SDK.

```
cd code
dotnet run -- examples/example2.txt   # run a program file
dotnet run                            # interactive mode (type help or exit)
```

Run the tests from the repo root with `dotnet test`.

## Example

```
GRID 40 BY 30
POPULATION 10 PER CELL
BLOCK lake AT (18, 14) RADIUS 4

ADD hospital Riverside AT (5, 5)
ADD hospital Hilltop AT (30, 8)
ADD hospital Lakeside AT (20, 25)

WHATIF
  ADD hospital Northside AT (25, 18)
  DISPLAY
END
```

Output:

```
Base plan
A = hospital Riverside (red), serves 3440 people
B = hospital Hilltop (green), serves 3940 people
C = hospital Lakeside (blue), serves 4130 people

What if: + hospital Northside at (25, 18)
A = hospital Riverside (red), serves 3440 people   (+0)
B = hospital Hilltop (green), serves 2910 people   (-1030)
C = hospital Lakeside (blue), serves 3430 people   (-700)
D = hospital Northside (orange), serves 1730 people   (new)
Map saved to map1.png
```

Each `DISPLAY` also saves a picture of the map (`map1.png`, `map2.png`, ...).

## Statements

| Statement | Meaning |
|---|---|
| `GRID <w> BY <h>` | Set the grid size (once, at most 200 by 200) |
| `POPULATION <n> PER CELL` | People living in each cell |
| `ADD <type> <name> AT (<x>, <y>)` | Place a site (`site`, `clinic`, `hospital` or `school`) |
| `BLOCK <name> AT (<x>, <y>) RADIUS <r>` | Block off a circle that nobody can cross |
| `WHATIF ... END` | Try changes on a copy of the plan (blocks can be nested) |
| `DISPLAY` | Print the report and save the map |

More examples are in [code/examples/](code/examples/).

## Project layout

- `code/` has the interpreter (`Parser.fs`, `Evaluator.fs`, `Plot.fs`, `Program.fs`, ...)
- `code/test/` has the MSTest tests
- `spec/` has the LaTeX specification and its PDF
