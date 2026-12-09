namespace AdventOfCode.FSharp.Y2026

// Day 3: Foggy Forest

module Day03 =
    open AdventOfCode.FSharp.Util
    open System

    let countArtifical r c (trees: bool[,]) =

        if not trees[r, c] then
            0
        else
            let mutable boxCount = 0

            for r' = r + 1 to trees.GetLength 0 - 1 do
                if trees[r', c] then
                    let w = r' - r
                    let c' = c + w

                    if c' < trees.GetLength 1 && trees[r, c'] && trees[r', c'] then
                        boxCount <- boxCount + 1

            boxCount

    let countArtificalRotated r c (trees: bool[,]) =

        if not trees[r, c] then
            0
        else
            let mutable boxCount = 0

            let w = trees |> Array2D.length1
            let h = trees |> Array2D.length2

            let max_dr = c |> min (h - r - 1)

            for dr = 0 to max_dr do
                let max_dc = w - c - 1 |> min (h - dr - 1) |> min (h - r - dr - 1)

                for dc = 1 to max_dc do
                    if
                        trees[r + dr, c + dc]
                        && trees[r + dr + dc, c + dc - dr]
                        && trees[r + dc, c - dr]
                    then
                        boxCount <- boxCount + 1

            boxCount

    let run (input: byte array) (output: int -> string -> unit) =
        let trees =
            input |> bsplit '\n'B |> Array.map (Array.map (fun c -> c = '#'B)) |> array2D

        let w = Array2D.length1 trees
        let h = Array2D.length2 trees

        let boxCount =
            trees[0 .. w - 2, 0 .. h - 2]
            |> Array2D.mapi (fun r c _ -> countArtifical r c trees)
            |> Array2D.fold (fun a v -> a + v) 0

        boxCount |> string |> output 1

        let boxCountRotated =
            trees[0 .. w - 2, 0 .. h - 2]
            |> Array2D.mapi (fun r c _ -> countArtificalRotated r c trees)
            |> Array2D.fold (fun a v -> a + v) 0

        boxCountRotated |> string |> output 2
