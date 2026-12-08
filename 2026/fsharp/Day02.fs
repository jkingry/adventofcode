namespace AdventOfCode.FSharp.Y2026

// Day 2: Fulminating Farmland

module Day02 =
    open AdventOfCode.FSharp.Util
    open System

    let distance a b = (b - a + 5) % 6 + 1

    let rec maxTotalDistance currentPosition colourCounts =
        if colourCounts |> Map.isEmpty then
            0
        else
            let nextPosition = colourCounts |> Map.keys |> Seq.maxBy (distance currentPosition)
            let colourCount = colourCounts |> Map.find nextPosition
            let newColourCounts = colourCounts |> Map.remove nextPosition

            distance currentPosition nextPosition
            + 6 * (colourCount - 1)
            + maxTotalDistance nextPosition newColourCounts

    let run (input: byte array) (output: int -> string -> unit) =
        let program =
            input
            |> Array.map (fun v -> Array.IndexOf("roygbv"B, v))
            |> Array.filter (fun v -> v >= 0)

        program
        |> Array.fold (fun (p, s) v -> v, s + distance p v) (0, 0)
        |> snd
        |> string
        |> output 1

        program
        |> Seq.groupBy id
        |> Seq.map (fun (k, v) -> k, Seq.length v)
        |> Map.ofSeq
        |> maxTotalDistance 0
        |> string
        |> output 2
