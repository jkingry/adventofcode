namespace AdventOfCode.FSharp.Y2026

// Day 2: Fulminating Farmland

module Day02 =
    open AdventOfCode.FSharp.Util
    open System

    let distance a b = (b - a + 5) % 6 + 1

    let run (input: byte array) (output: int -> string -> unit) =
        let values =
            input
            |> Array.map (fun v -> Array.IndexOf("roygbv"B, v))
            |> Array.filter (fun v -> v >= 0)

        values
        |> Array.fold (fun (p, s) v -> v, s + distance p v) (0, 0)
        |> snd
        |> string
        |> output 1

        let mutable x =
            values |> Seq.groupBy id |> Seq.map (fun (k, v) -> k, Seq.length v) |> Map.ofSeq

        let mutable p = 0
        let mutable travelledDistance = 0

        while not x.IsEmpty do
            let nextMove = x.Keys |> Seq.maxBy (distance p)
            let moveCount = x |> Map.find nextMove
            travelledDistance <- travelledDistance + distance p nextMove + 6 * (moveCount - 1)
            x <- x |> Map.remove nextMove
            p <- nextMove

        travelledDistance |> string |> output 2
