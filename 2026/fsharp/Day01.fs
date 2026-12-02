namespace AdventOfCode.FSharp.Y2026

// Day 1

module Day01 =
    open AdventOfCode.FSharp.Util
    open System

    let run (input: byte array) (output: int -> string -> unit) =
        let ranked = 
            input
            |> parseInts
            |> Seq.groupBy id
            |> Seq.map (fun (k, v) -> k, Seq.length v |> int64)
            |> Seq.toArray
            |> Seq.sortBy snd
            |> Seq.map fst
            |> Seq.toArray

        let top3mult x =
            x
            |> Seq.take 3 
            |> Seq.reduce (fun a b -> a * b)

        ranked |> Seq.rev |> top3mult |> string |> output 1
        ranked |> top3mult |> string |> output 2
