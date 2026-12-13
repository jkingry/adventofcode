namespace AdventOfCode.FSharp.Y2026

// Day 4: Perilous Pier

module Day04 =
    open AdventOfCode.FSharp.Util
    open System

    let isValidSizeLoop (line: byte array) programSize =
        let mutable p = 0
        let mutable failure = false
        let program = Array.create programSize '?'B

        while p < line.Length && not failure do
            let s = p % programSize

            if line[p] <> '?'B && program[s] <> line[p] then
                if program[s] = '?'B then
                    program[s] <- line[p]
                else
                    failure <- true

            p <- p + 1

        not failure

    let isValidSizeRec (line: byte array) (programSize: int) =
        let program = Array.create programSize '?'B

        let rec isValidProgramSize (index: int) =
            if index >= line.Length then
                true
            else
                let programIndex = index % program.Length

                if line[index] = '?'B || line[index] = program[programIndex] then
                    isValidProgramSize (index + 1)
                elif program[programIndex] = '?'B then
                    program[programIndex] <- line[index]
                    isValidProgramSize (index + 1)
                else
                    false

        isValidProgramSize 0

    type ProgramSizeFilter = byte array -> int -> bool

    let findMinProgramSize (filter: ProgramSizeFilter) (line: byte array) =
        seq { 1 .. line.Length } |> Seq.find (filter line)

    let internal runInternal (input: byte array) (output: int -> string -> unit) (filter: ProgramSizeFilter) =
        input
        |> bsplit '\n'B
        |> Array.map (findMinProgramSize filter)
        |> Array.sum
        |> string
        |> output 1

        input
        |> Array.filter (fun c -> c <> '\n'B)
        |> findMinProgramSize filter
        |> string
        |> output 2

    let run (input: byte array) (output: int -> string -> unit) = runInternal input output isValidSizeRec

    let runLoop (input: byte array) (output: int -> string -> unit) =
        runInternal input output isValidSizeLoop
