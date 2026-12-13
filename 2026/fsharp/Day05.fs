namespace AdventOfCode.FSharp.Y2026

// Day 5: Rhythmic Factory

module Day05 =
    open AdventOfCode.FSharp.Util

    type Button =
        | Append of value: int
        | Multiply of value: int
        | Divide of value: int
        | Replace of src: int * dest: int
        | Octal
        | Backspace

    let parseButton =
        function
        | Regex "\[([0-9])\]" [ n ] -> Append(int n)
        | Regex "\[\*([0-9])\]" [ n ] -> Multiply(int n)
        | Regex "\[\/([0-9])\]" [ n ] -> Divide(int n)
        | Regex "\[([0-9])->([0-9])\]" [ a; b ] -> Replace(a |> int, b |> int)
        | "[oct]" -> Octal
        | "[bksp]" -> Backspace
        | _ -> failwith "Invalid input"

    let parseButtons (input: byte array) : Button array =
        input |> text |> split " " |> Array.map parseButton

    let replaceDigit (a: int) (b: int) (n: int) : int =
        let rec loop w =
            let digit = w % 10
            let swapped = if digit = a then b else digit

            if w < 10 then swapped else loop (w / 10) * 10 + swapped

        loop n

    let toOctal n =
        let rec loop w =
            let digit = w % 8
            if w < 8 then digit else loop (w / 8) * 10 + digit

        loop n

    let apply (b: Button) (input: int) : int =
        match b with
        | Append n -> input * 10 + n
        | Multiply n -> input * n
        | Divide n -> input / n
        | Octal -> toOctal input
        | Backspace -> input / 10
        | Replace(a, b) -> replaceDigit a b input

    let run (input: byte array) (output: int -> string -> unit) =
        let buttons = parseButtons input

        let mutable visited = [ 0 ] |> Set.ofList
        let mutable visited3 = [ 0 ] |> Set.ofList
        let mutable queue = [ (0, 0) ]

        while not queue.IsEmpty do
            match queue with
            | (buttonsPressed, value) :: xs ->
                queue <- xs

                for b in buttons do
                    let newValue = apply b value
                    let newButtonsPressed = buttonsPressed + 1

                    if
                        newValue < 10000
                        && (newButtonsPressed <= 3 || visited |> Set.contains newValue |> not)
                    then
                        visited <- visited |> Set.add newValue

                        if newButtonsPressed <= 3 then
                            visited3 <- visited3 |> Set.add newValue

                        queue <- (newButtonsPressed, newValue) :: queue
            | _ -> failwith "unreachable"

        visited3 |> Seq.sum |> string |> output 1
        visited |> Seq.sum |> string |> output 2
