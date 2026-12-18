namespace AdventOfCode.FSharp.Y2026

// Day 6: Obscured Airfield

module Day06 =
    open AdventOfCode.FSharp.Util
    open System

    let parseLine (line: byte array) =
        let p, c = parseIntToDelim line 0 '-'B
        let mutable np = p
        let mutable other = []

        while np < line.Length do
            let p, d = parseIntToAny line np
            other <- d :: other
            np <- p + 1

        c, other

    let createMap m ((a: int, dirs: int list)) =
        (m, dirs)
        ||> List.fold (fun m d ->
            m
            |> Map.change a (function
                | Some v -> Some(d :: v)
                | None -> Some [ d ])
            |> Map.change d (function
                | Some v -> Some(a :: v)
                | None -> Some [ a ]))

    let run (input: byte array) (output: int -> string -> unit) =
        // Find the mid point by starting at 3 corners and use BFS into until all three intersect
        // The intersection will be the mid-point
        let grid =
            input |> bsplit '\n'B |> Array.map parseLine |> Array.fold createMap Map.empty

        let corners =
            grid
            |> Map.toSeq
            |> Seq.filter (fun (_, v) -> v.Length = 2)
            |> Seq.map fst
            |> Set.ofSeq

        let mutable current = corners |> Seq.take 3 |> Seq.map Set.singleton |> List.ofSeq
        let visited = System.Collections.BitArray 10_000

        for v in current do
            for x in v do
                visited[x] <- true

        let mutable found = None

        while found.IsNone && current |> List.exists Set.isEmpty |> not do
            let next =
                current
                |> List.mapi (fun i c ->
                    c
                    |> Seq.map (fun v -> grid |> Map.find v |> List.filter (fun x -> not visited[x]))
                    |> Seq.concat
                    |> Set.ofSeq)

            let matchedCorner = next |> List.exists (Set.exists corners.Contains)

            if matchedCorner then
                found <- Set.intersectMany next |> Seq.head |> Some

            current <- next

            for v in current do
                for x in v do
                    visited[x] <- true

        found |> Option.get |> string |> output 1

    type Transform =
        {
            A: int
            B: int
            D: int
            E: int
            Tx: int
            Ty: int
        }

    let apply t (x, y) =
        t.A * x + t.B * y + t.Tx, t.D * x + t.E * y + t.Ty

    let orientations =
        [
            1, 0, 0, 1 // identity
            0, -1, 1, 0 // rotate 90°
            -1, 0, 0, -1 // rotate 180°
            0, 1, -1, 0 // rotate 270°
            -1, 0, 0, 1 // flip x
            1, 0, 0, -1 // flip y
            0, 1, 1, 0 // flip across y = x
            0, -1, -1, 0 // flip across y = -x
        ]

    let findTransaformation src dst =
        let (x1, y1), (u1, v1) = src |> List.head, dst |> List.head

        orientations
        |> List.pick (fun (a, b, d, e) ->
            let t =
                {
                    A = a
                    B = b
                    D = d
                    E = e
                    Tx = u1 - (a * x1 + b * y1)
                    Ty = v1 - (d * x1 + e * y1)
                }

            if List.forall2 (fun p q -> apply t p = q) src dst then
                Some t
            else
                None)

    let runRow (input: byte array) (output: int -> string -> unit) =
        let idMap =
            input |> bsplit '\n'B |> Array.map parseLine |> Array.fold createMap Map.empty

        let corner = idMap |> Map.findKey (fun _ adj -> adj.Length = 2)

        let rec makeBorder (previous: int option) (border: int) : int list =
            let adj = idMap |> Map.find border

            let notMatched =
                match previous with
                | Some p -> adj |> List.filter (fun a -> a <> p)
                | None -> adj

            let next, terminate =
                notMatched
                |> List.pick (fun a ->
                    match idMap |> Map.find a |> List.length with
                    | 3 -> (a, false) |> Some
                    | 2 -> (a, true) |> Some
                    | _ -> None)

            if terminate then
                [ border; next ]
            else
                border :: makeBorder (Some border) next

        let border = makeBorder None corner

        let size = border.Length
        let grid = Array2D.zeroCreate size size

        border |> List.iteri (fun col light -> grid[0, col] <- light)

        for row = 1 to size - 1 do
            for col = 0 to size - 1 do
                let prevLight = grid[row - 1, col]

                let mapped =
                    OrthoGrid.movesToSeq (size, size) (row - 1, col)
                    |> Seq.choose (fun (row, col) ->
                        let light = grid[row, col]
                        if light > 0 then Some light else None)
                    |> Seq.toArray

                let light =
                    idMap
                    |> Map.find prevLight
                    |> List.find (fun light -> mapped |> Array.contains light |> not)

                grid[row, col] <- light

        grid[size / 2, size / 2] |> string |> output 1

        let expected = [ 47, 30; 29, 59; 56, 35 ]

        let current =
            [ 1..3 ]
            |> List.map (fun light -> grid |> Array2D.findIndex (fun a -> a = light))

        let t = findTransaformation current expected

        grid
        |> Array2D.findIndex (fun a -> a = 2026)
        |> apply t
        ||> sprintf "%d,%d"
        |> output 2
