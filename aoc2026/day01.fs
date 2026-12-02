module aoc2026.day01

open aoc2026.util

let solve () =
    let inp = aocIO.readInput()
    let cnt =
        inp
        |> Seq.map int
        |> Seq.countBy id
        |> Seq.sortByDescending snd
        |> Seq.take 3
        |> Seq.map fst
        |> Seq.fold (fun acc x -> acc * x) 1

    printfn $"%A{cnt}"

    let cnt2 =
        inp
        |> Seq.map int
        |> Seq.countBy id
        |> Seq.sortBy snd
        |> Seq.take 3
        |> Seq.map fst
        |> Seq.fold (fun acc x -> acc * x) 1

    printfn $"%A{cnt2}"
