module aoc2026.day01

open aoc2026.util

let useSampleInput = 0

let inp = ""


let solve () =
    let cnt = inp.Split "\n" |> Seq.map int |> Seq.countBy id |> Seq.sortByDescending snd |> Seq.take 3
              |> Seq.map fst |> Seq.fold (fun acc x -> acc * x) 1

    printfn $"%A{cnt}"
    let cnt2 = inp.Split "\n" |> Seq.map int |> Seq.countBy id |> Seq.sortBy snd |> Seq.take 3
              |> Seq.map fst |> Seq.fold (fun acc x -> acc * x) 1
              
    printfn $"%A{cnt2}"
