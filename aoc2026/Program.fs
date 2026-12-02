open System.Diagnostics
open aoc2026

let sw = Stopwatch()

sw.Start()
day01.solve () |> ignore
day02.solve () |> ignore
sw.Stop()

printfn $"Time taken - %A{sw.Elapsed}"
