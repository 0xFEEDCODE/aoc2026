module aoc2026.day02

open System
open System.Collections.Generic
open System.Linq
open aoc2026.util

type color = | R = 0 | O = 1 | Y = 2 | G = 3 | B = 4 | V = 5

let colorValues = Enum.GetValues<color>()

let getLastColor = colorValues.Last()

let getDist s e =
    if s < e then
        int (e - s)
    else
        int ((getLastColor - s) + e) + 1

let solve () =
    let inp = aocIO.readInput() |> Seq.head
    
    let parsed: color array =
        inp
        |> Seq.map (fun x -> Enum.Parse(typeof<color>, string x, ignoreCase = true))
        |> Seq.cast<color>
        |> Seq.toArray

    let ans1 =
        parsed
        |> Seq.fold (fun (currPos, acc) x -> (x, (getDist currPos x + acc))) (color.R, 0)
        |> snd

    let dict =
        Dictionary(
            colorValues
            |> Seq.map (fun x -> KeyValuePair(x, parsed |> Seq.where (fun y -> x = y) |> Seq.length))
        )

    let distances =
        Dictionary(
            [ for c in colorValues -> (c, Dictionary([ for c2 in colorValues -> KeyValuePair(c2, getDist c c2) ])) ]
            |> Seq.map (fun (x, y) -> KeyValuePair(x, y))
        )

    let getFurthestPath p =
        distances[p]
        |> Seq.sortByDescending (_.Value)
        |> Seq.find (fun x -> dict[x.Key] > 0)

    let mutable cp = color.R
    let mutable totalDistance = 0

    Seq.initInfinite id
    |> Seq.takeWhile(fun _ -> dict.Values.Sum() > 0)
    |> Seq.iter(fun _ -> 
        let best = getFurthestPath cp
        dict[best.Key] <- dict[best.Key] - 1
        totalDistance <- totalDistance + best.Value
        cp <- best.Key
    )
        
    printfn $"%A{(ans1, totalDistance)}"
