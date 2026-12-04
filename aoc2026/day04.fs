module aoc2026.day04

open System
open System.Collections.Generic
open System.Linq
open aoc2026.util
type color = | R = 0 | O = 1 | Y = 2 | G = 3 | B = 4 | V = 5

type instruction =  Color of color | Wildcard 

let colorValues = Enum.GetValues<color>() |> Seq.toList

let solve () =
    let inp = aocIO.readInput() |> Seq.toArray
    
    let findBestInstruction (target : string) =
        
        let targetLength = target.Length
        let target: instruction array =
            target
            |> Seq.map(fun ch ->
                if ch = '?' then
                    Wildcard
                else
                    Color(Enum.Parse(typeof<color>, string ch, ignoreCase = true) :?> color))
            |> Seq.toArray
            
        let matchesTarget (value : color array) =
            if (value |> Seq.length <> targetLength) then
                false
            else
                target |> smapi |> Seq.forall(fun (i, instruction) ->
                    match instruction with
                    | Wildcard -> true
                    | Color c -> c = value[i]
                )
            
        let rec loop (instructions : color array) idx =
            
            let finalInstructions = Seq.initInfinite(fun _ -> instructions) |> Seq.concat |> Seq.take targetLength |> Seq.toArray
            if matchesTarget finalInstructions then
                instructions.Length
            else 
                let nextIdx = idx+1
                
                let previousInstruction = instructions |> Seq.tail
                let nextInstruction = target[nextIdx]
                
                let nextChoices =
                    match nextInstruction with
                    | Wildcard -> colorValues
                    | Color color -> [color]
                    |> Seq.except(previousInstruction)

                nextChoices
                |> Seq.map(fun choice ->loop (instructions |> Array.append [| choice |]) nextIdx)
                |> Seq.min
                
        loop Array.empty 0
        
    let a  = findBestInstruction inp[0]
    printfn $"%A{a}"
    0
    
    
