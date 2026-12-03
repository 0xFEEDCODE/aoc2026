module aoc2026.day03

open aoc2026.util

type Coord2D = int * int

let solve () =
    let inp = aocIO.readInput() |> Seq.toArray
    
    let nRows = (inp |> Seq.length)
    let nCols = (inp |> Seq.head |> Seq.length)
    
    let mutable grid : char array array = Grid.createGrid nRows nCols
    for y in 0..nRows-1 do
        for x in 0..nCols-1 do
            grid[y][x] <- inp[y][x]
    
    let getField y x = grid[y][x]
    let isTree ch = ch = '#'
    let isInBounds y x =
        y >= 0 && x >= 0 && y <= nRows-1 && x <= nCols-1
        
    let isTree y x =
        if isInBounds y x then
            getField y x |> isTree
        else
            false
            
    let addOffset (y,x) (yO,xO) = (y+yO, x+xO)
    
    let findSquares y x considerRotations =
        let p1 = (y,x)
        
        let findSquaresCore squareLength =
            let rec rotate rotOffset : int =
                // p1 is the y x argument passed to findSquares - the root point
                let p2 = addOffset p1 (squareLength, rotOffset * -1) //  0 -1
                let p3 = addOffset p1 (rotOffset, squareLength) // +1  0
                let p4 = addOffset p1 (squareLength+rotOffset, squareLength-rotOffset) // +1 -1
                
                let isSquare =
                    p2 ||> isTree && p3 ||> isTree && p4 ||> isTree
                    
                let squaresCount = (if isSquare then 1 else 0) +
                                   if (considerRotations && rotOffset = 0) then ([ for rot in 1..nRows do rotate rot ] |> Seq.sum) else 0
                
                squaresCount
                
            rotate 0
            
        if p1 ||> isTree then
            let res = (+) 1 |> Seq.initInfinite
                      |> Seq.takeWhile(fun offset -> (addOffset p1 (offset, offset)) ||> isInBounds)
                      |> Seq.map(findSquaresCore)
                      |> Seq.sum
            res
        else
            0

    let mutable nSquares = 0
    let mutable nSquaresWithRotation = 0
    
    for y in 0..nRows-1 do
        for x in 0..nCols-1 do
            let nSquaresFound = findSquares y x false
            nSquares <- nSquares + nSquaresFound
            
            let nSquaresFoundWithRotations = findSquares y x true
            nSquaresWithRotation <- nSquaresWithRotation + nSquaresFoundWithRotations
            
    printfn $"%A{(nSquares, nSquaresWithRotation)}"
    
    
