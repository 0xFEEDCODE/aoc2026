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
    
    let findSquares y x considerRotations =
        let squareFinder() =
            let mutable nSquaresFound = 0
            let incrFound() =
                nSquaresFound <- nSquaresFound + 1
                
            let rec squareFinderRotation offset rotOffset incrementOffset =
                if  isInBounds (y+offset) (x+offset) then
                    // p1 is the y x argument passed to findSquares
                    let p2 = (y+offset), (x-rotOffset) // 0 - 1
                    let p3 = (y+rotOffset), (x+offset) // 1 0
                    let p4 = (y+offset+rotOffset), (x+offset-rotOffset) // 1 -1
                    
                    let isSquare = p2 ||> isTree && p3 ||> isTree && p4 ||> isTree
                    if isSquare then
                        incrFound()
                    
                    if(considerRotations && rotOffset = 0) then
                        for rot in 1..nRows do (squareFinderRotation offset rot false)
                        
                    if incrementOffset = true then
                        squareFinderRotation (offset+1) 0 true
                    ()
            squareFinderRotation 1 0 true
            nSquaresFound
            
        if isTree y x then
            squareFinder()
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
    
    
