module aoc.Day3a3

open System

    let tasks (lines:string array) =
        let maxX = lines[0].Length - 1
    
        let onlyTrees (y:int, line:string) =
            seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.toList
            |> List.map (fun x -> x,y)
           
        let trees = lines |> Array.indexed |> Array.map onlyTrees |> Array.toList |> List.concat |> Set.ofList 
        
        let is_square (trees: Set<int*int>) (x1,y1) (x2,y2) =
            let dx = x2-x1
            let dy = y1-y2
            let bottom=(x1+dy, y1+dx)
            let right=(x2+dy, y2+dx)
            let has_bottom = trees |> Set.contains bottom
            let has_right = trees |> Set.contains right
            has_bottom && has_right 
         
        let rec solveFirst (trees: Set<int*int>) =
            let (x,y) = trees |> Set.minElement
            let rest = trees |> Set.remove (x,y)
            let tops= rest |> Set.filter (fun (_,y1) -> y1 <= y)
            let squares = tops |> Set.filter (is_square trees (x,y)) |> Set.count
            squares 
        
        let rec solveAll (trees:Set<int*int>) : int  =
            if trees.Count < 4 then 0
            else
                let count = solveFirst trees
                let trees = Set.remove (trees |> Set.minElement) trees
                count + (solveAll trees) 
       
        let t1 = DateTimeOffset.UtcNow.ToUnixTimeMilliseconds() 
        let all_squares = solveAll trees
        let t2 = DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()
        printfn $"Runtime: {t2-t1} ms"
        
        printfn $"Answer 2: {all_squares}"
