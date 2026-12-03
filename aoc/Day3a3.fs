module aoc.Day3a3

    let tasks (lines:string array) =
        let maxX = lines[0].Length - 1
        let maxY = lines.Length - 1
        printfn $"{lines[0][1]}"
    
        let onlyTrees (y:int, line:string) =
            // seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.map (fun x -> (x,y)) |> Seq.toList
            seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.toList
            |> List.map (fun x -> x,y)
           
        let trees = lines |> Array.indexed |> Array.map onlyTrees |> Array.toList |> List.concat |> List.sort
        
        trees |> printfn "%A"
        
        let trees = trees |> Set.ofList
        
        trees |> printfn "%A"
       
        let is_square (trees: Set<int*int>) (x1,y1) (x2,y2) =
            let dx = x2-x1
            let dy = y1-y2
            let bottom=(x1+dy, y1+dx)
            let right=(x2+dy, y2+dx)
            printfn $"is_square d={(dx,dy)} left={(x1,y1)} top={(x2,y2)} bottom={bottom} right={right}"
            let has_bottom = trees |> Set.contains bottom
            let has_right = trees |> Set.contains right
            has_bottom && has_right 
         
        let rec solveFirst (trees: Set<int*int>) =
            let (x,y) = trees |> Set.minElement
            let rest = trees |> Set.remove (x,y)
            let tops= rest |> Set.filter (fun (_,y1) -> y1 <= y)
            printfn $"xy={(x,y)} tops={tops}"
            let squares = tops |> Set.filter (is_square trees (x,y)) |> Set.count
            printfn $"squares={squares}"
            squares 
        
        let rec solveAll (trees:Set<int*int>) : int  =
            if trees.Count < 4 then 0
            else
                let count = solveFirst trees
                let trees = Set.remove (trees |> Set.minElement) trees
                count + (solveAll trees) 
         
        let all_squares = solveAll trees
        
        printfn $"All squares: {all_squares}"
