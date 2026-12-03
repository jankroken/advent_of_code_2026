module aoc.Day3

    let tasks (lines:string array) =
        let maxX = lines[0].Length - 1
        let maxY = lines.Length - 1
        printfn $"{lines[0][1]}"
    
        let onlyTrees (line:string) =
            // seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.map (fun x -> (x,y)) |> Seq.toList
            seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.toList
        
        let rec toPairs (trees:int list) =
            match trees with
            | [] -> []
            | [x] -> []
            | x1::rest ->
                let firstPairs = rest |> List.map (fun x2 -> (x1,x2))
                let rest = toPairs rest
                List.concat [firstPairs;rest]
      
        let allPairs lines = lines |> Array.map onlyTrees |> Array.map toPairs 
         
        lines |> Array.map (printfn "%A")
        let pairs0 = toPairs (onlyTrees lines[0])
        onlyTrees lines[0] |> printfn "trees[0] -> %A"
        pairs0 |> printfn "pairs[0] -> %A"
        
        let pairs = allPairs lines |> Array.toList |> List.concat |> List.groupBy id
                    |> List.map (fun (x, xl) -> (x, xl.Length))
                    
        let squares = pairs |> List.map snd |> List.filter (fun x -> x > 1)
                      |> List.groupBy id |> List.map (fun (c,cs) -> c, cs.Length)
                      
        let rec duos (count:int) =
            if count < 2 then 0L
            else ((count |> int64) - 1L) + duos (count - 1)
            
        
        printfn $"Pairs {pairs}"
        printfn $"Squares {squares}"
        printfn $"duos 1={duos 1} 2={duos 2} 3={duos 3} 4={duos 4} 5={duos 5}"

        let squares = squares |> List.map (fun (p,pc) -> (duos p, pc |> int64))
        
        printfn $"duo squares={squares}"

        squares |> List.map (printfn "%A")
        
        squares |> List.map (fun (c,cc) -> c*cc) |> List.sum |> printfn "Answer 1: %A"
