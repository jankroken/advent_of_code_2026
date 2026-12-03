module aoc.Day3a2

    let tasks (lines:string array) =
        let maxX = lines[0].Length - 1
        let maxY = lines.Length - 1
        printfn $"{lines[0][1]}"
    
        let onlyTrees (line:string) =
            // seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.map (fun x -> (x,y)) |> Seq.toList
            seq{0 .. maxX} |> Seq.filter (fun x -> line[x] = '#') |> Seq.toList
        
        let rec toPairs y (trees:int list) =
            match trees with
            | [] -> []
            | [x] -> []
            | x1::rest ->
                let firstPairs = rest |> List.map (fun x2 -> y, (x1,x2))
                let rest = toPairs y rest
                List.concat [firstPairs;rest]
      
        let allPairs lines = lines |> Array.map onlyTrees |> Array.map toPairs
        
        let allPairs = lines |> Array.indexed |> Array.map (fun (y,trees) -> y, trees |> onlyTrees |> toPairs y )
                       |> Array.toList  |> List.map snd |> List.concat |> List.groupBy snd
                       |> List.map (fun (pairs, ltl) -> (pairs, ltl |> List.map fst))
       
        let rectangles (pair, lines) =
            let yp = toPairs pair lines
            yp
        
        let rects = allPairs |> List.map rectangles |> List.concat 
        
        let isSquare ((y1,y2),(x1,x2)) =
            y2 - y1 = x2 - x1
        
        let rectsFilt = rects |> List.map (fun r -> r, isSquare r)
         
        allPairs |> List.map (printfn "%A") 
        rects |> List.map (printfn "Rects %A") 
        rectsFilt |> List.map (printfn "RectsFilt %A") 

        rectsFilt |> List.filter snd |> List.length |> printfn "Answer 1: %A"
