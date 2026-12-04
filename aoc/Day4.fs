namespace AdventOfCode

open System

module Day4 =

    type PatternChar =
        | Unknown
        | Known of char
    
    type Pattern = Map<int,PatternChar>
 
    let colors = "roygbv"
    
    let tasks (lines: string array) =
        lines |> Array.map (printfn "%A")

        let posMap (line:string): Map<char,Set<int>> =
            line.ToCharArray() |> Array.indexed |> Array.groupBy snd
            |> Array.map (fun (a,b) -> a,b |> Array.map fst |> Set.ofArray)
            |> Map.ofArray
   
        let openPattern (length: int) =
            seq {0..length-1} |> Seq.map (fun i -> (i,Unknown)) |> Map.ofSeq
       
        let rec attemptPSize (pSize:int) (pattern:Pattern) (line:(char*int) list): Boolean =
            match line with
            | [] -> true
            | (c,i)::rest ->
                let oi = i 
                let i = i % pSize
                let pc = pattern[i]
                printfn $"Matching {(c,oi)}->{(c,i)} pattern={pattern} pc={pc} pSize={pSize}"
                match pc with
                | Unknown ->
                    let pattern = pattern.Add(i, Known c)
                    attemptPSize pSize pattern rest
                | Known pc when pc = c ->
                    attemptPSize pSize pattern rest 
                | Known _ -> false 
         
        let rec solveBarcode (pSize:int) (line:string) : int =
            let chars = line.ToCharArray() |> Array.indexed |> Array.map (fun ic -> snd ic, fst ic)
                        |> Array.toList |> List.filter (fun (c,i) -> c <> '?')
            
            printfn $"{chars}"
            let sizeOk = attemptPSize pSize (openPattern pSize) chars
            if sizeOk then pSize
            else solveBarcode (pSize+1) line 
            
        let patternLengths = lines |> Array.map (solveBarcode 1)
       
        let answer1 = patternLengths |> Array.sum
        
        printfn $"Answer 1 : {answer1}"
        
        let longLine = String.concat "" lines 
      
        printfn $"Long line"
         
        let answer2 = solveBarcode 1 longLine
        
        printfn $"Answer 2 : {answer2}"