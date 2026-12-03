module aoc.Day2

    let tasks (lines:string array) =
        let colors = "roygbv".ToCharArray()
        let prio = "rvbgyo".ToCharArray()
        let poss = colors |> Array.indexed |> Array.map (fun (a,b) -> (b,a)) |> Map.ofArray
        let prioPoss = prio |> Array.indexed |> Array.map (fun (a,b) -> (b,a)) |> Map.ofArray 
        let dist (curr:char, next:char) =
            let next = (6 - poss[curr] + poss[next]) % 6
            if next = 0 then 6 else next 
      
        let program = lines[0].ToCharArray() |> Array.toList
        
        let rec move (total:int) (pos:char) (program:char list) =
            match program with
            | [] -> total
            | n::rest -> 
                let travel = dist (pos, n)
                printfn $"{pos}->{n}: {travel}"
                let total = total + travel
                move total n rest 
       
        let obbvb = move 0 'r' ("obbvb".ToCharArray() |> Array.toList) 
        
        printfn $"obbvb: {obbvb}"
        
        let answer1 = move 0 'r' program 
        printfn $"Answer 1: {answer1}"
        
        let sortedProgram = program |> List.map (fun (c) -> (prioPoss[c],c)) |> List.sort |> List.map snd
        
        printfn $"Sorted: {sortedProgram |> List.toArray |> (fun cs -> System.String(cs)) }"
        
        let answer2 = move 0 'r' sortedProgram
        
        printfn $"Sorted: {sortedProgram |> List.toArray |> (fun cs -> System.String(cs)) }"
        printfn $"Answer 2: {answer2}"

        let answer2b =
            let m = program |> List.min
            let most = program.Length * 6
            let i = prio |> Array.findIndex (fun c -> c = 'o')
            printfn $"m={m} i={i}"
            most
        printfn $"Answer 2 (b) = {answer2b}"