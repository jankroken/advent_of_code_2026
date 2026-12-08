namespace AdventOfCode

open System.Linq


module Day8 =

    let rec extend (target:int) (pass:string) (step:int) =
        // printfn $"extend {target} {pass} {step}"
        if pass.Length > target then pass
        else
            let extension = pass.Substring(step-1, step)
            let extension = extension.Reverse () |> Seq.toArray |> System.String
            let pass = String.concat ""  [pass;extension]
            extend target pass (step+1)
            
    let tasks (input: string array) =
        input |> Array.map (printfn "%A")
        let seed = (input[0].Split(" "))[1]
        let start = (input[1].Split(" "))[2] |> int 
        let length = (input[2].Split(" "))[2] |> int
        let extended = extend (start+length) seed 1
        let pass = extended.Substring(start-1, length)
        printfn $"Answer1: {pass}"
        
