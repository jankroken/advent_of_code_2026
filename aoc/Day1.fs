namespace AdventOfCode

open System.IO

module Day1 =
    let input = File.ReadAllLines "/Users/jan/advent_of_code_2026/input1.txt"

    let tasks (lines: string array) =
        let answer1 = input
                        |> Array.groupBy id |> Array.map snd |> Array.map (fun i -> (i.Length, i[0])) |> Array.sort
                        |> Array.rev
                        |> Array.take 3 |> Array.map snd |> Array.map int64 |> Array.reduce (*)

        let answer2 = input
                        |> Array.groupBy id |> Array.map snd |> Array.map (fun i -> (i.Length, i[0])) |> Array.sort
                        |> Array.take 3 |> Array.map snd |> Array.map int64 |> Array.reduce (*)

        answer1 |> printfn "Answer 1: %A"
        answer2 |> printfn "Answer 1: %A"

