module D5.ProofRunner.Program

[<EntryPoint>]
let main argv =
    match argv with
    | [| "scenarios"; output |] -> Scenarios.emitExpected output
    | [| "differential"; count; seed; directory |] -> Differential.generate (int count) (int seed) directory
    | _ -> invalidArg "argv" "Expected scenarios <output> or differential <count> <seed> <output-dir>"
    0
