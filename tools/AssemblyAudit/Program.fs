module D5.AssemblyAudit.Program

[<EntryPoint>]
let main (argv: string array) =
    if argv.Length < 2 then invalidArg "argv" "Expected audit mode and assembly directory"
    match argv[0] with
    | "docs" -> Documentation.inspect argv[1] argv[2..]
    | "mutable" -> MutableSignatures.inspect argv[1] argv[2..]
    | mode -> invalidArg "mode" mode
    0
