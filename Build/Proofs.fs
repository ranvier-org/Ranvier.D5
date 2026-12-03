module D5.Build.Proofs

open System
open System.IO
open System.Text.RegularExpressions

let private dir = Actions.absolute "proofs"
let private proof name = Path.Combine(dir, name)

let private dotnet =
    match Environment.GetEnvironmentVariable "RANVIER_DOTNET" with
    | null
    | "" -> "dotnet"
    | path -> path

let private distro =
    Environment.GetEnvironmentVariable("RANVIER_WSL_DISTRO")
    |> Option.ofObj
    |> Option.defaultValue "Ubuntu"

let private setup =
    "export PATH=\"$HOME/.local/bin:$PATH\" OPAMYES=1; if [ -d \"$HOME/.local/gmp/lib\" ]; then export CPATH=\"$HOME/.local/gmp/include${CPATH:+:$CPATH}\" LIBRARY_PATH=\"$HOME/.local/gmp/lib${LIBRARY_PATH:+:$LIBRARY_PATH}\" LD_LIBRARY_PATH=\"$HOME/.local/gmp/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"; fi; if [ -n \"$OPAM_SWITCH_PREFIX\" ]; then exec \"$@\"; fi; exec opam exec --switch=ranvier-proofs -- \"$@\""

let private tool work args input =
    let shell =
        match args with
        | ("ocamlopt" | "./driver") :: _ -> "if command -v \"$1\" >/dev/null; then exec \"$@\"; fi; " + setup
        | _ -> setup

    let bash = [ "-lc"; shell; "_" ] @ args

    let program, arguments =
        if OperatingSystem.IsWindows() then
            "wsl.exe", [ "-d"; distro; "--cd"; work; "--exec"; "bash" ] @ bash
        else
            "bash", bash

    let stdout, stderr = Actions.runProcess work program arguments [] input
    Console.Error.Write stderr
    stdout.Replace("\r\n", "\n")

let runTool args =
    if List.isEmpty args then
        invalidArg "args" "Expected proof tool and arguments"

    tool dir args None |> Console.Write

let build () =
    tool dir [ "rocq"; "makefile"; "-f"; "_CoqProject"; "-o"; "Makefile.rocq" ] None
    |> Console.Write

    tool dir [ "make"; "-f"; "Makefile.rocq"; "-j" + string Environment.ProcessorCount ] None
    |> Console.Write

let differential count seed =
    Actions.scratch "differential" (fun work ->
        for name in [ "engine.ml"; "engine.mli"; "driver.ml" ] do
            File.Copy(proof ("differential/" + name), Path.Combine(work, name))

        tool
            work
            [ "ocamlopt"
              "-w"
              "-a"
              "engine.mli"
              "engine.ml"
              "driver.ml"
              "-o"
              "driver" ]
            None
        |> Console.Write

        Actions.run
            Actions.root
            dotnet
            [ "run"
              "--project"
              "proofs/ConformanceRunner"
              "-c"
              "Release"
              "--"
              "differential"
              string count
              string seed
              work ]
        |> Console.Write

        let contents name =
            File.ReadAllText(Path.Combine(work, name)).Replace("\r", "")

        let programs = contents "programs.txt"
        let actual = tool work [ "./driver" ] (Some programs)
        let expected = contents "fsharp.txt"

        if actual <> expected then
            let first =
                Seq.zip (expected.Split '\n') (actual.Split '\n')
                |> Seq.tryFindIndex (fun (a, b) -> a <> b)

            match first with
            | Some i ->
                failwith (
                    "Differential mismatch for seed "
                    + string seed
                    + ": "
                    + programs.Split('\n')[i]
                    + "\nF#: "
                    + expected.Split('\n')[i]
                    + "\nRocq: "
                    + actual.Split('\n')[i]
                )
            | None -> failwith "Differential output length differs"

        Console.WriteLine("Differential observations matched at seed " + string seed))

let private comments () =
    for file in
        File.ReadLines(proof "_CoqProject")
        |> Seq.filter (fun name -> name.StartsWith("theories/") && name.EndsWith(".v")) do
        let lines = File.ReadAllLines(proof file)

        for i = 0 to lines.Length - 1 do
            let decl = Regex.Match(lines[i], @"^\s*(?:Theorem|Corollary)\s+([A-Za-z0-9_']+)")

            if decl.Success then
                let mutable start = i - 1

                while start >= 0 && not (lines[start].TrimStart().StartsWith "(*") do
                    start <- start - 1

                let title =
                    if
                        start < 0
                        || i = 0
                        || not (lines[i - 1].TrimEnd().EndsWith "*)")
                        || not (lines[start].TrimStart().StartsWith "(**md")
                    then
                        ""
                    else
                        let first = lines[start].TrimStart().Substring(5).Trim()
                        if first.Length > 0 then first else lines[start + 1].Trim()

                if not (Regex.IsMatch(title, @"^\*\*(.+)\*\*\s*$")) then
                    failwith (file + " missing documentation for " + decl.Groups[1].Value)

let check () =
    build ()

    let read name =
        File.ReadAllText(proof name).Replace("\r", "")

    let output =
        tool dir [ "rocq"; "compile"; "-Q"; "theories"; "RanvierD5"; "theories/Audit.v" ] None

    let expected =
        Regex.Matches(read "theories/Audit.v", @"(?m)^\s*Print Assumptions ").Count

    if
        Regex.Matches(output, @"(?m)^Closed under the global context").Count <> expected
        || Regex.IsMatch(output, @"(?m)^Axioms:")
    then
        failwith "Unclosed assumptions in Audit.v"

    let files = Directory.GetFiles(proof "theories", "*.v", SearchOption.AllDirectories)

    if files.Length = 0 then
        failwith "Proof sources missing"

    let forbidden =
        @"(?<![\w'])(?:Axioms?|Admitted|admit|give_up|Admit\s+Obligations)(?![\w'])|^\s*(?:(?:#\[[^\]]*\]|Local|Global|Program|Polymorphic|Monomorphic|Private|Cumulative|NonCumulative)\s*)*(?:Parameters?|Conjectures?)(?![\w'])"

    for file in files do
        for line in File.ReadLines file do
            if Regex.IsMatch(line, forbidden) then
                failwith ("Forbidden proof construct: " + file + ": " + line)

    let scenarios =
        Regex.Matches(read "theories/Conformance/Expected.v", @"(?m)^Definition exp_(\w+)")

    let checks = read "theories/Conformance/Check.v"

    if scenarios.Count = 0 then
        failwith "No conformance scenarios"

    for m in scenarios do
        let name = m.Groups[1].Value

        if
            not (Regex.IsMatch(checks, "(?m)^Example check_" + name + "(?: |$)"))
            || not (Regex.IsMatch(checks, "(?m)exp_" + name + @"\.$"))
        then
            failwith ("Missing conformance check " + name)

    Actions.scratch "conformance" (fun work ->
        let regenerated = Path.Combine(work, "Expected.v")

        Actions.run
            Actions.root
            dotnet
            [ "run"
              "--project"
              "proofs/ConformanceRunner"
              "-c"
              "Release"
              "--"
              "scenarios"
              regenerated ]
        |> Console.Write

        if
            File.ReadAllText(regenerated).Replace("\r", "")
            <> read "theories/Conformance/Expected.v"
        then
            failwith "Stale expected scenarios")

    for f in [ "engine.ml"; "engine.mli" ] do
        if read f <> read ("differential/" + f) then
            failwith ("Stale extraction: " + f)

    differential 400 1

let site () =
    build ()
    comments ()
    let work = proof "site"
    Actions.ensure (Path.Combine(work, ".work"))

    let rocq =
        if OperatingSystem.IsWindows() then
            let opam = (tool dir [ "which"; "opam" ] None).Trim()
            $"wsl.exe -d {distro} --cd \"{dir}\" --exec {opam} exec --switch=ranvier-proofs -- rocq"
        elif not (String.IsNullOrEmpty(Environment.GetEnvironmentVariable("OPAM_SWITCH_PREFIX"))) then
            "rocq"
        else
            "opam exec --switch=ranvier-proofs -- rocq"

    for args in
        [ [ "build"; "-c"; "Release"; "--nologo"; "-v"; "q" ]
          [ "run"
            "-c"
            "Release"
            "--no-build"
            "--"
            "rocq-capture"
            "--rocq"
            rocq
            "--out"
            ".work/facts.json" ]
          [ "run"; "-c"; "Release"; "--no-build"; "--"; "build"; "--strict" ] ] do
        Actions.run work dotnet args |> Console.Write
