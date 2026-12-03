module D5.Build.Actions

open System
open System.Diagnostics
open System.IO
open System.Text.Json.Nodes

let rec private locate (directory: DirectoryInfo) =
    if File.Exists(Path.Combine(directory.FullName, "kit.lock.json")) then
        directory.FullName
    elif isNull directory.Parent then
        failwith "Cannot find the D5 checkout"
    else
        locate directory.Parent

let root = locate (DirectoryInfo(AppContext.BaseDirectory))
let absolute path = Path.Combine(root, path)

let ensure dir =
    Directory.CreateDirectory(dir) |> ignore

let json path = JsonNode.Parse(File.ReadAllText path)

let private execute dir exe (args: string list) env input timeout onOutput =
    let pi =
        ProcessStartInfo(
            exe,
            WorkingDirectory = dir,
            UseShellExecute = false,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            RedirectStandardInput = Option.isSome input
        )

    for arg in args do
        pi.ArgumentList.Add arg

    for k, v in env do
        pi.Environment[k] <- v

    use child = Process.Start pi
    let output = child.StandardOutput.ReadToEndAsync()
    let errors = child.StandardError.ReadToEndAsync()

    match input with
    | Some(value: string) ->
        child.StandardInput.Write value
        child.StandardInput.Close()
    | None -> ()

    if not (child.WaitForExit(timeout: int)) then
        child.Kill(true)
        child.WaitForExit()
        onOutput output.Result errors.Result
        failwith (exe + " timed out")

    onOutput output.Result errors.Result

    if child.ExitCode <> 0 then
        failwith (exe + " failed: " + output.Result + errors.Result)

    output.Result, errors.Result

let runProcess dir exe args env input =
    execute dir exe args env input -1 (fun _ _ -> ())

let benchmarkProcess dir args env logfile =
    let program, arguments =
        match args with
        | "run" :: _ when OperatingSystem.IsLinux() -> "xvfb-run", "-a" :: "dotnet" :: args
        | _ -> "dotnet", args

    execute dir program arguments env None 300000 (fun stdout stderr -> File.WriteAllText(logfile, stdout + stderr))
    |> ignore

let run directory exe args =
    let output, errors = runProcess directory exe args [] None
    Console.Write errors
    output

let snapshot target =
    let target = Path.GetFullPath target
    ensure target

    for item in ((json (absolute "kit.lock.json"))["repositories"]).AsArray() do
        let repo = Path.Combine(target, item["name"].GetValue<string>())

        if Directory.Exists repo || File.Exists repo then
            failwith ("Snapshot exists: " + repo)

        run root "git" [ "init"; repo ] |> ignore

        run repo "git" [ "remote"; "add"; "origin"; item["url"].GetValue<string>() ]
        |> ignore

        run repo "git" [ "fetch"; "--depth"; "1"; "origin"; item["commit"].GetValue<string>() ]
        |> ignore

        run repo "git" [ "checkout"; "--detach"; "FETCH_HEAD" ] |> ignore

let prepareConsumer (name: string) (traced: string) =
    let src = absolute ("tests/ConsumerFixtures/" + name)
    let dst = absolute ("artifacts/" + name)
    ensure dst
    let suffix = if traced = "true" then ".Traced" else ""

    for input in Directory.GetFiles src do
        let filename = Path.GetFileName input

        if filename.EndsWith ".in" then
            let output = Path.Combine(dst, filename.Substring(0, filename.Length - 3))
            File.WriteAllText(output, File.ReadAllText(input).Replace("$suffix", suffix))
        else
            File.Copy(input, Path.Combine(dst, filename), true)

let enableModules folder =
    File.WriteAllText(absolute ("artifacts/fable/" + folder + "/package.json"), "{\"type\":\"module\"}\n")

let scratch category action =
    let work = absolute ("artifacts/" + category + "/" + Guid.NewGuid().ToString("N"))
    ensure work

    try
        action work
    finally
        Directory.Delete(work, true)
