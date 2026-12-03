module D5.Build.Benchmarks

open System
open System.IO
open System.IO.Compression
open System.Text.Json
open System.Text.Json.Nodes

type Measurement = { Time: float; Bytes: int64 }

let private median (values: 'a array) = (Array.sort values)[values.Length / 2]
let private array (values: seq<JsonNode>) = JsonArray(Array.ofSeq values)

let private number (value: float) : JsonNode =
    if Double.IsFinite value then
        JsonValue.Create value
    else
        null

let private integer (value: int64) : JsonNode = JsonValue.Create value
let private text (value: string) : JsonNode = JsonValue.Create value
let private boolean (value: bool) : JsonNode = JsonValue.Create value

let private obj (values: (string * JsonNode) list) =
    let result = JsonObject()

    for name, value in values do
        result.Add(name, value)

    result

let compare (before: Map<string, Measurement> array) (after: Map<string, Measurement> array) =
    let pairs = before.Length

    if pairs < 3 || pairs % 2 = 0 || pairs <> after.Length then
        invalidArg "samples" "Expected odd matched process pairs"

    let keys m = m |> Map.keys |> Set.ofSeq
    let names = keys before[0]

    if names.IsEmpty then
        invalidArg "samples" "No measured workloads"

    for sample in Array.append before after do
        if keys sample <> names then
            invalidArg "samples" "Workloads must match"

        for measure in sample.Values do
            if not (Double.IsFinite measure.Time) || measure.Time < 0. || measure.Bytes < 0L then
                invalidArg "samples" "Invalid measurement"

    [| for name in names do
           let times side =
               Array.map (fun (s: Map<_, Measurement>) -> s[name].Time) side

           let allocations side =
               Array.map (fun (s: Map<_, Measurement>) -> s[name].Bytes) side

           let b, a = times before, times after
           let bb, ab = allocations before, allocations after

           let ratios first last =
               Array.map2 (fun x y -> if x = 0. && y = 0. then 1. else y / x) first last
               |> median

           let votes limit first last =
               Array.map2 (fun x y -> y > x * limit) first last
               |> Array.filter id
               |> Array.length

           let dt = Array.map2 (-) a b |> median
           let db = Array.map2 (-) ab bb |> median
           let bf, af = Array.map float bb, Array.map float ab

           yield
               obj
                   [ "name", text name
                     "baselineMs", number (median b)
                     "currentMs", number (median a)
                     "baselineBytes", integer (median bb)
                     "currentBytes", integer (median ab)
                     "pairedTimeDeltaMs", number dt
                     "pairedTimeRatio", number (ratios b a)
                     "pairedAllocationDeltaBytes", integer db
                     "pairedAllocationRatio", number (ratios bf af)
                     "timeRegression", boolean (dt > 2. && votes 1.2 b a > pairs / 2)
                     "allocationRegression", boolean (db > 65536L && votes 1.1 bf af > pairs / 2) ] |]

let private sample file =
    (Actions.json file).AsArray()
    |> Seq.map (fun v ->
        v["Name"].GetValue<string>(),
        { Time = v["MedianMs"].GetValue<float>()
          Bytes = v["MedianBytes"].GetValue<int64>() })
    |> Map.ofSeq

let run traced =
    let output = Actions.absolute ("artifacts/comparison-" + traced)
    let baseline = Path.Combine(output, "baseline")
    Actions.ensure baseline
    let revision = "52ef102"
    let archive = Path.Combine(output, "baseline.zip")

    Actions.run Actions.root "git" [ "archive"; "--format=zip"; "-o"; archive; revision ]
    |> ignore

    ZipFile.ExtractToDirectory(archive, baseline, true)
    File.Delete archive
    let project = "benchmarks/Ranvier.D5.Benchmarks"
    let program = Path.Combine(baseline, project, "Program.fs")
    let mutable source = File.ReadAllText(program).Replace("\r\n", "\n")

    let allocation =
        "            let allocated = GC.GetAllocatedBytesForCurrentThread()"

    for find, replacement in
        [ "Array.init 15", "Array.init 60"
          "MedianMs=times[7]", "MedianMs=(times[29]+times[30])/2."
          "P95Ms=times[14]", "P95Ms=times[56]"
          "MedianBytes=allocations[7]", "MedianBytes=allocations[30]"
          allocation,
          "            GC.Collect()\n            GC.WaitForPendingFinalizers()\n            GC.Collect()\n"
          + allocation ] do
        if source.Split(find, StringSplitOptions.None).Length <> 2 then
            failwith ("Unexpected baseline: " + find)

        source <- source.Replace(find, replacement)

    File.WriteAllText(program, source)
    let variant = "-p:RanvierTrace=" + traced
    let settings = [ "DOTNET_TieredCompilation", "0"; "COMPlus_TieredCompilation", "0" ]

    let log label directory args env =
        Actions.benchmarkProcess directory args env (Path.Combine(output, label + ".log"))

    let runs =
        [| "baseline", baseline, ResizeArray<_>()
           "current", Actions.root, ResizeArray<_>() |]

    for label, dir, _ in runs do
        log (label + "-build") dir [ "build"; project; "-c"; "Release"; variant ] []

    for pair = 0 to 2 do
        for label, dir, measurements in (if pair % 2 = 0 then runs else Array.rev runs) do
            let name = label + "-" + string pair
            let target = Path.Combine(output, name + ".json")

            log
                name
                dir
                [ "run"
                  "--project"
                  project
                  "-c"
                  "Release"
                  variant
                  "--no-build"
                  "--"
                  target
                  "--baseline-only" ]
                settings

            measurements.Add(sample target)

    let _, _, before = runs[0]
    let _, _, after = runs[1]
    let rows = compare (before.ToArray()) (after.ToArray())

    let failed =
        rows
        |> Array.exists (fun row ->
            row["timeRegression"].GetValue<bool>()
            || row["allocationRegression"].GetValue<bool>())

    let report =
        obj
            [ "baseline", text revision
              "current", text ((Actions.run Actions.root "git" [ "rev-parse"; "HEAD" ]).Trim())
              "platform", text System.Runtime.InteropServices.RuntimeInformation.OSDescription
              "traced", text traced
              "pairs", integer 3L
              "samplesPerProcess", integer 60L
              "runtimeSettings", obj [ for k, v in settings -> k, text v ]
              "optimizationMode", text "fully-optimized-without-tiering"
              "comparisonEstimator", text "median-within-pair-changes"
              "thresholds",
              obj
                  [ "timeRatio", number 1.2
                    "timeDeltaMs", number 2.
                    "allocationRatio", number 1.1
                    "allocationDeltaBytes", integer 65536L ]
              "workloads", array (before[0].Keys |> Seq.map text)
              "passed", boolean (not failed)
              "results", array (Seq.cast rows) ]

    File.WriteAllText(
        Path.Combine(output, "comparison.json"),
        report.ToJsonString(JsonSerializerOptions(WriteIndented = true))
    )

    Console.WriteLine(report.ToJsonString())

    if failed then
        failwith "Paired performance regression"
