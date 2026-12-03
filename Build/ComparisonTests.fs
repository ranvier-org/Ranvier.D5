module D5.Build.ComparisonTests

open System
open Benchmarks

let check () =
    let samples name times bytes =
        Array.map2 (fun t b -> Map.ofList [ name, { Time = t; Bytes = b } ]) times bytes

    let sides times =
        samples "native" times (Array.create times.Length 1000L)

    let repeated v = Array.create 3 v

    let expectTime before after expected =
        let actual =
            ((compare (sides before) (sides after)).[0].["timeRegression"]).GetValue<bool>()

        if actual <> expected then
            failwith "Time regression contract failed"

    let expectAllocation before after expected =
        let side (xs: int64 array) =
            samples "native" (Array.create xs.Length 10.) xs

        let actual =
            ((compare (side before) (side after)).[0].["allocationRegression"]).GetValue<bool>()

        if actual <> expected then
            failwith "Allocation regression contract failed"

    expectTime [| 8.77735; 7.07965; 5.50805 |] [| 10.22395; 9.6759; 6.33135 |] false
    expectTime [| 10.; 20.; 30. |] [| 20.; 10.; 40. |] true
    expectAllocation [| 100000L; 200000L; 300000L |] [| 180000L; 100000L; 380000L |] true
    expectTime (repeated 10.) [| 10.; 10.; 100. |] false

    for b, a, result in
        [ 10., 12., false
          20., 24., false
          1., 2., false
          10., 12.1, true
          0., 3., true ] do
        expectTime (repeated b) (repeated a) result

    for b, a, result in
        [ 1000000L, 1100000L, false
          1000L, 66536L, false
          1000L, 66537L, true
          0L, 70000L, true ] do
        expectAllocation (repeated b) (repeated a) result

    let rejects a b =
        try
            compare a b |> ignore
            failwith "Invalid benchmark sample accepted"
        with :? ArgumentException ->
            ()

    rejects (sides (repeated 10.)) (sides [| 10.; 10. |])
    rejects (sides [| 10. |]) (sides [| 10. |])
    rejects (sides (repeated 10.)) (samples "different" (repeated 10.) (repeated 1000L))

    for invalid in [ Double.NaN; Double.PositiveInfinity; -1. ] do
        rejects (sides (repeated 10.)) (sides [| 10.; invalid; 10. |])

    rejects (sides (repeated 10.)) (samples "native" (repeated 10.) [| 1000L; -1L; 1000L |])

    let zero =
        compare (samples "native" (repeated 0.) (repeated 0L)) (samples "native" (repeated 3.) (repeated 70000L))

    zero[0].ToJsonString() |> ignore
