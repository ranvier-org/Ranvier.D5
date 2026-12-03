module D5.Build.Contracts

open System
open System.IO
open Ranvier.Build

let traced =
    Opt.choices "--traced" [ "false", "false"; "true", "true" ] |> Opt.def "false"

let packages =
    [ "Ranvier.D5"
      "Ranvier.D5.View"
      "Ranvier.D5.Charts"
      "Ranvier.D5.Geo"
      "Ranvier.D5.Graph"
      "Ranvier.D5.Graph3D"
      "Ranvier.D5.Wgpu"
      "Fable.Ranvier.D5.Wgpu"
      "Ranvier.D5.Wgpu.Sdl"
      "Ranvier.D5.Graph3D.Wgpu"
      "Fable.Ranvier.D5.Graph3D.Wgpu"
      "Fable.Ranvier.D5.Wgpu.View" ]

let private sample project trace args display =
    let args =
        [ "run"; "--project"; project; "-c"; "Release"; "-p:RanvierTrace=" + trace ]
        @ (if List.isEmpty args then [] else "--" :: args)

    if display && OperatingSystem.IsLinux() then
        Cmd.exec "xvfb-run" ("-a" :: "dotnet" :: args)
    else
        Cmd.exec "dotnet" args

let core =
    stage "core contracts" {
        let! mode = traced

        for project in [ "tests/Ranvier.D5.Tests"; "tests/Ranvier.D5.Wgpu.Tests" ] do
            sample project mode [] false
    }

let nativeRuns =
    [ "tests/Ranvier.D5.Native.Tests", []
      "tests/Ranvier.D5.Wgpu.Native.Tests", []
      "benchmarks/Ranvier.D5.Benchmarks", [ "artifacts/benchmarks.json" ]
      "benchmarks/Ranvier.D5.Wgpu.Benchmarks", [ "artifacts/wgpu-benchmarks.json" ]
      "examples/Ranvier.D5.Wgpu.WaveDemo", [ "--capture"; "artifacts/wgpu-wave.bmp" ]
      "examples/Ranvier.D5.Wgpu.LayoutsDemo", [ "--capture-all"; "artifacts" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-geographic-kernels"; "artifacts/geographic-kernels.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-projections"; "artifacts/projections.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-advanced"; "artifacts/advanced.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-graph-layouts"; "artifacts/graph-layouts.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-graph-3d"; "artifacts/graph-3d.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-spatial-indexing"; "artifacts/spatial-indexing.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-seriation-sets"; "artifacts/seriation-sets.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-voronoi-treemaps"; "artifacts/voronoi-treemaps.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-bundling-routing"; "artifacts/bundling-routing.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-cluster-manifolds-2d"; "artifacts/cluster-manifolds-2d.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-hierarchies-3d"; "artifacts/hierarchies-3d.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-spherical-manifolds-3d"; "artifacts/spherical-manifolds-3d.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-atlas-recipes"; "artifacts/atlas-recipes.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-projection-families"; "artifacts/projection-families.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-map"; "artifacts/map.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture"; "artifacts/gallery.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-linked"; "artifacts/linked.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-hierarchy"; "artifacts/hierarchy.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-tiling"; "artifacts/tiling.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-hierarchy-charts"; "artifacts/hierarchy-charts.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-hierarchy-explorer"; "artifacts/hierarchy-explorer.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-planar"; "artifacts/planar.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-quadtree"; "artifacts/quadtree.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-spatial"; "artifacts/spatial.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-force"; "artifacts/force.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-network"; "artifacts/network.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-bubbles"; "artifacts/bubbles.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-chord"; "artifacts/chord.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-sankey"; "artifacts/sankey.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-flow-sankey"; "artifacts/flow-sankey.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-flow-alluvial"; "artifacts/flow-alluvial.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-flow-chord"; "artifacts/flow-chord.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-density"; "artifacts/density.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-contour"; "artifacts/contour.bmp" ]
      "examples/Ranvier.D5.Gallery", [ "--capture-reduction"; "artifacts/reduction.bmp" ] ]

let native =
    stage "native contracts and performance" {
        let! mode = traced
        proc { return Actions.ensure (Actions.absolute "artifacts") }

        for project, args in nativeRuns do
            sample project mode args true

        for recipe in [ "heatmap"; "hexbin"; "contours"; "isobands" ] do
            sample
                "examples/Ranvier.D5.Gallery"
                mode
                [ "--capture-density-recipe"; recipe; "artifacts/" + recipe + "-recipe.bmp" ]
                true

        for recipe in [ "violin"; "minmax"; "lttb" ] do
            sample
                "examples/Ranvier.D5.Gallery"
                mode
                [ "--capture-distribution"
                  recipe
                  "artifacts/" + recipe + "-distribution.bmp" ]
                true
    }

let dashboards =
    stage "native dashboards" {
        let! mode = traced
        sample "examples/Ranvier.D5.Dashboards" mode [ "--capture"; "artifacts/dashboards" ] true
    }

let performance =
    stage "geographic and graph performance" {
        let! mode = traced
        sample "benchmarks/Ranvier.D5.Geo.Benchmarks" mode [ "artifacts/geography-benchmarks.json" ] false
        sample "benchmarks/Ranvier.D5.Graph.Benchmarks" mode [ "artifacts/graph-benchmarks.json" ] false
    }

let pack =
    stage "pack packages" {
        let! mode = traced

        for name in packages do
            Cmd.exec
                "dotnet"
                [ "pack"
                  "src/" + name
                  "-c"
                  "Release"
                  "-p:RanvierTrace=" + mode
                  "-o"
                  "artifacts/packages" ]
    }

let consumer =
    stage "verify packed .NET consumer" {
        let! mode = traced
        env "NUGET_PACKAGES" (Actions.absolute "artifacts/consumer-cache")
        proc { return Actions.prepareConsumer "consumer" mode }
        cmd $"dotnet restore artifacts/consumer/Consumer.fsproj --configfile artifacts/consumer/NuGet.Config"
        cmd $"dotnet run --project artifacts/consumer/Consumer.fsproj -c Release --no-restore"
    }

let fable =
    stage "verify Fickl source and package consumers" {
        cmd $"dotnet tool restore"

        for project, folder in
            [ "src/Ranvier.D5.View", "view"
              "src/Ranvier.D5.Geo", "geo"
              "src/Ranvier.D5.Graph", "graph"
              "src/Ranvier.D5.Graph3D", "graph3d"
              "src/Fable.Ranvier.D5.Wgpu", "d5-wgpu"
              "src/Fable.Ranvier.D5.Graph3D.Wgpu", "graph3d-wgpu"
              "src/Fable.Ranvier.D5.Wgpu.View", "d5-wgpu-view"
              "tests/Ranvier.D5.Fickl.Tests", "tests" ] do
            Cmd.exec "dotnet" [ "fickl"; project; "-o"; "artifacts/fable/" + folder ]

        proc { return Actions.enableModules "tests" }
        cmd $"node artifacts/fable/tests/Program.js"

        stage "verify packed JavaScript consumer" {
            env "NUGET_PACKAGES" (Actions.absolute "artifacts/fable-consumer-cache")
            proc { return Actions.prepareConsumer "fable-consumer" "false" }

            cmd
                $"dotnet restore artifacts/fable-consumer/FableConsumer.fsproj --configfile artifacts/fable-consumer/NuGet.Config"

            cmd
                $"dotnet fickl artifacts/fable-consumer/FableConsumer.fsproj -o artifacts/fable/packed-consumer --noPackageCache"

            proc { return Actions.enableModules "packed-consumer" }
            cmd $"node artifacts/fable/packed-consumer/Program.js"
        }
    }
