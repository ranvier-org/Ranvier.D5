module D5.Build.Program

open Ranvier.Build
open Ranvier.Build.Recipes
open Ranvier.Build.Tui

let contracts =
    stage "check paired estimator contracts" { proc { return ComparisonTests.check () } }

let comparison =
    stage "compare fresh-process performance to baseline" {
        let! trace = Contracts.traced
        proc { return Benchmarks.run trace }
    }

let audit mode =
    command ("audit-" + mode) {
        stage "inspect managed assemblies" {
            let! directory = Arg.string "directory"
            and! assemblies = Arg.strings "assemblies"

            Cmd.exec
                "dotnet"
                ([ "run"
                   "--project"
                   "tools/AssemblyAudit"
                   "-c"
                   "Release"
                   "--"
                   mode
                   directory ]
                 @ assemblies)
        }
    }

[<EntryPoint>]
let main argv =
    runCli argv {
        cliName "d5"
        description "Build and qualify Ranvier.D5"
        workdir Actions.root
        tui

        command "build" {
            stage "build library projects" {
                let! mode = Contracts.traced

                for name in Contracts.packages do
                    Cmd.exec "dotnet" [ "build"; "src/" + name; "-c"; "Release"; "-p:RanvierTrace=" + mode ]
            }
        }

        command "format" {
            stage "restore formatter" {
                workdir (Actions.absolute "Build")
                cmd $"dotnet tool restore"
            }

            Dotnet.Stages.fantomas
                { Root = Actions.absolute "Build"
                  Paths = [ "." ]
                  BatchMaxChars = Dotnet.DefaultBatchMaxChars }
        }

        command "test" { Contracts.core }
        command "native" { Contracts.native }
        command "dashboards" { Contracts.dashboards }
        command "benchmarks" { Contracts.performance }
        command "comparison-tests" { contracts }
        command "compare-benchmarks" { comparison }
        command "pack" { Contracts.pack }
        command "check-packages" { Contracts.consumer }
        command "fable" { Contracts.fable }

        command "ci" {
            contracts
            Contracts.core
            Contracts.native
            Contracts.dashboards
            comparison
            Contracts.performance
            Contracts.pack
            Contracts.consumer
        }

        command "snapshot-kit" {
            stage "restore locked repositories" {
                let! output = Arg.stringOption "directory"
                proc { return Actions.snapshot (defaultArg output (Actions.absolute "../snapshots")) }
            }
        }

        audit "docs"
        audit "mutable"

        command "document-snapshots" {
            stage "convert native gallery images" { proc { return Fixtures.documentCaptures () } }
        }

        command "precision-fixtures" {
            stage "generate high-precision spherical fixtures" { proc { return Fixtures.precision () } }
        }

        command "proof-build" { stage "compile Rocq project" { proc { return Proofs.build () } } }

        command "proof-tool" {
            stage "run a command in the proof toolchain" {
                let! args = Arg.strings "arguments"
                proc { return Proofs.runTool args }
            }
        }

        command "proofs" { stage "audit Rocq and F# conformance" { proc { return Proofs.check () } } }

        command "differential" {
            stage "compare extracted OCaml and F# observations" {
                let! count = Opt.int "--count" |> Opt.def 400
                and! seed = Opt.int "--seed" |> Opt.def 1
                proc { return Proofs.differential count seed }
            }
        }

        command "docs" { stage "capture proof facts and build Navigator" { proc { return Proofs.site () } } }

        command "release-packages" {
            stage "download reviewed release packages" {
                let! tag = Arg.string "tag"
                Cmd.exec "gh" [ "release"; "download"; tag; "--pattern"; "*.nupkg"; "--dir"; "packages" ]
            }
        }

        command "publish" {
            Cohort.Stages.nugetPush
                { Glob = "packages/*.nupkg"
                  SourceUrl = "https://api.nuget.org/v3/index.json" }
        }
    }
