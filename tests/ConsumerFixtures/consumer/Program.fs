open Ranvier
open Ranvier.D5
let graph = new Graph()
graph.Run(fun () ->
    let source = Api.createSignal 2.
    let mapped = Reactive.derive (fun () -> source.Value) (Scale.map (Scale.linear (0.,4.) (0.,100.)))
    if mapped.Value <> 50. then failwith "Packed memo failed"
    source.Value <- 4.
    if mapped.Value <> 100. then failwith "Packed signal failed")
Ranvier.D5.Charts.ChartFrame.create 300. 200. "Packed chart" |> Ranvier.D5.Charts.ChartLayout.plot |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
let mesh = Delaunay.build [Point.create 0. 0.; Point.create 1. 0.; Point.create 0. 1.]
if (Delaunay.triangles mesh).Length <> 3 then failwith "Packed triangulation failed"
if (Voronoi.clip (Bounds.create 0. 0. 1. 1.) mesh).Length <> 3 then failwith "Packed Voronoi failed"
let forceGraph = GraphData.create [GraphNode.create "a"] [] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let force = Force.initialize (ForceConfig.create(Point.create 0. 0.)) (Seed.create 42u) forceGraph |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if (Force.step 1 force |> Force.snapshot).Nodes.Length <> 1 then failwith "Packed force failed"
let networkSpec = Ranvier.D5.Charts.NetworkSpec.create(Ranvier.D5.Charts.ChartFrame.create 300. 200. "Packed network")
Ranvier.D5.Charts.NetworkChart.network networkSpec forceGraph (Force.snapshot force) |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
let chords = Chord.layout ChordConfig.defaultValue [[1.]] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
Ribbon.path (RibbonSpec.create 10. chords.Flows.Head) |> Path.toSvg |> ignore
let flowGraph = FlowGraph.create ["a";"b"] [{FlowLink.Id="ab";Source="a";Target="b";Value=1.}] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let flow = Sankey.layout (SankeyConfig.create(Bounds.create 0. 0. 300. 200.)) flowGraph |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if flow.Links.Length <> 1 then failwith "Packed Sankey failed"
let flowSpec = Ranvier.D5.Charts.FlowSpec.create(Ranvier.D5.Charts.ChartFrame.create 300. 200. "Packed flow")
Ranvier.D5.Charts.FlowChart.sankey flowSpec flow |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.FlowChart.alluvial flowSpec (SankeyConfig.create(Bounds.create 0. 0. 300. 200.)) (Map.ofList ["a",0;"b",1]) flowGraph |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.FlowChart.chord (Ranvier.D5.Charts.ChordSpec.create flowSpec.Frame) ["a"] [[1.]] |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
let density = Density.grid (DensityConfig.create (Bounds.create 0. 0. 1. 1.) 2 2) [{WeightedPoint.Id="point";Position=Point.create 0. 0.;Weight=3.}] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if DensityGrid.value 0 0 density <> Some 3. then failwith "Packed density failed"
Density.kde1d 1. [0.,1.] [0.] |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
let contours = Contour.compute (ContourConfig.create [1.]) density |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if contours.IsEmpty then failwith "Packed contours failed"
let bins = Hexbin.aggregate (HexbinConfig.create (Bounds.create 0. 0. 10. 10.) 1.) [{WeightedPoint.Id="point";Position=Point.create 0. 0.;Weight=1.}] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if bins.Head.Members <> ["point"] then failwith "Packed hexbin failed"
let densitySpec = Ranvier.D5.Charts.DensityChartSpec.create flowSpec.Frame (fun _ -> Paint.currentColor)
Ranvier.D5.Charts.DensityChart.heatmap densitySpec density |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.DensityChart.hexbin densitySpec (HexbinConfig.create (Bounds.create 0. 0. 10. 10.) 1.) [{WeightedPoint.Id="point";Position=Point.create 0. 0.;Weight=1.}] |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.ContourChart.contours densitySpec (ContourConfig.create [1.]) density |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.ContourChart.isobands densitySpec (ContourConfig.create [1.;2.]) density |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
let samples = [for i in 0..9 -> {SeriesSample.Id=string i;X=float i;Y=Some(float(i%3))}]
Sampling.minMax (SamplingConfig.create 4) samples |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Sampling.lttb (SamplingConfig.create 4) samples |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.ReducedSeriesChart.build (Ranvier.D5.Charts.ReducedSeriesSpec.create flowSpec.Frame 4) samples |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.Charts.ViolinChart.build (Ranvier.D5.Charts.ViolinSpec.create flowSpec.Frame (-1.,3.) 0.5) [{Ranvier.D5.Charts.ViolinGroup.Id="group";Observations=[{Id="sample";Value=Some 1.}]}] |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> ignore
Ranvier.D5.View.ForceChunk.defaultValue |> ignore
Ranvier.D5.View.Renderer.passive |> ignore
let geo = Ranvier.D5.Geo.GeoJson.parse """{"type":"Point","coordinates":[20,30]}""" |> Result.defaultWith (fun errors -> failwithf "%A" errors)
match geo with
| Ranvier.D5.Geo.GeoDocument.Geometry geometry ->
    let bounds = Ranvier.D5.Geo.GeoMeasure.bounds Ranvier.D5.Geo.GeoStreamConfig.defaultValue geometry |> Result.defaultWith (fun errors -> failwithf "%A" errors) |> Option.get
    if bounds.West <> 20. || bounds.North <> 30. then failwith "Packed geographic bounds failed"
| _ -> failwith "Packed GeoJSON failed"
let planar = Ranvier.D5.Geo.IdentityProjection.create Ranvier.D5.Geo.IdentityProjectionConfig.defaultValue |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let planarPoint = Point.create 1234. 5678.
if Ranvier.D5.Geo.IdentityProjection.project planar planarPoint <> Some planarPoint then failwith "Packed planar identity units failed"
let planarPaths = Ranvier.D5.Geo.PlanarPath.project Ranvier.D5.Geo.GeoPathOptions.defaultValue planar (Ranvier.D5.Geo.PlanarGeometry.LineString [Point.create 0. 0.;planarPoint]) |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if planarPaths.Length <> 1 then failwith "Packed planar path failed"
let conic = Ranvier.D5.Geo.ProjectionConfig.defaultValue (Ranvier.D5.Geo.ProjectionKind.ConicEqualArea(29.5,45.5))
let fitted = Ranvier.D5.Geo.ProjectionFit.size Ranvier.D5.Geo.GeoPathOptions.defaultValue 960. 500. Ranvier.D5.Geo.GeoGeometry.Sphere conic |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if not ((Ranvier.D5.Geo.Projection.config fitted).Scale > 0.) then failwith "Packed projection fit failed"
let usa = Ranvier.D5.Geo.CompositeProjection.albersUsa 1070. (Point.create 480. 250.) |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let denver = Ranvier.D5.Geo.GeoPosition.create -104.99 39.74 |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if (Ranvier.D5.Geo.CompositeProjection.project usa denver).IsNone then failwith "Packed Albers USA failed"
let region : Ranvier.D5.Geo.MapFeature = { Id = "co"; Name = "Colorado"; Geometry = Ranvier.D5.Geo.GeoGeometry.Polygon [[for longitude, latitude in [(-109., 37.); (-109., 41.); (-102., 41.); (-102., 37.); (-109., 37.)] -> Ranvier.D5.Geo.GeoPosition.create longitude latitude |> Result.defaultWith (fun errors -> failwithf "%A" errors)]] }
let mapFrame = Ranvier.D5.Geo.MapFrame.create (Ranvier.D5.Charts.ChartFrame.create 400. 300. "Packed map") (Ranvier.D5.Geo.MapProjection.Composite usa)
let choropleth : Ranvier.D5.Geo.ChoroplethSpec<string * float> = { Map = mapFrame; Key = fst; Value = Ranvier.D5.Charts.Encoding.create "Value" (snd >> Some); Domain = Ranvier.D5.Charts.Auto; Color = (fun _ -> Paint.rgb 0 0 0); Missing = Paint.rgb 1 1 1; Stroke = Paint.rgb 2 2 2; Selected = Set.empty }
match Ranvier.D5.Geo.MapChart.choropleth choropleth [region] [("co", 1.)] with
| Ok map when map.HitTargets.Length = 1 -> ()
| other -> failwithf "Packed map chart failed: %A" other
let diagram =
    Ranvier.D5.Graph.DiagramGraph.create
        [ Ranvier.D5.Graph.DiagramNode.create "n1" |> Ranvier.D5.Graph.DiagramNode.inGroup "g1"
          Ranvier.D5.Graph.DiagramNode.create "n2" |> Ranvier.D5.Graph.DiagramNode.inGroup "g1" ]
        [ Ranvier.D5.Graph.DiagramGroup.create "g1" ]
        [ Ranvier.D5.Graph.Association.create "e1" "n1" "n2" ]
    |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let sugiyama = Ranvier.D5.Graph.Sugiyama.layout (Ranvier.D5.Graph.SugiyamaConfig.create (Bounds.create 0. 0. 400. 300.)) diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if sugiyama.Nodes.Length <> 2 || sugiyama.Groups.Length <> 1 then failwith "Packed Sugiyama layout failed"
Ranvier.D5.Graph.DiagramScene.render (Ranvier.D5.Graph.DiagramTheme.create 400. 300. "Packed diagram") sugiyama |> ignore
let h3 = Ranvier.D5.Graph3D.H3.layout { Ranvier.D5.Graph3D.H3Config.defaultValue with RootId = Some "n1" } diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if h3.Nodes.Length <> 2 then failwith "Packed H3 layout failed"
let walrus = Ranvier.D5.Graph3D.Walrus.layout { Ranvier.D5.Graph3D.WalrusConfig.defaultValue with RootId = Some "n1" } diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if walrus.Nodes.Length <> 2 then failwith "Packed Walrus layout failed"
if Hilbert2D.decodeOrder 4 (Hilbert2D.encodeOrder 4 5 9) <> (5, 9) then failwith "Packed Hilbert2D failed"
let rt2 = RTree2D.build snd [ "a", Bounds.create 0. 0. 10. 10.; "b", Bounds.create 50. 50. 10. 10. ]
if (RTree2D.search (Bounds.create 2. 2. 4. 4.) rt2 |> List.map fst) <> ["a"] then failwith "Packed RTree2D failed"
let bvh = Bvh3D.build snd [ "box", Bounds3.create -5. -5. 10. 10. 10. 10. ]
if (Bvh3D.raycastClosest (Point3.create 0. 0. 0.) (Point3.create 0. 0. 1.) 100. bvh).IsNone then failwith "Packed Bvh3D failed"
let upsetChart = Ranvier.D5.Charts.Chart.upset (Ranvier.D5.Charts.UpSetSpec.create (Ranvier.D5.Charts.ChartFrame.create 320. 220. "Packed UpSet")) [ "S1", [1;2;3]; "S2", [2;3;4] ] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if upsetChart.HitTargets.IsEmpty then failwith "Packed UpSet chart failed"
if (Ranvier.D5.Geo.SphericalFibonacci.points 16 |> Result.defaultWith (fun errors -> failwithf "%A" errors)).Length <> 16 then failwith "Packed SphericalFibonacci failed"
let leiden = Ranvier.D5.Graph.Leiden.detect Ranvier.D5.Graph.LeidenConfig.defaultValue diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if leiden.CommunityCount < 1 then failwith "Packed Leiden failed"
let octRouted = Ranvier.D5.Graph.OctilinearRouter.route Ranvier.D5.Graph.OctilinearRouterConfig.defaultValue diagram sugiyama |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if octRouted.Associations.Length <> 1 then failwith "Packed OctilinearRouter failed"
let fds = Ranvier.D5.Graph.FeatureDataset.ofRows [ "p0", [0.;0.]; "p1", [0.1;0.1]; "p2", [5.;5.]; "p3", [5.1;5.1] ] |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let umap2 = Ranvier.D5.Graph.Umap2D.embed { Ranvier.D5.Graph.UmapConfig.create (Bounds.create 0. 0. 100. 100.) with Neighbors = 2; Epochs = 20 } fds |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if umap2.Length <> 4 then failwith "Packed Umap2D failed"
let tm3 = Ranvier.D5.Graph3D.Treemap3D.layout (Ranvier.D5.Graph3D.Treemap3DConfig.create (Bounds3.create 0. 0. 0. 50. 50. 50.)) (Hierarchy.node "r" 0. [ Hierarchy.node "c" 10. [] ]) |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if tm3.Length <> 2 then failwith "Packed Treemap3D failed"
let sph3 = Ranvier.D5.Graph3D.SphericalStress3D.layout (Ranvier.D5.Graph3D.SphericalLayoutConfig.create (Point3.create 0. 0. 0.) 50.) diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if sph3.Nodes.Length <> 2 then failwith "Packed SphericalStress3D failed"
let pdState = Ranvier.D5.Graph.PoincareDisk.buildState (Ranvier.D5.Graph.PoincareDiskConfig.create (Bounds.create 0. 0. 300. 300.)) diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if (Ranvier.D5.Graph.PoincareDisk.project pdState).Nodes.Length <> 2 then failwith "Packed PoincareDisk failed"
let constOut = Ranvier.D5.Graph.ConstellationLayout.compute (Ranvier.D5.Graph.ConstellationConfig.create (Bounds.create 0. 0. 300. 300.)) diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if constOut.Layout.Nodes.Length <> 2 then failwith "Packed ConstellationLayout failed"
let inlays = Ranvier.D5.Graph.ConstellationLayout.inlaySubgraphs (Ranvier.D5.Graph.ConstellationConfig.create (Bounds.create 0. 0. 300. 300.)) (Map.ofList [("n1", [("verified", 0.5)])]) (Map.ofList [("n1", diagram)]) constOut.Layout |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if inlays.Length <> 1 || inlays.Head.Nodes.Length <> 2 then failwith "Packed inlaySubgraphs failed"
let isoOut = Ranvier.D5.Graph.IsotonicLayers.compute (Ranvier.D5.Graph.IsotonicLayersConfig.create (Bounds.create 0. 0. 300. 300.)) diagram |> Result.defaultWith (fun errors -> failwithf "%A" errors)
if isoOut.Layout.Nodes.Length <> 2 then failwith "Packed IsotonicLayers failed"
let pblOut = Ranvier.D5.Graph3D.PoincareBallLift.morph 0.35 (Ranvier.D5.Graph3D.PoincareBallLiftConfig.create (Point3.create 0. 0. 0.) 120.) pdState
if pblOut.Nodes.Length <> 2 then failwith "Packed PoincareBallLift failed"
let scale3d = Ranvier.D5.Wgpu.Scale3D.cartesian (-2., 2.) (-2., 2.) (-1., 1.)
let world3d = Ranvier.D5.Wgpu.Scale3D.map scale3d (Point3.create 2. 2. 1.)
if abs (world3d.X - 1.0f) > 1e-4f then failwith "Packed Scale3D failed"
let ramp3d = Ranvier.D5.Wgpu.ColorRamp.turbo (-1., 1.)
if (Ranvier.D5.Wgpu.ColorRamp.tryMap ramp3d 0.25).IsNone then failwith "Packed ColorRamp failed"
let surfGrid = Ranvier.D5.Wgpu.SurfaceGrid.fromFunction 6 6 (-2., 2.) (-2., 2.) (fun x y -> 0.5 * sin x * cos y) ValueNone |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let surfSpec : Ranvier.D5.Wgpu.SurfaceSpec = { Scale = scale3d; Color = ramp3d; Shading = Ranvier.D5.Wgpu.ShadingMode.Unlit; Opacity = 1.0f; Wireframe = ValueNone; PickId = 1u }
let surfMesh = Ranvier.D5.Wgpu.Surface3D.build surfSpec surfGrid
if (Ranvier.D5.Wgpu.SurfaceMesh.vertices surfMesh).Length <> 36 || (Ranvier.D5.Wgpu.SurfaceMesh.indices surfMesh).Length <> 150 then failwith "Packed Surface3D failed"
if typeof<Ranvier.D5.Wgpu.Sdl.PlotPass3D>.Name <> "PlotPass3D" then failwith "Packed Ranvier.D5.Wgpu.Sdl failed"
if (Ranvier.D5.Wgpu.Sdl.SubplotGrid3D.grid 2 2 8 800 600).Count <> 4 then failwith "Packed SubplotGrid3D.grid failed"
let cc = Ranvier.D5.Graph3D.CodeCity.layout (Ranvier.D5.Graph3D.CodeCityConfig.create (Bounds.create -10. -10. 20. 20.) 30. (fun _ -> 10.)) (Ranvier.D5.Hierarchy.node "r" 0. [ Ranvier.D5.Hierarchy.node "a" 5. [] ]) |> Result.defaultWith (fun errors -> failwithf "%A" errors)
let ccScale = Ranvier.D5.Graph3D.Wgpu.GraphScene3D.scaleOfCodeCity cc
let struct (ccLeaves, _) = Ranvier.D5.Graph3D.Wgpu.GraphScene3D.packCodeCity (fun _ -> Ranvier.Wgpu.RgbaColor.white) Ranvier.D5.Wgpu.ShadingMode.Unlit Set.empty cc
if ccLeaves.Length <> 1 || (Ranvier.D5.Wgpu.Scale3D.map ccScale (Ranvier.D5.Point3.create 0. 30. 0.)).Y <= 0.0f then failwith "Packed GraphScene3D failed"
let boxD = Ranvier.D5.Wgpu.BoxDatum3D.create (Ranvier.D5.Bounds3.create -1. -1. -1. 2. 2. 2.) Ranvier.Wgpu.RgbaColor.white
if (Ranvier.D5.Wgpu.Glyph3D.packBoxes ccScale (System.ReadOnlySpan<Ranvier.D5.Wgpu.BoxDatum3D> [| boxD |])).Length <> 1 then failwith "Packed BoxDatum3D failed"
let cb = Ranvier.D5.Wgpu.Legend3D.colorbar 640. 480. (Ranvier.D5.Wgpu.ColorbarSpec3D.vertical (Bounds.create 560. 40. 16. 180.) "Val" (-1., 1.) ramp3d)
if List.isEmpty (Ranvier.D5.Scene.definitions cb) then failwith "Packed Legend3D.colorbar failed"
let pickReg = new Ranvier.D5.Wgpu.PickRegistry3D()
pickReg.RegisterStaticPick (0x01000001u, "probe")
if pickReg.DescribeHit (ccScale, { PickId = 0x01000001u; WorldPosition = System.Numerics.Vector3.Zero }) <> ValueSome "probe" then failwith "Packed PickRegistry3D failed"
graph.Dispose()
