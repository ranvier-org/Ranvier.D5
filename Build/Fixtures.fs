module D5.Build.Fixtures

open System
open System.IO
open System.Text.Json.Nodes

let private python args input =
    let program = if OperatingSystem.IsWindows() then "python" else "python3"
    let stdout, stderr = Actions.runProcess Actions.root program args [] input
    Console.Error.Write stderr
    stdout

let documentCaptures () =
    let images = Actions.absolute "docs/images"
    let dashboards = Path.Combine(images, "dashboards")
    Actions.ensure dashboards

    let convert input output =
        python
            [ "-c"
              "from PIL import Image; import sys; im=Image.open(sys.argv[1]); im.convert('RGB').save(sys.argv[2], optimize=True); print(f'{im.width}x{im.height} -> {sys.argv[2]}')"
              input
              output ]
            None
        |> Console.Write

    for stem in
        [ "gallery"
          "linked"
          "hierarchy"
          "tiling"
          "hierarchy-charts"
          "hierarchy-explorer"
          "planar"
          "quadtree"
          "spatial"
          "force"
          "network"
          "bubbles"
          "chord"
          "sankey"
          "flow-sankey"
          "flow-alluvial"
          "flow-chord"
          "geographic-kernels"
          "projections"
          "projection-families"
          "map"
          "advanced"
          "graph-layouts"
          "graph-3d"
          "spatial-indexing"
          "seriation-sets"
          "voronoi-treemaps"
          "bundling-routing"
          "cluster-manifolds-2d"
          "hierarchies-3d"
          "spherical-manifolds-3d"
          "atlas-recipes" ] do
        let source = Actions.absolute ("artifacts/" + stem + ".bmp")

        if File.Exists source then
            convert source (Path.Combine(images, stem + ".png"))

    let src = Actions.absolute "artifacts/dashboards"

    if Directory.Exists src then
        for file in Directory.GetFiles(src, "*.bmp") |> Array.sort do
            let name = Path.GetFileNameWithoutExtension file

            if not (name.Contains "-") then
                convert file (Path.Combine(dashboards, name + ".png"))

let private sampleKernel =
    """import json, sys, mpmath as mp
if mp.__version__ != '1.3.0':
    raise ValueError('Install the pinned precision-requirements.txt')
mp.mp.dps = 80
p = json.loads(sys.argv[1])
def vector(pair):
    lon,lat = [mp.mpf(str(x))*mp.pi/180 for x in pair]
    return [mp.cos(lat)*mp.cos(lon),mp.cos(lat)*mp.sin(lon),mp.sin(lat)]
u,v = vector(p['from']),vector(p['to'])
cross = [u[1]*v[2]-u[2]*v[1],u[2]*v[0]-u[0]*v[2],u[0]*v[1]-u[1]*v[0]]
angle = mp.atan2(mp.sqrt(sum(x*x for x in cross)),sum(x*y for x,y in zip(u,v)))
samples = []
for value in json.loads(sys.argv[2]):
    t = mp.mpf(str(value))
    if angle == 0:
        point = u
    else:
        a,b = mp.sin((1-t)*angle)/mp.sin(angle),mp.sin(t*angle)/mp.sin(angle)
        point = [a*x+b*y for x,y in zip(u,v)]
    if abs(sum(x*x for x in point)-1) >= mp.mpf('1e-65'):
        raise ValueError('Slerp lost unit length')
    lon = mp.atan2(point[1],point[0])*180/mp.pi
    if lon >= 180: lon -= 360
    lat = mp.atan2(point[2],mp.sqrt(point[0]**2+point[1]**2))*180/mp.pi
    samples.append({'t':value,'point':[float(lon),float(lat)]})
print(json.dumps({'name':p['name'],'from':p['from'],'to':p['to'],'distance':float(angle),'samples':samples}))"""

let precision () =
    let directory = Actions.absolute "tests/fixtures"
    let source = Path.Combine(directory, "spherical.json")

    if not (File.Exists source) then
        failwith "Missing precision input: tests/fixtures/spherical.json"

    let input = Actions.json source

    let report =
        JsonNode.Parse(
            """{"schema":1,"seed":42,"source":{"mpmath":"1.3.0"},"precisionDigits":80,"coordinates":"Longitude/latitude degrees; angular distance radians; input JSON decimals interpreted exactly; unit-vector slerp at 80 decimal digits.","tolerance":1e-10,"pairs":[]}"""
        )

    let pairs = report["pairs"].AsArray()

    for pair in input["pairs"].AsArray() do
        python [ "-c"; sampleKernel; pair.ToJsonString(); "[0,0.25,0.5,0.75,1]" ] None
        |> JsonNode.Parse
        |> pairs.Add

    let formatted =
        python
            [ "-c"; "import sys,json; print(json.dumps(json.load(sys.stdin),indent=2))" ]
            (Some(report.ToJsonString()))

    File.WriteAllText(Path.Combine(directory, "spherical-precision.json"), formatted.Replace("\r\n", "\n"))
