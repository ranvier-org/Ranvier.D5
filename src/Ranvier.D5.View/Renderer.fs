namespace Ranvier.D5.View

open System
open System.Globalization
open System.Text
open Ranvier.D5
open Ranvier.View
open Ranvier.View.Dsl

/// <summary>Retained keyed SVG components that render D5 scenes through Ranvier.View.</summary>
[<RequireQualifiedAccess>]
module Renderer =
    let private number (value: float) = value.ToString("G17", CultureInfo.InvariantCulture)

    type private RenderMark = { Mark:Mark; Namespace:string }
    type private RenderNode = { Node:SceneNode; Namespace:string }
    type private Appearance = { Fill:string option; Stroke:string option; StrokeWidth:string option; Opacity:string option; FillOpacity:string option; StrokeOpacity:string option; FontSize:string option; Family:string option; Weight:string option; Anchor:string option; Baseline:string option }
    type private RenderRow = { Read:unit -> RenderMark; Appearance:unit -> Appearance; Transform:unit -> string option; PathD:unit -> string }
    let private hexDigit code shift =
        "0123456789ABCDEF"[(code >>> shift) &&& 15]

    let private definitionId (prefix: string) (key: string) =
        let length = prefix.Length + 4 * key.Length
#if FABLE_COMPILER
        let chars = Array.zeroCreate<char> length

        for i in 0 .. prefix.Length - 1 do
            chars[i] <- prefix[i]

        for i in 0 .. key.Length - 1 do
            let code = int key[i]

            for j in 0..3 do
                chars[prefix.Length + 4 * i + j] <- hexDigit code (12 - 4 * j)

        String(chars)
#else
        String.Create(
            length,
            struct (prefix, key),
            fun span struct (prefix, key) ->
                prefix.AsSpan().CopyTo(span)

                for i in 0 .. key.Length - 1 do
                    let code = int key[i]

                    for j in 0..3 do
                        span[prefix.Length + 4 * i + j] <- hexDigit code (12 - 4 * j)
        )
#endif

    let private mapListToArray (f:'T -> 'U) (xs:'T list) : 'U array =
        match xs with
        | [] -> [||]
        | _ ->
            let mutable count=0
            let mutable cur=xs
            while not cur.IsEmpty do
                count<-count+1
                cur<-cur.Tail
            let arr=Array.zeroCreate<'U> count
            let mutable idx=0
            cur<-xs
            while not cur.IsEmpty do
                arr[idx]<-f cur.Head
                idx<-idx+1
                cur<-cur.Tail
            arr

    let private markEvents = ["click"; "pointerdown"; "pointermove"; "pointerup"; "pointercancel"; "wheel"; "keydown"]

    // Ranvier.Dom types are interfaces. .NET type-tests the target; under Fable it is a plain DOM object with no runtime
    // type to test, and the mark events target elements.
#if FABLE_COMPILER
    let private targetElement (event:Ranvier.Dom.Event) = unbox<Ranvier.Dom.Element> event.target
#else
    let private targetElement (event:Ranvier.Dom.Event) =
        match event.target with :? Ranvier.Dom.Element as element -> element | _ -> null
#endif

    /// The keys of the groups around the mark an event came from, outermost first, then the mark's key; None when
    /// the target is outside every mark. The walk ends at the scene's svg root.
    let private markPath (event:Ranvier.Dom.Event) =
        let mutable element=targetElement event
        let mutable path=[]
        while not(isNull element) && element.localName<>"svg" do
            if path.IsEmpty then
                if element.hasAttribute "data-d5-key" then path<-[element.getAttribute "data-d5-key"]
            elif element.hasAttribute "data-d5-group" then path<-element.getAttribute "data-d5-group"::path
            element<-element.parentElement
        if path.IsEmpty then None else Some path

    // A mark carries no listener of its own. In WebCore a wheel listener that comes or goes with a node makes the next
    // page update restyle the whole document, so a listener per mark costs a page redo for every mark entering or
    // leaving a scene.
    let private row =
        Component.define (fun _ (read: unit -> RenderMark) ->
            let mutable cached=ValueNone
            let mutable cachedTransform=ValueNone
            let mutable cachedPath:Path=Path.empty
            let mutable cachedD=""
            let mutable hasPathCache=false
            let transform () =
                let current=Mark.transform(read().Mark)
                match cachedTransform with
                | ValueSome struct(previous,value) when Object.ReferenceEquals(previous,current) || previous=current -> value
                | _ ->
                    let value=Some(Transform.toSvg current)
                    cachedTransform<-ValueSome struct(current,value)
                    value
            let pathD () =
                match Mark.geometry (read().Mark) with
                | PathGeometry path ->
                    if hasPathCache && Object.ReferenceEquals(cachedPath, path) then cachedD
                    else
                        let d=Path.toSvg path
                        cachedPath<-path
                        cachedD<-d
                        hasPathCache<-true
                        d
                | _ -> ""
            let appearance () =
                let item=read()
                let value=
                    match cached with
                    | ValueSome struct(mark,scope,value)
                        when Object.ReferenceEquals(mark, item.Mark) && scope=item.Namespace -> value
                    | ValueSome struct(mark,scope,value)
                        when scope=item.Namespace &&
                             (Object.ReferenceEquals(Mark.style mark, Mark.style item.Mark) || Mark.style mark=Mark.style item.Mark) &&
                             (Object.ReferenceEquals(Mark.textStyle mark, Mark.textStyle item.Mark) || Mark.textStyle mark=Mark.textStyle item.Mark) &&
                             Mark.fillDefinition mark=Mark.fillDefinition item.Mark -> value
                    | _ ->
                        let style,text=Mark.style item.Mark,Mark.textStyle item.Mark
                        let fill=(Mark.fillDefinition item.Mark).IsSome
                        let fillCss=Paint.toCss style.Fill
                        let strokeCss=Paint.toCss style.Stroke
                        let hasFill=fill || not(String.Equals(fillCss,"none",StringComparison.OrdinalIgnoreCase))
                        let hasStroke=style.StrokeWidth>0. && not(String.Equals(strokeCss,"none",StringComparison.OrdinalIgnoreCase))
                        let alpha=number style.Opacity
                        // Keep option wrappers with cached serialization instead of allocating one per attribute read.
                        {Fill=Some(match Mark.fillDefinition item.Mark with Some key -> "url(#"+definitionId item.Namespace key+")" | None -> fillCss)
                         Stroke=Some strokeCss;StrokeWidth=Some(number style.StrokeWidth)
                         Opacity=Some(if hasFill && hasStroke then alpha else "1")
                         FillOpacity=Some(if hasFill && not hasStroke then alpha else "1")
                         StrokeOpacity=Some(if hasStroke && not hasFill then alpha else "1")
                         FontSize=Some(number style.FontSize)
                         Family=Some text.Family;Weight=Some(string text.Weight);Anchor=Some text.Anchor;Baseline=Some text.Baseline}
                cached<-ValueSome struct(item.Mark,item.Namespace,value)
                value
            {Read=read;Appearance=appearance;Transform=transform;PathD=pathD}) (fun t ->
            let attribute name read = t.Attrs.attribute(name, fun (row:RenderRow) -> Some(read (row.Read()).Mark))
            let appearance name read = t.Attrs.attribute(name,fun (row:RenderRow) -> read(row.Appearance()))
            let path =
                t.element (HtmlTag "path")
                    [|
                        appearance "opacity" (fun style -> style.Opacity)
                        appearance "fill-opacity" (fun style -> style.FillOpacity)
                        appearance "stroke-opacity" (fun style -> style.StrokeOpacity)
                        t.Attrs.attribute("d", fun (row:RenderRow) -> Some(row.PathD()))
                        attribute "display" (fun mark -> match Mark.geometry mark with PathGeometry _ -> "inline" | _ -> "none")
                    |]
                    [||]
            let text =
                t.element (HtmlTag "text")
                    [|
                        appearance "opacity" (fun style -> style.Opacity)
                        appearance "fill-opacity" (fun style -> style.FillOpacity)
                        appearance "stroke-opacity" (fun style -> style.StrokeOpacity)
                        attribute "x" (fun mark -> match Mark.geometry mark with TextGeometry(point, _) -> number point.X | _ -> "0")
                        attribute "y" (fun mark -> match Mark.geometry mark with TextGeometry(point, _) -> number point.Y | _ -> "0")
                        attribute "display" (fun mark -> match Mark.geometry mark with TextGeometry _ -> "inline" | _ -> "none")
                    |]
                    [| t.text(fun row -> match Mark.geometry (row.Read()).Mark with TextGeometry(_, text) -> text | _ -> "") |]
            t.element (HtmlTag "g") ([|
                attribute "data-d5-key" Mark.key
                t.Attrs.attribute("transform",fun (row:RenderRow) -> row.Transform())
                appearance "fill" (fun style -> style.Fill)
                appearance "stroke" (fun style -> style.Stroke)
                appearance "stroke-width" (fun style -> style.StrokeWidth)
                appearance "font-size" (fun style -> style.FontSize)
                appearance "font-family" (fun style -> style.Family)
                appearance "font-weight" (fun style -> style.Weight)
                appearance "text-anchor" (fun style -> style.Anchor)
                appearance "dominant-baseline" (fun style -> style.Baseline)
                t.Attrs.attribute("aria-label", fun row -> Mark.label (row.Read()).Mark)
            |]) [| path; text |])

    let private definitionRow =
        let stopRow =
            Component.define (fun _ (read:unit -> int * GradientStop) -> read) (fun t ->
                t.element (HtmlTag "stop")
                    [|t.Attrs.attribute("offset", fun read -> Some(number (snd(read())).Offset))
                      t.Attrs.attribute("stop-color", fun read -> Some(Paint.toCss (snd(read())).Color))
                      t.Attrs.attribute("stop-opacity", fun read -> Some(number (snd(read())).Opacity))|] [||])
        let make tag attributes children =
            Component.define (fun _ (read:unit -> string * SceneDefinition) -> read) (fun t ->
                let attr name f = t.Attrs.attribute(name, fun read -> Some(f(snd(read()))))
                t.element (HtmlTag tag)
                    (Array.append [|t.Attrs.attribute("id", fun read -> let ns,d=read() in Some(definitionId ns (SceneDefinition.key d)))|] (attributes attr))
                    (children t))
        let clip =
            make "clipPath" (fun attr -> [|attr "clipPathUnits" (fun _ -> "userSpaceOnUse")|]) (fun t ->
                let rect f read = match snd(read()) with RectClip(_,b) -> Some(number(f b)) | _ -> None
                [|t.element (HtmlTag "rect")
                    [|t.Attrs.attribute("x", rect Bounds.x);t.Attrs.attribute("y", rect Bounds.y)
                      t.Attrs.attribute("width",rect Bounds.width);t.Attrs.attribute("height",rect Bounds.height)|] [||]|])
        let stops (t:TemplateBuilder<unit -> string * SceneDefinition>) =
            [|t.each fst (fun read ->
                match snd(read()) with
                | LinearGradient(_,_,_,s) | RadialGradient(_,_,_,s) -> s |> List.indexed |> List.toArray
                | _ -> [||]) stopRow|]
        let linear = make "linearGradient" (fun attr ->
            [|attr "gradientUnits" (fun _ -> "userSpaceOnUse")
              for name, f in ["x1",(fun (a:Point) (_:Point) -> a.X);"y1",(fun a _ -> a.Y);"x2",(fun _ b -> b.X);"y2",(fun _ b -> b.Y)] do
                  attr name (function LinearGradient(_,a,b,_) -> number(f a b) | _ -> "0")|]) stops
        let radial = make "radialGradient" (fun attr ->
            [|attr "gradientUnits" (fun _ -> "userSpaceOnUse")
              attr "cx" (function RadialGradient(_,p,_,_) -> number p.X | _ -> "0")
              attr "cy" (function RadialGradient(_,p,_,_) -> number p.Y | _ -> "0")
              attr "r" (function RadialGradient(_,_,r,_) -> number r | _ -> "0")|]) stops
        Component.define (fun _ (read:unit -> string * SceneDefinition) -> read) (fun t ->
            t.matchWith (fun read -> read()) (fun ((_,d) as value) ->
                match d with
                | RectClip _ -> t.arm clip value
                | LinearGradient _ -> t.arm linear value
                | RadialGradient _ -> t.arm radial value))

    let private build (dispatch:(string list -> string -> Ranvier.Dom.Event -> unit) option) =
        let mutable groupDefinition : Component<unit -> RenderNode> option = None
        let leaf =
            Component.define (fun _ (read:unit -> RenderNode) ->
                let mutable cached=ValueNone
                fun () ->
                    let item=read()
                    match cached with
                    | ValueSome struct(previous,value) when Object.ReferenceEquals(previous,item) -> value
                    | _ ->
                        let value=
                            match item.Node with
                            | Leaf mark -> {Mark=mark;Namespace=item.Namespace}
                            | _ -> invalidOp "Expected a leaf."
                        cached<-ValueSome struct(item,value)
                        value) (fun t -> t.render row id)
        let node =
            Component.define (fun _ (read:unit -> RenderNode) -> read) (fun t ->
                t.matchWith (fun read -> read()) (fun item ->
                    match item.Node with
                    | Leaf _ -> t.arm leaf item
                    | Group _ -> t.arm groupDefinition.Value item))
        let group =
            Component.define (fun _ (read:unit -> RenderNode) -> read) (fun t ->
                let spec read = match (read()).Node with Group(g,_) -> g | _ -> invalidOp "Expected a group."
                t.element (HtmlTag "g")
                    [|t.Attrs.attribute("data-d5-group", fun read -> Some((spec read).Key))
                      t.Attrs.attribute("transform",fun read -> Some(Transform.toSvg (spec read).Transform))
                      t.Attrs.attribute("clip-path",fun read -> (spec read).Clip |> Option.map (fun key -> "url(#"+definitionId (read()).Namespace key+")"))|]
                    [|t.each (fun item -> SceneNode.key item.Node) (fun read ->
                        let item=read()
                        match item.Node with
                        | Group(_,children) -> mapListToArray (fun child -> {item with Node=child}) children
                        | _ -> [||]) node|])
        groupDefinition <- Some group
        let flat =
            Component.define (fun _ (read:unit -> string * Scene) -> read) (fun t ->
                t.each (fun item -> Mark.key item.Mark) (fun read ->
                    let ns,scene=read()
                    mapListToArray (fun mark -> {Mark=mark;Namespace=ns}) (Scene.marks scene)) row)
        let composed =
            Component.define (fun _ (read:unit -> string * Scene) -> read) (fun t ->
                t.each (fun item -> SceneNode.key item.Node) (fun read ->
                    let ns,scene=read()
                    mapListToArray (fun n -> {Node=n;Namespace=ns}) (Scene.nodes scene)) node)
        Component.define (fun _ (read:unit -> Scene) -> "d5-"+Guid.NewGuid().ToString("N")+"-",read) (fun t ->
            svg<string * (unit -> Scene)>(
                [|t.Attrs.attribute("role","img")
                  t.Attrs.attribute("aria-label", fun (_,read) -> Some(Scene.title(read())))
                  t.Attrs.attribute("width",fun (_,read) -> Some(number(Scene.width(read()))))
                  t.Attrs.attribute("height",fun (_,read) -> Some(number(Scene.height(read()))))
                  t.Attrs.attribute("viewBox",fun (_,read) -> let s=read() in Some("0 0 "+number(Scene.width s)+" "+number(Scene.height s)))
                  // One listener per event type on the root hears every mark and finds it from the event target.
                  match dispatch with
                  | Some dispatch ->
                      for name in markEvents do
                          t.Events.on(name, fun _ event -> markPath event |> Option.iter (fun path -> dispatch path name event))
                  | None -> ()|]
            ).Run
                [|t.element (HtmlTag "defs") [||]
                    [|t.each (snd >> SceneDefinition.key) (fun (ns,read) -> mapListToArray (fun d -> ns,d) (Scene.definitions(read()))) definitionRow|]
                  t.matchWith (fun (ns,read) -> ns,read()) (fun ((_,scene) as value) ->
                    if Scene.isComposed scene
                    then t.arm composed value else t.arm flat value)|])

    /// <summary>Creates retained keyed scenes with mount-local definitions and scoped group identities. Each mark event reaches dispatch with the keys of the groups around the mark, outermost first, then the mark key, and the event name. The listeners are on the scene's svg root, one per event type; a mark has none of its own.</summary>
    let createScoped dispatch = build (Some dispatch)

    /// <summary>A reusable scene component that forwards each mark event to dispatch with the leaf mark key and event name; group scopes are dropped.</summary>
    let create dispatch = createScoped (fun path name event -> dispatch (List.last path) name event)

    /// <summary>A shared renderer component that ignores mark events and adds no event listeners.</summary>
    let passive = build None
