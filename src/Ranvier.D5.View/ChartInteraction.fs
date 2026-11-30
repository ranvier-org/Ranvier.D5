namespace Ranvier.D5.View

open System
open Ranvier
open Ranvier.D5
open Ranvier.D5.Charts

/// <summary>Owns a chart's gesture and selection signals, effects and input adapter. Dispose it on the graph thread, or dispose its parent owner, to release them and the native listeners.</summary>
type OwnedChartInteraction internal (readGesture:unit->GestureState,readSelection:unit->SelectionState,input:OwnedInput,dispose:unit->unit) =
    /// <summary>The current gesture state; a tracked signal read.</summary>
    member _.Gesture=readGesture()
    /// <summary>The current hover, focus and selection state; a tracked signal read.</summary>
    member _.Selection=readSelection()
    /// <summary>Sends an input event through the owned input adapter as a native listener would; call on the graph thread.</summary>
    member _.Send event=input.Send event
    interface IDisposable with member _.Dispose()=dispose()

/// <summary>Hit-tested hover, focus, selection and gesture handling for a rendered chart.</summary>
[<RequireQualifiedAccess>]
module ChartInteraction =
    let private center = function
        | HitRegion(_,_,anchor) -> anchor
        | HitPoint(point,_) -> point
        | HitSector(point,inner,outer,start,finish) ->
            let offset=Curves.radialPoint ((start+finish)/2.) ((inner+outer)/2.)
            Point.create (point.X+offset.X) (point.Y+offset.Y)
        | HitBounds bounds -> Point.create (Bounds.x bounds+Bounds.width bounds/2.) (Bounds.y bounds+Bounds.height bounds/2.)
    let private preparePolygon (points: Point list) =
        match points with
        | first :: _ :: _ :: _ ->
            let edges = Array.zeroCreate (List.length points)
            let mutable remaining = points

            for i = 0 to edges.Length - 1 do
                let a = remaining.Head
                remaining <- remaining.Tail
                edges[i] <- struct (a, if remaining.IsEmpty then first else remaining.Head)

            edges
        | _ -> Array.empty

    let private containsPolygon (edges: struct (Point * Point) array) (point: Point) =
        let mutable inside = false

        for struct (a, b) in edges do
            if
                (a.Y > point.Y) <> (b.Y > point.Y)
                && Predicates.orient2d a b point = compare b.Y a.Y
            then
                inside <- not inside

        inside

    let private hoverId point (output: ChartOutput) =
        let mutable ids = []

        for target in output.HitTargets do
            if HitTest.visibleAt point target && HitTest.contains point target.Geometry then
                ids <- target.DataIds

        List.tryHead ids

    /// <summary>Owns linked selection and gesture signals. Brush/lasso select hit-target centers; tooltip clients read Hovered and semantic descriptions.</summary>
    let private attachCore dispose element readConfig readChart readDomain onCommand =
        let gesture=Api.createSignal Gesture.empty
        let selection=Api.createSignal Selection.empty
        let select message=
            let current=selection.Value
            let next=Selection.update message current
            if next<>current then selection.Value<-next
        let execute command =
            let chart=readChart()
            match command with
            | GestureCommand.Hover point ->
                let id=point |> Option.bind (fun point -> hoverId point chart)
                select(SelectionMessage.Hover id)
            | GestureCommand.SelectRectangle bounds ->
                chart.HitTargets |> List.filter (fun target -> let p=center target.Geometry in HitTest.visibleAt p target && Bounds.contains p bounds) |> List.collect (fun target -> target.DataIds) |> Set.ofList |> SelectionMessage.Replace |> select
            | GestureCommand.SelectLasso polygon ->
                let edges=preparePolygon polygon
                chart.HitTargets |> List.filter (fun target -> let p=center target.Geometry in HitTest.visibleAt p target && containsPolygon edges p) |> List.collect (fun target -> target.DataIds) |> Set.ofList |> SelectionMessage.Replace |> select
            | GestureCommand.MoveFocus delta -> select(SelectionMessage.MoveFocus delta)
            | GestureCommand.SelectFocused -> select SelectionMessage.SelectFocused
            | GestureCommand.ClearSelection -> select SelectionMessage.Clear
            | _ -> ()
            onCommand command
        let input=InputAdapter.attach element readConfig (fun () -> gesture.Value) (fun value -> gesture.Value<-value) execute
        let mutable previousBounds=None
        Api.createEffect(fun () ->
            let chart=readChart()
            let ids=chart.Semantics |> List.collect (fun item -> item.DataIds) |> List.distinct
            let domain=readDomain |> Option.map(fun read -> read())
            Api.untrack(fun () -> Api.batch(fun () ->
                match domain with
                | None -> select(SelectionMessage.Available ids)
                | Some sourceIds ->
                    let current=selection.Value
                    let next=Selection.reconcile sourceIds ids current
                    if next<>current then selection.Value<-next
                if previousBounds.IsSome && previousBounds.Value<>chart.PlotBounds then input.Send InputEvent.Resize
                previousBounds<-Some chart.PlotBounds
                gesture.Value.Target |> Option.iter (fun target ->
                    if not(chart.Semantics |> List.exists (fun item -> item.MarkPath=target)) then input.Send(InputEvent.NodeExit target))))) |> ignore
        new OwnedChartInteraction((fun () -> gesture.Value),(fun () -> selection.Value),input,dispose)

    /// <summary>Creates an independently disposable interaction scope owned by the current signal owner.</summary>
    let attach element readConfig readChart onCommand =
        Api.createRoot(fun owner -> attachCore (fun () -> owner.Dispose()) element readConfig readChart None onCommand)

    /// Retains source selection across visible reductions while keeping hover and focus visible.
    let attachWithSelectionDomain element readConfig readChart (readDomain:unit -> Set<string>) onCommand =
        Api.createRoot(fun owner -> attachCore (fun () -> owner.Dispose()) element readConfig readChart (Some readDomain) onCommand)
