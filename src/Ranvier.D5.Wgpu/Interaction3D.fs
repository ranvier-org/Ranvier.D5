namespace Ranvier.D5.Wgpu

open System
open System.Collections.Generic
open System.Numerics
#if FABLE_COMPILER
open Ranvier.D5.Wgpu.FableCompat3D
#endif
open Ranvier
open Ranvier.D5
open Ranvier.Wgpu

/// <summary>Camera rotation behavior for interactive 3D plot controls.</summary>
[<RequireQualifiedAccess; Struct>]
type OrbitMode3D =
    /// <summary>Constrained azimuth/elevation orbit keeping world <c>+Y</c> upright.</summary>
    | Turntable
    /// <summary>Quaternion trackball supporting unconstrained full-sphere rotation.</summary>
    | Arcball

/// <summary>Optional world-axis constraint applied while panning a <c>PlotCamera3D</c>.</summary>
[<RequireQualifiedAccess; Struct>]
type AxisLock3D =
    /// <summary>Pans freely across both screen-aligned camera axes.</summary>
    | Free
    /// <summary>Restricts pan translation to world <c>X</c>.</summary>
    | LockX
    /// <summary>Restricts pan translation to world <c>Y</c>.</summary>
    | LockY
    /// <summary>Restricts pan translation to world <c>Z</c>.</summary>
    | LockZ

/// <summary>Immutable interactive 3D plot camera pose supporting turntable, arcball, zoom, pan, and orthographic-to-perspective transitions.</summary>
[<Struct>]
type PlotCamera3D =
    {
        /// <summary>Selected rotation kinematics (<c>Turntable</c> or <c>Arcball</c>).</summary>
        Mode: OrbitMode3D
        /// <summary>Horizontal turntable azimuth angle in radians.</summary>
        AzimuthRad: float32
        /// <summary>Vertical turntable elevation angle in radians, clamped away from gimbal poles.</summary>
        ElevationRad: float32
        /// <summary>Orientation quaternion used when <c>Mode = OrbitMode3D.Arcball</c>.</summary>
        Arcball: Quaternion
        /// <summary>Positive magnification multiplier (<c>1.0f</c> frames <c>Scale3D.fitRadius</c>).</summary>
        Zoom: float32
        /// <summary>World-space focus/pan target offset relative to the centered plot box origin.</summary>
        PanOffset: Vector3
        /// <summary>Projection blend factor in <c>[0.0, 1.0]</c> (<c>0.0f</c> orthographic, <c>1.0f</c> 45-degree perspective).</summary>
        Perspectiveness: float32
    }

/// <summary>Pure reducers and <c>Camera3D</c> conversion for <c>PlotCamera3D</c>.</summary>
[<RequireQualifiedAccess>]
module PlotCamera3D =
    [<Literal>]
    let private MaxPitchRad = 1.483529864f // 85 degrees in radians

    [<Literal>]
    let private OrbitSensitivityRadPerPx = 0.006f

    [<Literal>]
    let private MinZoom = 0.05f

    [<Literal>]
    let private MaxZoom = 100.0f

    let private clampZoom (zoom: float32) : float32 =
        if Check3D.isFinite32 zoom && zoom > 0.0f then
            Math.Clamp (zoom, MinZoom, MaxZoom)
        else
            1.0f

    let private clampElevation (elevRad: float32) : float32 =
        if Check3D.isFinite32 elevRad then
            Math.Clamp (elevRad, -MaxPitchRad, MaxPitchRad)
        else
            0.0f

    let private normalizeQuat (q: Quaternion) : Quaternion =
        if
            Check3D.isFinite32 q.X
            && Check3D.isFinite32 q.Y
            && Check3D.isFinite32 q.Z
            && Check3D.isFinite32 q.W
        then
            let lenSq = q.LengthSquared ()
            if Check3D.isFinite32 lenSq && lenSq > 1e-12f then Quaternion.Normalize q else Quaternion.Identity
        else
            Quaternion.Identity

    let private cameraBasis (camera: PlotCamera3D) : struct (Vector3 * Vector3) =
        match camera.Mode with
        | OrbitMode3D.Turntable ->
            let yaw = if Check3D.isFinite32 camera.AzimuthRad then camera.AzimuthRad else 0.0f
            let pitch = clampElevation camera.ElevationRad
            let cp = MathF.Cos pitch
            let offsetDir = Vector3 (cp * MathF.Sin yaw, MathF.Sin pitch, cp * MathF.Cos yaw)
            let rightCross = Vector3.Cross (Vector3.UnitY, offsetDir)

            let right =
                if rightCross.LengthSquared () > 1e-12f then
                    Vector3.Normalize rightCross
                else
                    Vector3.UnitX

            let upCross = Vector3.Cross (offsetDir, right)

            let up =
                if upCross.LengthSquared () > 1e-12f then
                    Vector3.Normalize upCross
                else
                    Vector3.UnitY

            struct (right, up)
        | OrbitMode3D.Arcball ->
            let m = Orientation3D.matrixFromQuaternion (normalizeQuat camera.Arcball)
            let right = Vector3.Normalize (Vector3.Transform (Vector3.UnitX, m))
            let up = Vector3.Normalize (Vector3.Transform (Vector3.UnitY, m))
            struct (right, up)

    /// <summary>Default camera matching Makie <c>Axis3</c> (<c>Turntable</c>, <c>AzimuthRad = 1.275 * pi</c>, <c>ElevationRad = pi / 8</c>, orthographic).</summary>
    let defaultValue: PlotCamera3D =
        {
            Mode = OrbitMode3D.Turntable
            AzimuthRad = 1.275f * MathF.PI
            ElevationRad = MathF.PI / 8.0f
            Arcball = Quaternion.Identity
            Zoom = 1.0f
            PanOffset = Vector3.Zero
            Perspectiveness = 0.0f
        }

    /// <summary>Applies pointer drag deltas in logical pixels according to <c>camera.Mode</c>.</summary>
    let orbitBy (deltaPixelsX: float32) (deltaPixelsY: float32) (camera: PlotCamera3D) : PlotCamera3D =
        Check3D.finite32 (nameof deltaPixelsX) deltaPixelsX
        Check3D.finite32 (nameof deltaPixelsY) deltaPixelsY

        match camera.Mode with
        | OrbitMode3D.Turntable ->
            let az = if Check3D.isFinite32 camera.AzimuthRad then camera.AzimuthRad else 0.0f
            let el = clampElevation camera.ElevationRad

            { camera with
                AzimuthRad = az - deltaPixelsX * OrbitSensitivityRadPerPx
                ElevationRad = clampElevation (el + deltaPixelsY * OrbitSensitivityRadPerPx)
            }
        | OrbitMode3D.Arcball ->
            let q0 = normalizeQuat camera.Arcball
            let yawQ = Quaternion.CreateFromAxisAngle (Vector3.UnitY, -deltaPixelsX * OrbitSensitivityRadPerPx)
            let pitchQ = Quaternion.CreateFromAxisAngle (Vector3.UnitX, -deltaPixelsY * OrbitSensitivityRadPerPx)
            let qNext = normalizeQuat (q0 * yawQ * pitchQ)
            { camera with Arcball = qNext }

    /// <summary>Pans the camera target by normalized viewport deltas scaled to <c>fitRadius</c>, optionally constrained along one world axis.</summary>
    let panBy (fitRadius: float32) (lockAxis: AxisLock3D) (deltaNormX: float32) (deltaNormY: float32) (camera: PlotCamera3D) : PlotCamera3D =
        Check3D.positive32 (nameof fitRadius) fitRadius
        Check3D.finite32 (nameof deltaNormX) deltaNormX
        Check3D.finite32 (nameof deltaNormY) deltaNormY

        let struct (right, camUp) = cameraBasis camera
        let worldSpan = 2.0f * fitRadius / clampZoom camera.Zoom
        let rawDelta = (-right * deltaNormX + camUp * deltaNormY) * worldSpan

        let lockedDelta =
            match lockAxis with
            | AxisLock3D.Free -> rawDelta
            | AxisLock3D.LockX -> Vector3 (rawDelta.X, 0.0f, 0.0f)
            | AxisLock3D.LockY -> Vector3 (0.0f, rawDelta.Y, 0.0f)
            | AxisLock3D.LockZ -> Vector3 (0.0f, 0.0f, rawDelta.Z)

        { camera with PanOffset = camera.PanOffset + lockedDelta }

    /// <summary>Multiplies camera magnification by positive <c>factor</c>, clamped to supported precision bounds.</summary>
    let zoomBy (factor: float32) (camera: PlotCamera3D) : PlotCamera3D =
        Check3D.positive32 (nameof factor) factor
        { camera with Zoom = clampZoom (clampZoom camera.Zoom * factor) }

    /// <summary>Moves the camera focus target to <c>worldTarget</c>.</summary>
    let focusOn (worldTarget: Vector3) (camera: PlotCamera3D) : PlotCamera3D =
        Check3D.vector3 (nameof worldTarget) worldTarget
        { camera with PanOffset = worldTarget }

    /// <summary>Switches <c>camera.Mode</c> between <c>Turntable</c> and <c>Arcball</c> while preserving the continuous world-space camera pose.</summary>
    let withMode (mode: OrbitMode3D) (camera: PlotCamera3D) : PlotCamera3D =
        if camera.Mode = mode then
            camera
        else
            match mode with
            | OrbitMode3D.Arcball ->
                let yaw = if Check3D.isFinite32 camera.AzimuthRad then camera.AzimuthRad else 0.0f
                let pitch = clampElevation camera.ElevationRad
                let yawQ = Quaternion.CreateFromAxisAngle (Vector3.UnitY, yaw)
                let pitchQ = Quaternion.CreateFromAxisAngle (Vector3.UnitX, -pitch)
                let q = normalizeQuat (yawQ * pitchQ)
                { camera with Mode = OrbitMode3D.Arcball; Arcball = q }
            | OrbitMode3D.Turntable ->
                let m = Orientation3D.matrixFromQuaternion (normalizeQuat camera.Arcball)
                let offsetDir = Vector3.Normalize (Vector3.Transform (Vector3.UnitZ, m))
                let pitch = clampElevation (MathF.Asin (Math.Clamp (offsetDir.Y, -1.0f, 1.0f)))

                let yaw =
                    if MathF.Abs offsetDir.X > 1e-6f || MathF.Abs offsetDir.Z > 1e-6f then
                        MathF.Atan2 (offsetDir.X, offsetDir.Z)
                    elif Check3D.isFinite32 camera.AzimuthRad then
                        camera.AzimuthRad
                    else
                        0.0f

                { camera with Mode = OrbitMode3D.Turntable; AzimuthRad = yaw; ElevationRad = pitch }

    let private buildPose (camera: PlotCamera3D) (target: Vector3) (dist: float32) (fovYDeg: float32) (nearP: float32) (farP: float32) : Camera3D =
        match camera.Mode with
        | OrbitMode3D.Turntable ->
            let yawRad = if Check3D.isFinite32 camera.AzimuthRad then camera.AzimuthRad else 0.0f
            let yawDeg = yawRad * 180.0f / MathF.PI
            let pitchDeg = clampElevation camera.ElevationRad * 180.0f / MathF.PI

            let baseCam =
                if fovYDeg < 0.0f then
                    Camera3D.orthographic target yawDeg pitchDeg (-fovYDeg) dist
                else
                    Camera3D.orbit target yawDeg pitchDeg dist fovYDeg

            { baseCam with NearPlane = nearP; FarPlane = farP }
        | OrbitMode3D.Arcball ->
            let m = Orientation3D.matrixFromQuaternion (normalizeQuat camera.Arcball)
            let offsetDir = Vector3.Normalize (Vector3.Transform (Vector3.UnitZ, m))
            let camUp = Vector3.Normalize (Vector3.Transform (Vector3.UnitY, m))

            {
                Position = target + offsetDir * dist
                Target = target
                Up = camUp
                FovYDeg = fovYDeg
                NearPlane = nearP
                FarPlane = farP
            }

    /// <summary>Converts an interactive <c>PlotCamera3D</c> into a <c>Ranvier.Wgpu.Camera3D</c> framing <c>scale</c> with zoom-safe clipping planes.</summary>
    let toCamera3D (scale: Scale3D) (camera: PlotCamera3D) : Camera3D =
        if isNull (box scale) then
            nullArg (nameof scale)

        if camera.Perspectiveness <> camera.Perspectiveness then
            raise (ArgumentOutOfRangeException ("Perspectiveness", "Camera perspectiveness cannot be NaN."))

        Check3D.vector3 "PanOffset" camera.PanOffset

        let boxRadius = max 1e-4f (Scale3D.fitRadius scale)
        let zoom = clampZoom camera.Zoom
        let viewRadius = boxRadius / zoom
        let p = Math.Clamp (camera.Perspectiveness, 0.0f, 1.0f)
        let target = camera.PanOffset
        let panDist = target.Length ()

        if p <= 1e-4f then
            let dist = max 4.0f (boxRadius * 4.0f + panDist)
            let boxClearance = boxRadius * 4.0f + panDist
            buildPose camera target dist (-abs viewRadius) (max 0.01f (dist - boxClearance)) (dist + boxClearance)
        else
            let fovYDeg = max 0.5f (p * 45.0f)
            let dist = viewRadius / MathF.Sin (fovYDeg * MathF.PI / 360.0f)
            let boxMargin = boxRadius * 2.5f + panDist
            let nearFloor = max 1e-4f (min 0.01f (dist * 0.05f))
            let nearP = max nearFloor (dist - boxMargin)
            buildPose camera target dist fovYDeg nearP (max (nearP + 0.1f) (dist + boxMargin))

/// <summary>Resolved keyed GPU picking result pairing layer/key identity with world and inverted data coordinates.</summary>
[<Struct>]
type PickedMark<'K> =
    {
        /// <summary>Layer prefix byte assigned to the picked sink.</summary>
        LayerId: byte
        /// <summary>Stable key identifying the picked item within the sink's projection.</summary>
        Key: 'K
        /// <summary>Picked 3D world-space intersection coordinate.</summary>
        WorldPosition: Vector3
        /// <summary>World coordinate inverted back through <c>Scale3D</c> into data coordinates.</summary>
        DataPoint: Point3
    }

/// <summary>Non-generic GPU picking resolver enabling multi-layer <c>ScenePass</c> lookups across heterogeneous keyed sinks.</summary>
type IPickResolver =
    /// <summary>Layer prefix byte identifying this sink's <c>PickId</c> namespace (<c>1uy .. 255uy</c>).</summary>
    abstract LayerId: byte
    /// <summary>Number of currently active GPU slots tracked by this sink.</summary>
    abstract ActiveCount: int
    /// <summary>Returns true when <c>pickId</c> belongs to this layer and addresses a currently active slot.</summary>
    abstract ContainsPick: pickId: uint32 -> bool
    /// <summary>Resolves <c>pickId</c> to its boxed key when active, or <c>ValueNone</c> when foreign or retired.</summary>
    abstract TryResolveBoxedKey: pickId: uint32 -> obj voption

/// <summary>Strongly typed GPU picking resolver implemented by keyed reactive sinks for zero-boxing resolution.</summary>
type IKeyedPickResolver<'K when 'K: equality> =
    inherit IPickResolver
    /// <summary>Resolves <c>pickId</c> to its active strongly typed key, returning <c>ValueNone</c> when foreign or retired.</summary>
    abstract TryResolvePick: pickId: uint32 -> 'K voption

module internal OwnerCleanup =
    let tryOnCleanup (cleanup: unit -> unit) =
        match Graph.TryCurrent with
        | ValueSome _ ->
            match Api.tryGetOwner () with
            | ValueSome _ -> Api.onCleanup cleanup
            | ValueNone -> ()
        | ValueNone -> ()

module internal PickEncoding =
    [<Literal>]
    let MaxSlotsPerLayer = 0x00FFFFFE

    let validateLayerId (layerId: byte) =
        if layerId = 0uy then
            raise (ArgumentOutOfRangeException (nameof layerId, "Pick layerId must be in [1 .. 255]."))

    let inline encode (layerId: byte) (slot: int) : uint32 =
        if layerId = 0uy then
            0u
        else
            (uint32 layerId <<< 24) ||| uint32 (slot + 1)

    let inline tryDecodeSlot (layerId: byte) (activeCount: int) (pickId: uint32) : int voption =
        if layerId = 0uy || (pickId >>> 24) <> uint32 layerId then
            ValueNone
        else
            let slot = int (pickId &&& 0x00FFFFFFu) - 1

            if slot >= 0 && slot < activeCount then
                ValueSome slot
            else
                ValueNone

module internal SlotSort =
    let private insertionSort (arr: int array) (lo: int) (hi: int) =
        for i = lo + 1 to hi do
            let x = arr[i]
            let mutable j = i - 1

            while j >= lo && arr[j] > x do
                arr[j + 1] <- arr[j]
                j <- j - 1

            arr[j + 1] <- x

    let rec private qsort (arr: int array) (lo: int) (hi: int) =
        if hi - lo <= 16 then
            insertionSort arr lo hi
        else
            let mid = lo + ((hi - lo) >>> 1)

            if arr[mid] < arr[lo] then
                let t = arr[lo]
                arr[lo] <- arr[mid]
                arr[mid] <- t

            if arr[hi] < arr[lo] then
                let t = arr[lo]
                arr[lo] <- arr[hi]
                arr[hi] <- t

            if arr[hi] < arr[mid] then
                let t = arr[mid]
                arr[mid] <- arr[hi]
                arr[hi] <- t

            let pivot = arr[mid]
            let mutable i = lo
            let mutable j = hi

            while i <= j do
                while arr[i] < pivot do
                    i <- i + 1

                while arr[j] > pivot do
                    j <- j - 1

                if i <= j then
                    let t = arr[i]
                    arr[i] <- arr[j]
                    arr[j] <- t
                    i <- i + 1
                    j <- j - 1

            if lo < j then
                qsort arr lo j

            if i < hi then
                qsort arr i hi

    let sortPrefix (arr: int array) (count: int) =
        if count > 1 then
            qsort arr 0 (count - 1)

type internal IKeyedSinkSync<'K when 'K: equality> =
    abstract ActiveCount: int
    abstract LastUpdatedSlots: int
    abstract TryResolvePick: pickId: uint32 -> 'K voption

[<Sealed>]
type internal KeyedSlotSync<'K, 'Datum, 'Gpu when 'K: equality>
    (
        layerId: byte,
        slotsPerItem: int,
        preserveOrder: bool,
        readScale: unit -> Scale3D,
        rows: Projection<'K, 'Datum>,
        packSlot: Scale3D -> uint32 -> 'Datum -> 'Gpu array -> int -> bool,
        rewritePickId: 'Gpu array -> int -> uint32 -> unit,
        uploadFull: 'Gpu array -> int -> unit,
        uploadRange: int -> 'Gpu array -> int -> int -> unit,
        resizeBatch: int -> unit
    ) =
    let keyToSlot = Dictionary<'K, int>(HashIdentity.Structural)
    let mutable hasNullKey = false
    let mutable nullSlot = -1
    let mutable slotToKey = Array.zeroCreate<'K> 16
    let mutable shadow = Array.zeroCreate<'Gpu> (16 * slotsPerItem)
    let mutable dirtyTag = Array.zeroCreate<int> 16
    let mutable dirtySlots = Array.zeroCreate<int> 16
    let mutable dirtyGen = 1
    let mutable dirtyCount = 0
    let orderedKeys = if preserveOrder then ResizeArray<'K>() else null
    let mutable activeCount = 0
    let mutable prevBatchCount = 0
    let mutable lastUpdatedSlots = 0
    let mutable initialized = false
    let mutable lastScale = Unchecked.defaultof<Scale3D>
    let mutable previousKeyCount = 0
    let tempMoved = Array.zeroCreate<'Gpu> slotsPerItem

    let ensureCapacity (neededItems: int) =
        if neededItems > slotToKey.Length then
            let newCap = max neededItems (max 16 (slotToKey.Length * 2))
            let nextKeys = Array.zeroCreate<'K> newCap
            Array.Copy (slotToKey, nextKeys, min activeCount slotToKey.Length)
            slotToKey <- nextKeys

            let nextShadow = Array.zeroCreate<'Gpu> (newCap * slotsPerItem)
            Array.Copy (shadow, nextShadow, min (activeCount * slotsPerItem) shadow.Length)
            shadow <- nextShadow

            let nextTag = Array.zeroCreate<int> newCap
            Array.Copy (dirtyTag, nextTag, dirtyTag.Length)
            dirtyTag <- nextTag

            let nextDirty = Array.zeroCreate<int> newCap
            Array.Copy (dirtySlots, nextDirty, min dirtyCount dirtySlots.Length)
            dirtySlots <- nextDirty

    let tryFindSlot (key: 'K) : int voption =
        if isNull (box key) then
            if hasNullKey then ValueSome nullSlot else ValueNone
        else
            match keyToSlot.TryGetValue key with
            | true, slot -> ValueSome slot
            | _ -> ValueNone

    let setSlotMapping (key: 'K) (slot: int) =
        if isNull (box key) then
            hasNullKey <- true
            nullSlot <- slot
        else
            keyToSlot[key] <- slot

        slotToKey[slot] <- key

    let removeSlotMapping (key: 'K) =
        if isNull (box key) then
            hasNullKey <- false
            nullSlot <- -1
        else
            keyToSlot.Remove key |> ignore

    let clearMappings () =
        hasNullKey <- false
        nullSlot <- -1
        keyToSlot.Clear ()

    let markDirty (slot: int) =
        if dirtyTag[slot] <> dirtyGen then
            dirtyTag[slot] <- dirtyGen
            dirtySlots[dirtyCount] <- slot
            dirtyCount <- dirtyCount + 1

    let nextDirtyGen () =
        if dirtyGen = Int32.MaxValue then
            for i = 0 to dirtyTag.Length - 1 do
                dirtyTag[i] <- 0

            dirtyGen <- 1
        else
            dirtyGen <- dirtyGen + 1

        dirtyCount <- 0

    let tryReadRow (key: 'K) : 'Datum voption =
        Api.untrack (fun () ->
            try
                rows.TryGet key
            with NotReadyException _ ->
                ValueNone)

    let writeSlot (curScale: Scale3D) (slot: int) (datum: 'Datum) : bool =
        if layerId <> 0uy && slot >= PickEncoding.MaxSlotsPerLayer then
            raise (InvalidOperationException $"Keyed GPU layer {layerId} exceeded maximum pickable slot capacity ({PickEncoding.MaxSlotsPerLayer}).")

        let pickId = PickEncoding.encode layerId slot
        packSlot curScale pickId datum shadow (slot * slotsPerItem)

    let syncOrderedKeys (keys: 'K array) =
        if preserveOrder then
            orderedKeys.Clear ()
            orderedKeys.AddRange keys

    let findOrderedInsertSlot (key: 'K) : int =
        let mutable precedingActive = 0
        let mutable found = false
        let mutable i = 0

        while not found && i < orderedKeys.Count do
            let k = orderedKeys[i]

            if k = key then
                found <- true
            elif (tryFindSlot k).IsSome then
                precedingActive <- precedingActive + 1

            i <- i + 1

        if found then precedingActive else activeCount

    let copySlot (srcSlot: int) (dstSlot: int) =
        slotToKey[dstSlot] <- slotToKey[srcSlot]
        let srcBase = srcSlot * slotsPerItem
        let dstBase = dstSlot * slotsPerItem

        for k = 0 to slotsPerItem - 1 do
            shadow[dstBase + k] <- shadow[srcBase + k]

    let shiftSlotsLeft (startSlot: int) (endInclusive: int) =
        for s = startSlot to endInclusive do
            copySlot (s + 1) s

    let shiftSlotsRight (startSlot: int) (endInclusive: int) =
        for s = endInclusive downto startSlot do
            copySlot s (s + 1)

    let insertOrdered (curScale: Scale3D) (key: 'K) (datum: 'Datum) =
        if layerId <> 0uy && activeCount >= PickEncoding.MaxSlotsPerLayer then
            raise (InvalidOperationException $"Keyed GPU layer {layerId} exceeded maximum pickable slot capacity ({PickEncoding.MaxSlotsPerLayer}).")

        let insertSlot = findOrderedInsertSlot key
        ensureCapacity (activeCount + 1)
        let pickId = PickEncoding.encode layerId insertSlot

        if packSlot curScale pickId datum tempMoved 0 then
            if insertSlot < activeCount then
                shiftSlotsRight insertSlot (activeCount - 1)

            slotToKey[insertSlot] <- key
            let dstBase = insertSlot * slotsPerItem

            for k = 0 to slotsPerItem - 1 do
                shadow[dstBase + k] <- tempMoved[k]

            activeCount <- activeCount + 1

            for s = insertSlot to activeCount - 1 do
                setSlotMapping slotToKey[s] s

                if layerId <> 0uy && s > insertSlot then
                    rewritePickId shadow (s * slotsPerItem) (PickEncoding.encode layerId s)

                markDirty s

    let removeAtSlot (slot: int) =
        let oldKey = slotToKey[slot]
        removeSlotMapping oldKey
        let lastSlot = activeCount - 1
        activeCount <- lastSlot

        if slot < lastSlot then
            if preserveOrder then
                shiftSlotsLeft slot (lastSlot - 1)

                for s = slot to lastSlot - 1 do
                    setSlotMapping slotToKey[s] s

                    if layerId <> 0uy then
                        rewritePickId shadow (s * slotsPerItem) (PickEncoding.encode layerId s)

                    markDirty s
            else
                copySlot lastSlot slot

                if layerId <> 0uy then
                    rewritePickId shadow (slot * slotsPerItem) (PickEncoding.encode layerId slot)

                setSlotMapping slotToKey[slot] slot
                markDirty slot

        slotToKey[lastSlot] <- Unchecked.defaultof<'K>

    let rebuildFull (keys: 'K array) (curScale: Scale3D) =
        nextDirtyGen ()
        clearMappings ()
        syncOrderedKeys keys
        ensureCapacity keys.Length
        let prevActive = activeCount
        let mutable nextCount = 0

        for i = 0 to keys.Length - 1 do
            let key = keys[i]

            match tryReadRow key with
            | ValueSome datum ->
                if writeSlot curScale nextCount datum then
                    setSlotMapping key nextCount
                    nextCount <- nextCount + 1
            | ValueNone -> ()

        for i = nextCount to prevActive - 1 do
            slotToKey[i] <- Unchecked.defaultof<'K>

        activeCount <- nextCount
        uploadFull shadow (nextCount * slotsPerItem)
        prevBatchCount <- nextCount
        lastUpdatedSlots <- nextCount
        previousKeyCount <- keys.Length

    let flushIncremental () =
        if activeCount > prevBatchCount then
            resizeBatch (activeCount * slotsPerItem)

        let mutable validDirty = 0

        for i = 0 to dirtyCount - 1 do
            let s = dirtySlots[i]

            if s >= 0 && s < activeCount then
                dirtySlots[validDirty] <- s
                validDirty <- validDirty + 1

        if validDirty = 0 then
            lastUpdatedSlots <- 0
        else
            SlotSort.sortPrefix dirtySlots validDirty
            let mutable totalUploaded = 0
            let mutable runStart = dirtySlots[0]
            let mutable runEnd = runStart

            for i = 1 to validDirty - 1 do
                let s = dirtySlots[i]

                if s = runEnd + 1 then
                    runEnd <- s
                else
                    let runLen = runEnd - runStart + 1
                    uploadRange (runStart * slotsPerItem) shadow (runStart * slotsPerItem) (runLen * slotsPerItem)
                    totalUploaded <- totalUploaded + runLen
                    runStart <- s
                    runEnd <- s

            let lastLen = runEnd - runStart + 1
            uploadRange (runStart * slotsPerItem) shadow (runStart * slotsPerItem) (lastLen * slotsPerItem)
            lastUpdatedSlots <- totalUploaded + lastLen

        if activeCount < prevBatchCount then
            resizeBatch (activeCount * slotsPerItem)

        prevBatchCount <- activeCount
        nextDirtyGen ()

    let applyUpserts (curScale: Scale3D) (delta: ProjectionDelta<'K>) (skipAdded: bool) =
        for kvp in delta.Changes do
            let ch = kvp.Value

            if ch <> KeyChange.Removed && not (skipAdded && ch = KeyChange.Added) then
                let key = kvp.Key

                match tryReadRow key, tryFindSlot key with
                | ValueSome datum, ValueSome slot ->
                    if writeSlot curScale slot datum then
                        markDirty slot
                    else
                        removeAtSlot slot
                | ValueSome datum, ValueNone ->
                    if preserveOrder then
                        insertOrdered curScale key datum
                    else
                        let slot = activeCount
                        ensureCapacity (slot + 1)

                        if writeSlot curScale slot datum then
                            setSlotMapping key slot
                            activeCount <- slot + 1
                            markDirty slot
                | ValueNone, ValueSome slot -> removeAtSlot slot
                | ValueNone, ValueNone -> ()

    let tryApplyPositional (curScale: Scale3D) (delta: ProjectionDelta<'K>) : bool =
        if activeCount <> previousKeyCount then
            false
        else
            let edits = delta.Positional
            let maxCount = max activeCount delta.Keys.Length
            ensureCapacity maxCount
            let mutable curCount = activeCount
            let mutable minTouched = Int32.MaxValue
            let mutable maxTouched = -1
            let mutable ok = true
            let mutable ei = 0

            while ok && ei < edits.Count do
                match edits[ei] with
                | PositionalChange.RemoveAt idx ->
                    if idx < 0 || idx >= curCount then
                        ok <- false
                    else
                        removeSlotMapping slotToKey[idx]
                        shiftSlotsLeft idx (curCount - 2)

                        if idx < curCount - 1 then
                            minTouched <- min minTouched idx
                            maxTouched <- max maxTouched (curCount - 2)

                        curCount <- curCount - 1
                        slotToKey[curCount] <- Unchecked.defaultof<'K>
                | PositionalChange.InsertAt (idx, key) ->
                    if idx < 0 || idx > curCount then
                        ok <- false
                    else
                        match tryReadRow key with
                        | ValueNone -> ok <- false
                        | ValueSome datum ->
                            shiftSlotsRight idx (curCount - 1)

                            if not (writeSlot curScale idx datum) then
                                ok <- false
                            else
                                slotToKey[idx] <- key
                                minTouched <- min minTouched idx
                                maxTouched <- max maxTouched curCount
                                curCount <- curCount + 1
                | PositionalChange.Move (oldIdx, newIdx) ->
                    if oldIdx < 0 || oldIdx >= curCount || newIdx < 0 || newIdx >= curCount then
                        ok <- false
                    elif oldIdx <> newIdx then
                        let movedKey = slotToKey[oldIdx]
                        let oldBase = oldIdx * slotsPerItem

                        for k = 0 to slotsPerItem - 1 do
                            tempMoved[k] <- shadow[oldBase + k]

                        if oldIdx < newIdx then
                            shiftSlotsLeft oldIdx (newIdx - 1)
                        else
                            shiftSlotsRight newIdx (oldIdx - 1)

                        slotToKey[newIdx] <- movedKey
                        let newBase = newIdx * slotsPerItem

                        for k = 0 to slotsPerItem - 1 do
                            shadow[newBase + k] <- tempMoved[k]

                        minTouched <- min minTouched (min oldIdx newIdx)
                        maxTouched <- max maxTouched (max oldIdx newIdx)

                ei <- ei + 1

            if not ok then
                false
            else
                activeCount <- curCount

                if maxTouched >= minTouched && curCount > 0 then
                    let hi = min (curCount - 1) maxTouched

                    for s = max 0 minTouched to hi do
                        setSlotMapping slotToKey[s] s

                        if layerId <> 0uy then
                            rewritePickId shadow (s * slotsPerItem) (PickEncoding.encode layerId s)

                        markDirty s

                syncOrderedKeys delta.Keys
                applyUpserts curScale delta true
                previousKeyCount <- delta.Keys.Length
                flushIncremental ()
                true

    member _.ActiveCount = activeCount
    member _.LastUpdatedSlots = lastUpdatedSlots

    member _.TryResolvePick(pickId: uint32) : 'K voption =
        match PickEncoding.tryDecodeSlot layerId activeCount pickId with
        | ValueSome slot -> ValueSome slotToKey[slot]
        | ValueNone -> ValueNone

    interface IKeyedSinkSync<'K> with
        member _.ActiveCount = activeCount
        member _.LastUpdatedSlots = lastUpdatedSlots

        member _.TryResolvePick(pickId: uint32) =
            match PickEncoding.tryDecodeSlot layerId activeCount pickId with
            | ValueSome slot -> ValueSome slotToKey[slot]
            | ValueNone -> ValueNone

    member _.Sync(delta: ProjectionDelta<'K>) =
        let curScale = readScale ()

        if isNull (box curScale) then
            nullArg "scale"

        let scaleChanged = not (obj.ReferenceEquals (curScale, lastScale))

        if not initialized || delta.IsReset || scaleChanged then
            initialized <- true
            lastScale <- curScale
            rebuildFull delta.Keys curScale
        elif preserveOrder && delta.OrderChanged then
            if not (tryApplyPositional curScale delta) then
                rebuildFull delta.Keys curScale
        elif delta.Changes.Count > 0 then
            ensureCapacity (activeCount + delta.Changes.Count)

            if not preserveOrder then
                for kvp in delta.Changes do
                    if kvp.Value = KeyChange.Removed then
                        match tryFindSlot kvp.Key with
                        | ValueSome slot -> removeAtSlot slot
                        | ValueNone -> ()

            applyUpserts curScale delta false
            previousKeyCount <- delta.Keys.Length
            flushIncremental ()
        else
            previousKeyCount <- delta.Keys.Length
            lastUpdatedSlots <- 0

/// <summary>Incremental keyed <c>InstanceBatch</c> sink tracking slot-to-key mappings and retired <c>PickId</c>s across <c>ProjectionDelta</c> updates.</summary>
[<Sealed>]
type KeyedInstanceSink<'K when 'K: equality> internal (layerId: byte, batch: InstanceBatch, sync: IKeyedSinkSync<'K>) =
    /// <summary>Underlying GPU <c>InstanceBatch</c> kept synchronized with the source <c>Projection</c>.</summary>
    member _.Batch: InstanceBatch = batch
    /// <summary>Layer prefix byte encoded into the high 8 bits of each instance <c>PickId</c>.</summary>
    member _.LayerId: byte = layerId
    /// <summary>Number of currently live GPU instances in <c>Batch</c>.</summary>
    member _.ActiveCount: int = sync.ActiveCount
    /// <summary>Diagnostic count of GPU instance slots written on the latest reactive pass.</summary>
    member _.LastUpdatedSlots: int = sync.LastUpdatedSlots

    /// <summary>Resolves a GPU <c>PickId</c> to its active key, returning <c>ValueNone</c> if foreign, zero, or retired after removal/re-index.</summary>
    member _.TryResolvePick(pickId: uint32) : 'K voption =
        sync.TryResolvePick pickId

    interface IKeyedPickResolver<'K> with
        member _.LayerId = layerId
        member _.ActiveCount = sync.ActiveCount
        member _.ContainsPick(pickId: uint32) = (sync.TryResolvePick pickId).IsSome
        member _.TryResolvePick(pickId: uint32) = sync.TryResolvePick pickId

        member _.TryResolveBoxedKey(pickId: uint32) =
            match sync.TryResolvePick pickId with
            | ValueSome k -> ValueSome (box k)
            | ValueNone -> ValueNone

/// <summary>Incremental keyed <c>DiscBatch</c> sink tracking slot-to-key mappings and retired <c>PickId</c>s across <c>ProjectionDelta</c> updates.</summary>
[<Sealed>]
type KeyedDiscSink<'K when 'K: equality> internal (layerId: byte, batch: DiscBatch, sync: IKeyedSinkSync<'K>) =
    /// <summary>Underlying GPU <c>DiscBatch</c> kept synchronized with the source <c>Projection</c>.</summary>
    member _.Batch: DiscBatch = batch
    /// <summary>Layer prefix byte encoded into the high 8 bits of each disc <c>PickId</c>.</summary>
    member _.LayerId: byte = layerId
    /// <summary>Number of currently live GPU disc instances in <c>Batch</c>.</summary>
    member _.ActiveCount: int = sync.ActiveCount
    /// <summary>Diagnostic count of GPU disc slots written on the latest reactive pass.</summary>
    member _.LastUpdatedSlots: int = sync.LastUpdatedSlots

    /// <summary>Resolves a GPU <c>PickId</c> to its active key, returning <c>ValueNone</c> if foreign, zero, or retired after removal/re-index.</summary>
    member _.TryResolvePick(pickId: uint32) : 'K voption =
        sync.TryResolvePick pickId

    interface IKeyedPickResolver<'K> with
        member _.LayerId = layerId
        member _.ActiveCount = sync.ActiveCount
        member _.ContainsPick(pickId: uint32) = (sync.TryResolvePick pickId).IsSome
        member _.TryResolvePick(pickId: uint32) = sync.TryResolvePick pickId

        member _.TryResolveBoxedKey(pickId: uint32) =
            match sync.TryResolvePick pickId with
            | ValueSome k -> ValueSome (box k)
            | ValueNone -> ValueNone

/// <summary>Incremental keyed <c>LineBatch</c> sink synchronizing independent 3D segments across <c>ProjectionDelta</c> updates.</summary>
[<Sealed>]
type KeyedSegmentSink<'K when 'K: equality> internal (batch: LineBatch, sync: IKeyedSinkSync<'K>) =
    /// <summary>Underlying GPU <c>LineBatch</c> holding 2 vertices per active segment.</summary>
    member _.Batch: LineBatch = batch
    /// <summary>Number of currently live 3D line segments in <c>Batch</c>.</summary>
    member _.ActiveCount: int = sync.ActiveCount
    /// <summary>Diagnostic count of segment slots updated on the latest reactive pass.</summary>
    member _.LastUpdatedSlots: int = sync.LastUpdatedSlots

/// <summary>Incremental keyed <c>LineBatch</c> sink synchronizing variable-length gap-aware 3D polylines across <c>ProjectionDelta</c> updates.</summary>
[<Sealed>]
type KeyedPolylineSink<'K when 'K: equality> internal (batch: LineBatch, readActiveCount: unit -> int) =
    /// <summary>Underlying GPU <c>LineBatch</c> holding paired line-list vertices across all active polylines.</summary>
    member _.Batch: LineBatch = batch
    /// <summary>Number of currently tracked polyline keys in this sink.</summary>
    member _.ActiveCount: int = readActiveCount ()
    /// <summary>Number of currently active GPU line segments in <c>Batch</c>.</summary>
    member _.SegmentCount: int = batch.SegmentCount

/// <summary>Helpers resolving 3D GPU picking hits back to keyed marks, data coordinates, and axis back-wall hover spikes.</summary>
[<RequireQualifiedAccess>]
module Probe3D =
    let private resolveWith
        (scale: Scale3D)
        (layerId: byte)
        (tryResolve: uint32 -> 'K voption)
        (hit: PickHit)
        : PickedMark<'K> voption =
        if isNull (box scale) then
            nullArg (nameof scale)

        if hit.PickId = 0u then
            ValueNone
        else
            match tryResolve hit.PickId with
            | ValueSome key ->
                ValueSome
                    {
                        LayerId = layerId
                        Key = key
                        WorldPosition = hit.WorldPosition
                        DataPoint = Scale3D.invert scale hit.WorldPosition
                    }
            | ValueNone -> ValueNone

    /// <summary>Resolves a GPU <c>PickHit</c> against a keyed <c>KeyedInstanceSink</c>, returning <c>ValueNone</c> for unmatched or retired IDs.</summary>
    let resolveKeyed (scale: Scale3D) (sink: KeyedInstanceSink<'K>) (hit: PickHit) : PickedMark<'K> voption =
        if isNull (box sink) then
            nullArg (nameof sink)

        resolveWith scale sink.LayerId sink.TryResolvePick hit

    /// <summary>Resolves a GPU <c>PickHit</c> against a keyed <c>KeyedDiscSink</c>, returning <c>ValueNone</c> for unmatched or retired IDs.</summary>
    let resolveDisc (scale: Scale3D) (sink: KeyedDiscSink<'K>) (hit: PickHit) : PickedMark<'K> voption =
        if isNull (box sink) then
            nullArg (nameof sink)

        resolveWith scale sink.LayerId sink.TryResolvePick hit

    /// <summary>Inverts a GPU <c>PickHit.WorldPosition</c> through <c>scale</c> back into data coordinates.</summary>
    let invertHit (scale: Scale3D) (hit: PickHit) : Point3 =
        if isNull (box scale) then
            nullArg (nameof scale)

        Scale3D.invert scale hit.WorldPosition

    /// <summary>
    /// Emits 3 orthogonal hairline drop-segments (6 <c>LineVertex3D</c> endpoints) from <c>worldPos</c> onto <c>Axis3D.backWallPlanes axisFrame</c>,
    /// setting <c>ignoreSectionPlane = true</c> (<c>Pad = 1.0f</c>) so hover spikes remain unclipped under active <c>SectionPlane</c> cuts.
    /// </summary>
    let hoverSpikes (scale: Scale3D) (axisFrame: AxisFrame3D) (color: RgbaColor) (worldPos: Vector3) : ReadOnlyMemory<LineVertex3D> =
        if isNull (box scale) then
            nullArg (nameof scale)

        if isNull (box axisFrame) then
            nullArg (nameof axisFrame)

        if not (MarksKernel.isFiniteColor color) then
            invalidArg (nameof color) "Hover spike color channels must be finite."

        Check3D.vector3 (nameof worldPos) worldPos
        let struct (bx, fy, bz) = Axis3D.backWallPlanes axisFrame
        let colV4 = color.ToVector4 ()

        let vertices =
            [|
                LineVertex3D (worldPos, colV4, true)
                LineVertex3D (Vector3 (bx, worldPos.Y, worldPos.Z), colV4, true)
                LineVertex3D (worldPos, colV4, true)
                LineVertex3D (Vector3 (worldPos.X, fy, worldPos.Z), colV4, true)
                LineVertex3D (worldPos, colV4, true)
                LineVertex3D (Vector3 (worldPos.X, worldPos.Y, bz), colV4, true)
            |]

        ReadOnlyMemory<LineVertex3D>(vertices)

/// <summary>
/// Single-flight hover-pick coalescer and epoch fence preventing overlapping GPU readbacks
/// and rejecting stale pick completions after scene or pointer-state transitions.
/// </summary>
[<Sealed>]
type HoverPickCoalescer() =
    let mutable currentEpoch = 0
    let mutable inFlightEpoch: int voption = ValueNone
    let mutable pendingClientXY: struct (float * float) voption = ValueNone
    let mutable framePending: struct (float * float) voption = ValueNone

    /// <summary>Current epoch counter incremented whenever in-flight picks become stale.</summary>
    member _.CurrentEpoch = currentEpoch

    /// <summary>Epoch of the currently active single-flight hover pick, or <c>ValueNone</c> when idle.</summary>
    member _.InFlightEpoch = inFlightEpoch

    /// <summary>Latest pointer coordinates queued while an async hover pick is in flight.</summary>
    member _.PendingClientXY = pendingClientXY

    /// <summary>True when a synchronous end-of-frame hover pick is queued via <c>QueueFrameHover</c>.</summary>
    member _.HasPendingFrameHover = framePending.IsSome

    /// <summary>
    /// Requests a single-flight hover pick at <c>(clientX, clientY)</c>,
    /// returning <c>ValueSome CurrentEpoch</c> when idle or <c>ValueNone</c> when coalesced behind an active pick.
    /// </summary>
    member _.RequestHover(clientX: float, clientY: float) : int voption =
        match inFlightEpoch with
        | ValueNone ->
            let ep = currentEpoch
            inFlightEpoch <- ValueSome ep
            pendingClientXY <- ValueNone
            ValueSome ep
        | ValueSome _ ->
            pendingClientXY <- ValueSome struct (clientX, clientY)
            ValueNone

    /// <summary>Advances <c>CurrentEpoch</c> and clears any stale pending hover coordinates.</summary>
    member _.AdvanceEpoch() : unit =
        currentEpoch <- currentEpoch + 1
        pendingClientXY <- ValueNone
        framePending <- ValueNone

    /// <summary>
    /// Completes an in-flight pick dispatched at <c>dispatchEpoch</c>, returning <c>(isCurrent, followup)</c>
    /// where <c>isCurrent</c> is true only for the active epoch and <c>followup</c> carries any queued coordinates.
    /// </summary>
    member _.CompletePick(dispatchEpoch: int) : struct (bool * struct (float * float * int) voption) =
        let isCurrent = dispatchEpoch = currentEpoch

        match pendingClientXY with
        | ValueSome struct (nx, ny) ->
            pendingClientXY <- ValueNone
            let nextEp = currentEpoch
            inFlightEpoch <- ValueSome nextEp
            struct (isCurrent, ValueSome struct (nx, ny, nextEp))
        | ValueNone ->
            inFlightEpoch <- ValueNone
            struct (isCurrent, ValueNone)

    /// <summary>Queues pointer coordinates for synchronous once-per-frame hover picking.</summary>
    member _.QueueFrameHover(clientX: float, clientY: float) : unit =
        framePending <- ValueSome struct (clientX, clientY)

    /// <summary>Consumes the latest queued frame hover coordinates together with <c>CurrentEpoch</c>, clearing the frame queue.</summary>
    member _.TakeFrameHover() : struct (float * float * int) voption =
        match framePending with
        | ValueSome struct (x, y) ->
            framePending <- ValueNone
            ValueSome struct (x, y, currentEpoch)
        | ValueNone -> ValueNone

[<NoEquality; NoComparison>]
type private RegisteredSinkEntry =
    {
        Resolver: IPickResolver
        TryDescribe: Scale3D -> PickHit -> string voption
        DispatchHover: Scale3D -> PickHit -> bool
        DispatchClick: Scale3D -> PickHit -> bool
    }

[<NoEquality; NoComparison>]
type private StaticPickEntry =
    {
        Label: string option
        OnHover: (PickHit -> unit) option
        OnClick: (PickHit -> unit) option
    }

/// <summary>
/// Centralized layer allocator (<c>1uy .. 255uy</c>) and heterogeneous GPU pick registry supporting owner-scoped
/// cleanup, typed and boxed pick resolution, hit description formatting, and hover/click callback dispatch.
/// </summary>
[<Sealed>]
type PickRegistry3D() =
    let usedLayers = Array.init 256 (fun i -> i = 0)
    let layerGen = Array.zeroCreate<int> 256
    let entryGen = Array.zeroCreate<int> 256
    let entries = Array.zeroCreate<RegisteredSinkEntry voption> 256
    let staticPicks = Dictionary<uint32, StaticPickEntry>()
    let staticGen = Dictionary<uint32, int>()
    let mutable activeLayerCount = 0

    let markLayerUsed (layerId: byte) : int =
        let idx = int layerId

        if not usedLayers[idx] then
            usedLayers[idx] <- true
            activeLayerCount <- activeLayerCount + 1

        let nextGen = layerGen[idx] + 1
        layerGen[idx] <- nextGen
        nextGen

    let clearSinkEntry (idx: int) =
        entryGen[idx] <- entryGen[idx] + 1
        entries[idx] <- ValueNone

    let releaseLayerCore (layerId: byte) =
        let idx = int layerId
        layerGen[idx] <- layerGen[idx] + 1

        if usedLayers[idx] then
            usedLayers[idx] <- false
            activeLayerCount <- activeLayerCount - 1

        clearSinkEntry idx

    let releaseLayerIfGen (layerId: byte) (expectedGen: int) =
        let idx = int layerId

        if layerGen[idx] = expectedGen then
            releaseLayerCore layerId

    let unregisterSinkIfGen (layerId: byte) (expectedEntryGen: int) (releaseLayerGen: int voption) =
        let idx = int layerId

        if entryGen[idx] = expectedEntryGen then
            clearSinkEntry idx

        match releaseLayerGen with
        | ValueSome lGen -> releaseLayerIfGen layerId lGen
        | ValueNone -> ()

    let registerResolverCore
        (resolver: IPickResolver)
        (tryDescribe: Scale3D -> PickHit -> string voption)
        (dispatchHover: Scale3D -> PickHit -> bool)
        (dispatchClick: Scale3D -> PickHit -> bool)
        =
        if isNull (box resolver) then
            nullArg (nameof resolver)

        let layerId = resolver.LayerId
        PickEncoding.validateLayerId layerId
        let idx = int layerId

        match entries[idx] with
        | ValueSome existing when not (Object.ReferenceEquals (existing.Resolver, resolver)) ->
            raise (InvalidOperationException $"Pick layer {layerId} already has an active registered sink.")
        | _ -> ()

        let layerToken =
            if not usedLayers[idx] then
                ValueSome (markLayerUsed layerId)
            else
                ValueNone

        let nextEntryGen = entryGen[idx] + 1
        entryGen[idx] <- nextEntryGen

        entries[idx] <-
            ValueSome
                {
                    Resolver = resolver
                    TryDescribe = tryDescribe
                    DispatchHover = dispatchHover
                    DispatchClick = dispatchClick
                }

        OwnerCleanup.tryOnCleanup (fun () -> unregisterSinkIfGen layerId nextEntryGen layerToken)

    let tryActiveLayerEntry (pickId: uint32) : RegisteredSinkEntry voption =
        if pickId = 0u then
            ValueNone
        else
            let layerIdx = int (byte (pickId >>> 24))

            if layerIdx <= 0 || layerIdx >= entries.Length then
                ValueNone
            else
                match entries[layerIdx] with
                | ValueSome entry when entry.Resolver.ContainsPick pickId -> ValueSome entry
                | _ -> ValueNone

    let tryStaticEntry (pickId: uint32) : StaticPickEntry voption =
        if pickId = 0u then
            ValueNone
        else
            match staticPicks.TryGetValue pickId with
            | true, entry -> ValueSome entry
            | _ -> ValueNone

    let dispatchPick
        (scale: Scale3D)
        (hit: PickHit voption)
        (dispatchEntry: RegisteredSinkEntry -> Scale3D -> PickHit -> bool)
        (getStaticHandler: StaticPickEntry -> (PickHit -> unit) option)
        : unit =
        if isNull (box scale) then
            nullArg (nameof scale)

        match hit with
        | ValueSome h when h.PickId <> 0u ->
            match tryActiveLayerEntry h.PickId with
            | ValueSome entry -> dispatchEntry entry scale h |> ignore
            | ValueNone ->
                match tryStaticEntry h.PickId with
                | ValueSome st -> getStaticHandler st |> Option.iter (fun cb -> cb h)
                | ValueNone -> ()
        | _ -> ()

    /// <summary>Count of currently reserved pick layers in <c>[1uy .. 255uy]</c>.</summary>
    member _.ActiveLayerCount: int = activeLayerCount

    /// <summary>True when <c>layerId</c> is currently allocated or is the reserved background layer <c>0uy</c>.</summary>
    member _.IsLayerInUse(layerId: byte) : bool =
        usedLayers[int layerId]

    /// <summary>
    /// Allocates the lowest unused layer in <c>[1uy .. 255uy]</c>, or reserves <c>preferredLayer</c> when supplied,
    /// registering an owner-scope cleanup callback when an active Ranvier owner scope exists.
    /// </summary>
    member _.AllocateLayer(?preferredLayer: byte) : byte =
        match preferredLayer with
        | Some layerId ->
            PickEncoding.validateLayerId layerId
            let idx = int layerId

            if usedLayers[idx] then
                raise (InvalidOperationException $"Pick layer {layerId} is already allocated.")

            let token = markLayerUsed layerId
            OwnerCleanup.tryOnCleanup (fun () -> releaseLayerIfGen layerId token)
            layerId
        | None ->
            let mutable allocated = 0
            let mutable idx = 1

            while allocated = 0 && idx <= 255 do
                if not usedLayers[idx] then
                    allocated <- idx
                else
                    idx <- idx + 1

            if allocated = 0 then
                raise (InvalidOperationException "All 255 GPU pick layers are currently allocated.")

            let layerId = byte allocated
            let token = markLayerUsed layerId
            OwnerCleanup.tryOnCleanup (fun () -> releaseLayerIfGen layerId token)
            layerId

    /// <summary>Releases <c>layerId</c> and unregisters any sink attached to it.</summary>
    member _.ReleaseLayer(layerId: byte) : unit =
        PickEncoding.validateLayerId layerId
        releaseLayerCore layerId

    /// <summary>
    /// Registers a strongly typed keyed GPU sink and optional label formatter and hover/click callbacks under its <c>LayerId</c>,
    /// unregistering cleanly when the enclosing Ranvier owner scope disposes.
    /// </summary>
    member _.RegisterSink<'K when 'K: equality>
        (
            sink: IKeyedPickResolver<'K>,
            ?describe: PickedMark<'K> -> string,
            ?onHover: PickedMark<'K> -> unit,
            ?onClick: PickedMark<'K> -> unit
        ) : unit =
        if isNull (box sink) then
            nullArg (nameof sink)

        let layerId = sink.LayerId

        let makeMark (scale: Scale3D) (hit: PickHit) : PickedMark<'K> voption =
            match sink.TryResolvePick hit.PickId with
            | ValueSome key ->
                ValueSome
                    {
                        LayerId = layerId
                        Key = key
                        WorldPosition = hit.WorldPosition
                        DataPoint = Scale3D.invert scale hit.WorldPosition
                    }
            | ValueNone -> ValueNone

        let tryDescribe (scale: Scale3D) (hit: PickHit) : string voption =
            match describe with
            | None -> ValueNone
            | Some fmt ->
                match makeMark scale hit with
                | ValueSome mark -> ValueSome (fmt mark)
                | ValueNone -> ValueNone

        let dispatchHover (scale: Scale3D) (hit: PickHit) : bool =
            match makeMark scale hit with
            | ValueSome mark ->
                onHover |> Option.iter (fun cb -> cb mark)
                true
            | ValueNone -> false

        let dispatchClick (scale: Scale3D) (hit: PickHit) : bool =
            match makeMark scale hit with
            | ValueSome mark ->
                onClick |> Option.iter (fun cb -> cb mark)
                true
            | ValueNone -> false

        registerResolverCore (sink :> IPickResolver) tryDescribe dispatchHover dispatchClick

    /// <summary>
    /// Registers a non-generic <c>IPickResolver</c> and optional boxed handlers under its <c>LayerId</c>,
    /// unregistering cleanly when the enclosing Ranvier owner scope disposes.
    /// </summary>
    member _.RegisterResolver
        (
            resolver: IPickResolver,
            ?describe: byte * obj * Vector3 * Point3 -> string,
            ?onHover: byte * obj * Vector3 * Point3 -> unit,
            ?onClick: byte * obj * Vector3 * Point3 -> unit
        ) : unit =
        if isNull (box resolver) then
            nullArg (nameof resolver)

        let layerId = resolver.LayerId

        let makeBoxed (scale: Scale3D) (hit: PickHit) =
            match resolver.TryResolveBoxedKey hit.PickId with
            | ValueSome k -> ValueSome (layerId, k, hit.WorldPosition, Scale3D.invert scale hit.WorldPosition)
            | ValueNone -> ValueNone

        let tryDescribe (scale: Scale3D) (hit: PickHit) : string voption =
            match describe with
            | None -> ValueNone
            | Some fmt ->
                match makeBoxed scale hit with
                | ValueSome args -> ValueSome (fmt args)
                | ValueNone -> ValueNone

        let dispatchHover (scale: Scale3D) (hit: PickHit) : bool =
            match makeBoxed scale hit with
            | ValueSome args ->
                onHover |> Option.iter (fun cb -> cb args)
                true
            | ValueNone -> false

        let dispatchClick (scale: Scale3D) (hit: PickHit) : bool =
            match makeBoxed scale hit with
            | ValueSome args ->
                onClick |> Option.iter (fun cb -> cb args)
                true
            | ValueNone -> false

        registerResolverCore resolver tryDescribe dispatchHover dispatchClick

    /// <summary>Unregisters the sink bound to <c>layerId</c> without releasing an explicit layer reservation.</summary>
    member _.UnregisterSink(layerId: byte) : unit =
        PickEncoding.validateLayerId layerId
        clearSinkEntry (int layerId)

    /// <summary>
    /// Registers a static single-batch or surface <c>PickId</c> (such as <c>layerId = 0uy</c> or a custom non-zero <c>PickId</c>)
    /// with optional label and hover/click handlers, cleaning up on Ranvier owner disposal.
    /// Rejects duplicate registrations for an already active <c>pickId</c> with <c>InvalidOperationException</c>.
    /// </summary>
    member this.RegisterStaticPick(pickId: uint32, ?label: string, ?onHover: PickHit -> unit, ?onClick: PickHit -> unit) : unit =
        if pickId = 0u then
            raise (ArgumentOutOfRangeException (nameof pickId, "Static pickId must be non-zero."))

        if staticPicks.ContainsKey pickId then
            raise (InvalidOperationException $"Static PickId {pickId} is already registered.")

        let nextGen =
            match staticGen.TryGetValue pickId with
            | true, g -> g + 1
            | _ -> 1

        staticGen[pickId] <- nextGen

        staticPicks[pickId] <-
            {
                Label = label
                OnHover = onHover
                OnClick = onClick
            }

        OwnerCleanup.tryOnCleanup (fun () ->
            match staticGen.TryGetValue pickId with
            | true, g when g = nextGen -> this.UnregisterStaticPick pickId
            | _ -> ())

    /// <summary>Removes a static <c>PickId</c> registration from the registry.</summary>
    member _.UnregisterStaticPick(pickId: uint32) : unit =
        if pickId <> 0u && staticPicks.Remove pickId then
            let nextGen =
                match staticGen.TryGetValue pickId with
                | true, g -> g + 1
                | _ -> 1

            staticGen[pickId] <- nextGen

    /// <summary>Resolves <c>hit</c> to a strongly typed <c>PickedMark</c> when its layer owns an active matching sink.</summary>
    member _.TryResolveKeyed<'K when 'K: equality>(scale: Scale3D, hit: PickHit) : PickedMark<'K> voption =
        if isNull (box scale) then
            nullArg (nameof scale)

        match tryActiveLayerEntry hit.PickId with
        | ValueNone -> ValueNone
        | ValueSome entry ->
            let layerId = entry.Resolver.LayerId
#if !FABLE_COMPILER
            match entry.Resolver with
            | :? IKeyedPickResolver<'K> as keyed ->
                match keyed.TryResolvePick hit.PickId with
                | ValueSome k ->
                    ValueSome
                        {
                            LayerId = layerId
                            Key = k
                            WorldPosition = hit.WorldPosition
                            DataPoint = Scale3D.invert scale hit.WorldPosition
                        }
                | ValueNone -> ValueNone
            | _ ->
                match entry.Resolver.TryResolveBoxedKey hit.PickId with
                | ValueSome (:? 'K as k) ->
                    ValueSome
                        {
                            LayerId = layerId
                            Key = k
                            WorldPosition = hit.WorldPosition
                            DataPoint = Scale3D.invert scale hit.WorldPosition
                        }
                | _ -> ValueNone
#else
            match entry.Resolver.TryResolveBoxedKey hit.PickId with
            | ValueSome boxed ->
                ValueSome
                    {
                        LayerId = layerId
                        Key = unbox<'K> boxed
                        WorldPosition = hit.WorldPosition
                        DataPoint = Scale3D.invert scale hit.WorldPosition
                    }
            | ValueNone -> ValueNone
#endif

    /// <summary>Resolves <c>hit</c> to <c>struct (layerId, boxedKey, worldPosition, dataPoint)</c> across any registered keyed sink.</summary>
    member _.TryResolveBoxed(scale: Scale3D, hit: PickHit) : struct (byte * obj * Vector3 * Point3) voption =
        if isNull (box scale) then
            nullArg (nameof scale)

        match tryActiveLayerEntry hit.PickId with
        | ValueNone -> ValueNone
        | ValueSome entry ->
            match entry.Resolver.TryResolveBoxedKey hit.PickId with
            | ValueSome boxed -> ValueSome struct (entry.Resolver.LayerId, boxed, hit.WorldPosition, Scale3D.invert scale hit.WorldPosition)
            | ValueNone -> ValueNone

    /// <summary>Formats a human-readable hit description via the registered layer formatter or static label.</summary>
    member _.DescribeHit(scale: Scale3D, hit: PickHit) : string voption =
        if isNull (box scale) then
            nullArg (nameof scale)

        if hit.PickId = 0u then
            ValueNone
        else
            match tryActiveLayerEntry hit.PickId with
            | ValueSome entry -> entry.TryDescribe scale hit
            | ValueNone ->
                match tryStaticEntry hit.PickId with
                | ValueSome st ->
                    match st.Label with
                    | Some text -> ValueSome text
                    | None -> ValueNone
                | ValueNone -> ValueNone

    /// <summary>Dispatches a hover <c>PickHit</c> to the registered layer sink or static pick callback.</summary>
    member _.DispatchHover(scale: Scale3D, hit: PickHit voption) : unit =
        dispatchPick scale hit (fun entry s h -> entry.DispatchHover s h) (fun st -> st.OnHover)

    /// <summary>Dispatches a click <c>PickHit</c> to the registered layer sink or static pick callback.</summary>
    member _.DispatchClick(scale: Scale3D, hit: PickHit voption) : unit =
        dispatchPick scale hit (fun entry s h -> entry.DispatchClick s h) (fun st -> st.OnClick)
