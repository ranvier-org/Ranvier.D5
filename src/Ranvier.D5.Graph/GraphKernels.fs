namespace Ranvier.D5.Graph

open System
open System.Collections.Generic
open System.Runtime.CompilerServices
#if !FABLE_COMPILER
open System.Runtime.InteropServices
open System.Runtime.Intrinsics
#endif
open Ranvier.D5

/// <summary>SIMD-accelerated contiguous array kernels on .NET 10 with exact scalar fallbacks under Fable.</summary>
module internal SimdMath =
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline check (token: System.Threading.CancellationToken) (i: int) =
        if (i &&& 63) = 0 then token.ThrowIfCancellationRequested()

    let dot (a: float[]) (b: float[]) (length: int) : float =
#if FABLE_COMPILER
        let mutable sum = 0.
        for i = 0 to length - 1 do
            sum <- sum + a[i] * b[i]
        sum
#else
        if length <= 0 then 0.
        else
            let ra = &MemoryMarshal.GetArrayDataReference(a)
            let rb = &MemoryMarshal.GetArrayDataReference(b)
            let mutable i = 0u
            let ulen = uint32 length
            let mutable sum = 0.
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let mutable acc = Vector512<float>.Zero
                while i + step <= ulen do
                    let va = Vector512.LoadUnsafe(&ra, unativeint i)
                    let vb = Vector512.LoadUnsafe(&rb, unativeint i)
                    acc <- acc + va * vb
                    i <- i + step
                sum <- Vector512.Sum(acc)
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let mutable acc = Vector256<float>.Zero
                while i + step <= ulen do
                    let va = Vector256.LoadUnsafe(&ra, unativeint i)
                    let vb = Vector256.LoadUnsafe(&rb, unativeint i)
                    acc <- acc + va * vb
                    i <- i + step
                sum <- Vector256.Sum(acc)
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let mutable acc = Vector128<float>.Zero
                while i + step <= ulen do
                    let va = Vector128.LoadUnsafe(&ra, unativeint i)
                    let vb = Vector128.LoadUnsafe(&rb, unativeint i)
                    acc <- acc + va * vb
                    i <- i + step
                sum <- Vector128.Sum(acc)
            let mutable idx = int i
            while idx < length do
                sum <- sum + a[idx] * b[idx]
                idx <- idx + 1
            sum
#endif

    let sumSquares (a: float[]) (length: int) : float = dot a a length

    let axpy (alpha: float) (x: float[]) (y: float[]) (length: int) : unit =
#if FABLE_COMPILER
        for i = 0 to length - 1 do
            y[i] <- y[i] + alpha * x[i]
#else
        if length > 0 && alpha <> 0. then
            let rx = &MemoryMarshal.GetArrayDataReference(x)
            let ry = &MemoryMarshal.GetArrayDataReference(y)
            let mutable i = 0u
            let ulen = uint32 length
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let va = Vector512.Create(alpha)
                while i + step <= ulen do
                    let vx = Vector512.LoadUnsafe(&rx, unativeint i)
                    let vy = Vector512.LoadUnsafe(&ry, unativeint i)
                    (vy + va * vx).StoreUnsafe(&ry, unativeint i)
                    i <- i + step
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let va = Vector256.Create(alpha)
                while i + step <= ulen do
                    let vx = Vector256.LoadUnsafe(&rx, unativeint i)
                    let vy = Vector256.LoadUnsafe(&ry, unativeint i)
                    (vy + va * vx).StoreUnsafe(&ry, unativeint i)
                    i <- i + step
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let va = Vector128.Create(alpha)
                while i + step <= ulen do
                    let vx = Vector128.LoadUnsafe(&rx, unativeint i)
                    let vy = Vector128.LoadUnsafe(&ry, unativeint i)
                    (vy + va * vx).StoreUnsafe(&ry, unativeint i)
                    i <- i + step
            let mutable idx = int i
            while idx < length do
                y[idx] <- y[idx] + alpha * x[idx]
                idx <- idx + 1
#endif

    let scaleInPlace (alpha: float) (x: float[]) (length: int) : unit =
#if FABLE_COMPILER
        for i = 0 to length - 1 do
            x[i] <- x[i] * alpha
#else
        if length > 0 then
            let rx = &MemoryMarshal.GetArrayDataReference(x)
            let mutable i = 0u
            let ulen = uint32 length
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let va = Vector512.Create(alpha)
                while i + step <= ulen do
                    (Vector512.LoadUnsafe(&rx, unativeint i) * va).StoreUnsafe(&rx, unativeint i)
                    i <- i + step
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let va = Vector256.Create(alpha)
                while i + step <= ulen do
                    (Vector256.LoadUnsafe(&rx, unativeint i) * va).StoreUnsafe(&rx, unativeint i)
                    i <- i + step
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let va = Vector128.Create(alpha)
                while i + step <= ulen do
                    (Vector128.LoadUnsafe(&rx, unativeint i) * va).StoreUnsafe(&rx, unativeint i)
                    i <- i + step
            let mutable idx = int i
            while idx < length do
                x[idx] <- x[idx] * alpha
                idx <- idx + 1
#endif

    let zeroMeanInPlace (x: float[]) (length: int) : unit =
#if FABLE_COMPILER
        if length > 0 then
            let mutable sum = 0.
            for i = 0 to length - 1 do sum <- sum + x[i]
            let mean = sum / float length
            for i = 0 to length - 1 do x[i] <- x[i] - mean
#else
        if length > 0 then
            let rx = &MemoryMarshal.GetArrayDataReference(x)
            let ulen = uint32 length
            let mutable i = 0u
            let mutable sum = 0.
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let mutable acc = Vector512<float>.Zero
                while i + step <= ulen do
                    acc <- acc + Vector512.LoadUnsafe(&rx, unativeint i)
                    i <- i + step
                sum <- Vector512.Sum(acc)
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let mutable acc = Vector256<float>.Zero
                while i + step <= ulen do
                    acc <- acc + Vector256.LoadUnsafe(&rx, unativeint i)
                    i <- i + step
                sum <- Vector256.Sum(acc)
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let mutable acc = Vector128<float>.Zero
                while i + step <= ulen do
                    acc <- acc + Vector128.LoadUnsafe(&rx, unativeint i)
                    i <- i + step
                sum <- Vector128.Sum(acc)
            let mutable idx = int i
            while idx < length do
                sum <- sum + x[idx]
                idx <- idx + 1
            let mean = sum / float length
            let mutable j = 0u
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let vm = Vector512.Create(mean)
                while j + step <= ulen do
                    (Vector512.LoadUnsafe(&rx, unativeint j) - vm).StoreUnsafe(&rx, unativeint j)
                    j <- j + step
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let vm = Vector256.Create(mean)
                while j + step <= ulen do
                    (Vector256.LoadUnsafe(&rx, unativeint j) - vm).StoreUnsafe(&rx, unativeint j)
                    j <- j + step
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let vm = Vector128.Create(mean)
                while j + step <= ulen do
                    (Vector128.LoadUnsafe(&rx, unativeint j) - vm).StoreUnsafe(&rx, unativeint j)
                    j <- j + step
            let mutable jdx = int j
            while jdx < length do
                x[jdx] <- x[jdx] - mean
                jdx <- jdx + 1
#endif

    let accumRowAndSum (r: float[]) (rowSum: float[]) (length: int) : float =
#if FABLE_COMPILER
        let mutable sum = 0.
        for i = 0 to length - 1 do
            let v = r[i]
            sum <- sum + v
            rowSum[i] <- rowSum[i] + v
        sum
#else
        if length <= 0 then 0.
        else
            let rr = &MemoryMarshal.GetArrayDataReference(r)
            let rs = &MemoryMarshal.GetArrayDataReference(rowSum)
            let ulen = uint32 length
            let mutable i = 0u
            let mutable sum = 0.
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let mutable acc = Vector512<float>.Zero
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector512.LoadUnsafe(&rr, off)
                    let vs = Vector512.LoadUnsafe(&rs, off)
                    (vs + vr).StoreUnsafe(&rs, off)
                    acc <- acc + vr
                    i <- i + step
                sum <- Vector512.Sum(acc)
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let mutable acc = Vector256<float>.Zero
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector256.LoadUnsafe(&rr, off)
                    let vs = Vector256.LoadUnsafe(&rs, off)
                    (vs + vr).StoreUnsafe(&rs, off)
                    acc <- acc + vr
                    i <- i + step
                sum <- Vector256.Sum(acc)
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let mutable acc = Vector128<float>.Zero
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector128.LoadUnsafe(&rr, off)
                    let vs = Vector128.LoadUnsafe(&rs, off)
                    (vs + vr).StoreUnsafe(&rs, off)
                    acc <- acc + vr
                    i <- i + step
                sum <- Vector128.Sum(acc)
            let mutable idx = int i
            while idx < length do
                let v = r[idx]
                sum <- sum + v
                rowSum[idx] <- rowSum[idx] + v
                idx <- idx + 1
            sum
#endif

    let doubleCenterRowInPlace (r: float[]) (rowMean: float[]) (offset: float) (length: int) : unit =
#if FABLE_COMPILER
        for i = 0 to length - 1 do
            r[i] <- -0.5 * (r[i] - rowMean[i] + offset)
#else
        if length > 0 then
            let rr = &MemoryMarshal.GetArrayDataReference(r)
            let rm = &MemoryMarshal.GetArrayDataReference(rowMean)
            let ulen = uint32 length
            let mutable i = 0u
            if Vector512.IsHardwareAccelerated && Vector512<float>.IsSupported then
                let step = uint32 Vector512<float>.Count
                let vOff = Vector512.Create(offset)
                let vScale = Vector512.Create(-0.5)
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector512.LoadUnsafe(&rr, off)
                    let vrm = Vector512.LoadUnsafe(&rm, off)
                    ((vr - vrm + vOff) * vScale).StoreUnsafe(&rr, off)
                    i <- i + step
            elif Vector256.IsHardwareAccelerated && Vector256<float>.IsSupported then
                let step = uint32 Vector256<float>.Count
                let vOff = Vector256.Create(offset)
                let vScale = Vector256.Create(-0.5)
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector256.LoadUnsafe(&rr, off)
                    let vrm = Vector256.LoadUnsafe(&rm, off)
                    ((vr - vrm + vOff) * vScale).StoreUnsafe(&rr, off)
                    i <- i + step
            elif Vector128.IsHardwareAccelerated && Vector128<float>.IsSupported then
                let step = uint32 Vector128<float>.Count
                let vOff = Vector128.Create(offset)
                let vScale = Vector128.Create(-0.5)
                while i + step <= ulen do
                    let off = unativeint i
                    let vr = Vector128.LoadUnsafe(&rr, off)
                    let vrm = Vector128.LoadUnsafe(&rm, off)
                    ((vr - vrm + vOff) * vScale).StoreUnsafe(&rr, off)
                    i <- i + step
            let mutable idx = int i
            while idx < length do
                r[idx] <- -0.5 * (r[idx] - rowMean[idx] + offset)
                idx <- idx + 1
#endif

/// <summary>Compressed Sparse Row (CSR) directed and symmetric graph representation over dense 0..N-1 indices.</summary>
type internal CsrGraph =
    { NodeCount: int
      EdgeCount: int
      Src: int[]
      Dst: int[]
      Weight: float[]
      MinLen: int[]
      OutOffsets: int[]
      OutEdges: int[]
      InOffsets: int[]
      InEdges: int[]
      UndirOffsets: int[]
      UndirTargets: int[]
      UndirWeights: float[] }

/// <summary>Coarsened graph level for O(V log V + E) multilevel force layouts.</summary>
type internal CoarseLevel =
    { NodeCount: int
      EdgeSrc: int[]
      EdgeDst: int[]
      EdgeWeight: float[]
      FineToCoarse: int[]
      Mass: float[]
      Radius: float[] }

[<Struct>]
type internal FlatQuadNode2D =
    val MinX: float
    val MinY: float
    val MaxX: float
    val MaxY: float
    val Cx: float
    val Cy: float
    val Mass: float
    val ItemStart: int
    val ItemCount: int
    val FirstChild: int
    val ChildCount: int
    new(minX, minY, maxX, maxY, cx, cy, mass, itemStart, itemCount, firstChild, childCount) =
        { MinX = minX; MinY = minY; MaxX = maxX; MaxY = maxY
          Cx = cx; Cy = cy; Mass = mass
          ItemStart = itemStart; ItemCount = itemCount
          FirstChild = firstChild; ChildCount = childCount }

type internal BhQuadWorkspace2D =
    { mutable Nodes: FlatQuadNode2D[]
      mutable NodeCount: int
      Perm: int[]
      Scratch: int[]
      Stack: int[] }

module internal BhQuadtree2D =
    let inline private interp a b t =
        if (a >= 0.) = (b >= 0.) then a + (b - a) * t else a * (1. - t) + b * t

    let create (capacity: int) : BhQuadWorkspace2D =
        let cap = max 16 capacity
        { Nodes = Array.zeroCreate<FlatQuadNode2D> (max 32 (cap / 2 + 16))
          NodeCount = 0
          Perm = Array.zeroCreate<int> cap
          Scratch = Array.zeroCreate<int> cap
          Stack = Array.zeroCreate<int> 384 }

    // Verified by Rocq: quadtree_leaf_count_conservation & flat_cell_children_contiguous_slice_exact
    let rebuildInPlace
        (ws: BhQuadWorkspace2D)
        (token: System.Threading.CancellationToken)
        (xs: float[])
        (ys: float[])
        (masses: float[])
        (count: int)
        : unit =
        if count <= 0 then
            ws.NodeCount <- 0
        else
            let perm = ws.Perm
            let scratch = ws.Scratch
            for i = 0 to count - 1 do perm[i] <- i
            ws.NodeCount <- 1

            let rec fillSlot (slot: int) (depth: int) (offset: int) (len: int) =
                SimdMath.check token slot
                let i0 = perm[offset]
                let mutable x0, y0 = xs[i0], ys[i0]
                let mutable x1, y1 = x0, y0
                let mutable total, cx, cy = 0., 0., 0.
                for k = 0 to len - 1 do
                    let idx = perm[offset + k]
                    let px, py = xs[idx], ys[idx]
                    let pm = masses[idx]
                    if px < x0 then x0 <- px
                    if py < y0 then y0 <- py
                    if px > x1 then x1 <- px
                    if py > y1 then y1 <- py
                    if pm > 0. then
                        let next = total + pm
                        let t = pm / next
                        cx <- interp cx px t
                        cy <- interp cy py t
                        total <- next

                let mx, my = interp x0 x1 0.5, interp y0 y1 0.5
                let sx, sy = (mx > x0 && mx < x1), (my > y0 && my < y1)
                let fcx, fcy = if total = 0. then mx, my else cx, cy

                if len <= 8 || depth >= 64 || not (sx || sy) then
                    ws.Nodes[slot] <- FlatQuadNode2D(x0, y0, x1, y1, fcx, fcy, total, offset, len, -1, 0)
                else
                    let mutable c0, c1, c2, c3 = 0, 0, 0, 0
                    for k = 0 to len - 1 do
                        let idx = perm[offset + k]
                        let q = (if sx && xs[idx] >= mx then 1 else 0) + (if sy && ys[idx] >= my then 2 else 0)
                        match q with
                        | 0 -> c0 <- c0 + 1
                        | 1 -> c1 <- c1 + 1
                        | 2 -> c2 <- c2 + 1
                        | _ -> c3 <- c3 + 1

                    let childCount =
                        (if c0 > 0 then 1 else 0) + (if c1 > 0 then 1 else 0) +
                        (if c2 > 0 then 1 else 0) + (if c3 > 0 then 1 else 0)

                    if childCount <= 1 then
                        ws.Nodes[slot] <- FlatQuadNode2D(x0, y0, x1, y1, fcx, fcy, total, offset, len, -1, 0)
                    else
                        let o0 = 0
                        let o1 = c0
                        let o2 = o1 + c1
                        let o3 = o2 + c2
                        let mutable w0, w1, w2, w3 = o0, o1, o2, o3
                        for k = 0 to len - 1 do
                            let idx = perm[offset + k]
                            let q = (if sx && xs[idx] >= mx then 1 else 0) + (if sy && ys[idx] >= my then 2 else 0)
                            match q with
                            | 0 -> scratch[w0] <- idx; w0 <- w0 + 1
                            | 1 -> scratch[w1] <- idx; w1 <- w1 + 1
                            | 2 -> scratch[w2] <- idx; w2 <- w2 + 1
                            | _ -> scratch[w3] <- idx; w3 <- w3 + 1

                        Array.Copy(scratch, 0, perm, offset, len)
                        let firstChild = ws.NodeCount
                        if ws.Nodes.Length < firstChild + childCount then
                            let grown = Array.zeroCreate<FlatQuadNode2D> (max (firstChild + childCount) (ws.Nodes.Length * 2))
                            Array.Copy(ws.Nodes, 0, grown, 0, ws.NodeCount)
                            ws.Nodes <- grown
                        ws.NodeCount <- firstChild + childCount
                        ws.Nodes[slot] <- FlatQuadNode2D(x0, y0, x1, y1, fcx, fcy, total, offset, 0, firstChild, childCount)

                        let mutable cw = firstChild
                        if c0 > 0 then fillSlot cw (depth + 1) (offset + o0) c0; cw <- cw + 1
                        if c1 > 0 then fillSlot cw (depth + 1) (offset + o1) c1; cw <- cw + 1
                        if c2 > 0 then fillSlot cw (depth + 1) (offset + o2) c2; cw <- cw + 1
                        if c3 > 0 then fillSlot cw (depth + 1) (offset + o3) c3

            fillSlot 0 0 0 count

module internal GraphKernels =
    let buildCsr (eff: EffectiveDiagram) : CsrGraph =
        let n = eff.Nodes.Length
        let m = eff.Associations.Length
        let src = Array.zeroCreate<int> m
        let dst = Array.zeroCreate<int> m
        let wt = Array.zeroCreate<float> m
        let minLen = Array.zeroCreate<int> m
        let outDeg = Array.zeroCreate<int> n
        let inDeg = Array.zeroCreate<int> n

        for e = 0 to m - 1 do
            let a = eff.Associations[e]
            let u = eff.ReversedIdMap[a.Source.NodeId]
            let v = eff.ReversedIdMap[a.Target.NodeId]
            src[e] <- u
            dst[e] <- v
            wt[e] <- a.Weight
            minLen[e] <- a.MinLength
            outDeg[u] <- outDeg[u] + 1
            inDeg[v] <- inDeg[v] + 1

        let outOffsets = Array.zeroCreate<int> (n + 1)
        let inOffsets = Array.zeroCreate<int> (n + 1)
        for i = 0 to n - 1 do
            outOffsets[i + 1] <- outOffsets[i] + outDeg[i]
            inOffsets[i + 1] <- inOffsets[i] + inDeg[i]

        let outEdges = Array.zeroCreate<int> m
        let inEdges = Array.zeroCreate<int> m
        let outCursor = Array.copy outOffsets
        let inCursor = Array.copy inOffsets
        for e = 0 to m - 1 do
            let u, v = src[e], dst[e]
            outEdges[outCursor[u]] <- e
            outCursor[u] <- outCursor[u] + 1
            inEdges[inCursor[v]] <- e
            inCursor[v] <- inCursor[v] + 1

        // Build deduplicated symmetric adjacency in flat arrays without per-vertex Dictionaries.
        let rawUndirDeg = Array.zeroCreate<int> n
        for e = 0 to m - 1 do
            let u, v = src[e], dst[e]
            if u <> v then
                rawUndirDeg[u] <- rawUndirDeg[u] + 1
                rawUndirDeg[v] <- rawUndirDeg[v] + 1

        let rawOffsets = Array.zeroCreate<int> (n + 1)
        for i = 0 to n - 1 do
            rawOffsets[i + 1] <- rawOffsets[i] + rawUndirDeg[i]
        let totalRaw = rawOffsets[n]
        let rawTargets = Array.zeroCreate<int> totalRaw
        let rawWeights = Array.zeroCreate<float> totalRaw
        let rawCursor = Array.copy rawOffsets
        for e = 0 to m - 1 do
            let u, v = src[e], dst[e]
            if u <> v then
                let w = wt[e]
                let cu = rawCursor[u]
                rawTargets[cu] <- v
                rawWeights[cu] <- w
                rawCursor[u] <- cu + 1
                let cv = rawCursor[v]
                rawTargets[cv] <- u
                rawWeights[cv] <- w
                rawCursor[v] <- cv + 1

        let undirOffsets = Array.zeroCreate<int> (n + 1)
        let mutable writePos = 0
        for i = 0 to n - 1 do
            undirOffsets[i] <- writePos
            let start = rawOffsets[i]
            let stop = rawOffsets[i + 1]
            let deg = stop - start
            if deg = 1 then
                rawTargets[writePos] <- rawTargets[start]
                rawWeights[writePos] <- rawWeights[start]
                writePos <- writePos + 1
            elif deg > 1 then
                if deg <= 32 then
                    for a = start + 1 to stop - 1 do
                        let kt = rawTargets[a]
                        let kw = rawWeights[a]
                        let mutable b = a - 1
                        while b >= start && rawTargets[b] > kt do
                            rawTargets[b + 1] <- rawTargets[b]
                            rawWeights[b + 1] <- rawWeights[b]
                            b <- b - 1
                        rawTargets[b + 1] <- kt
                        rawWeights[b + 1] <- kw
                else
#if FABLE_COMPILER
                    let mutable gap = deg / 2
                    while gap > 0 do
                        for a = start + gap to stop - 1 do
                            let kt = rawTargets[a]
                            let kw = rawWeights[a]
                            let mutable b = a
                            while b >= start + gap && rawTargets[b - gap] > kt do
                                rawTargets[b] <- rawTargets[b - gap]
                                rawWeights[b] <- rawWeights[b - gap]
                                b <- b - gap
                            rawTargets[b] <- kt
                            rawWeights[b] <- kw
                        gap <- gap / 2
#else
                    Array.Sort(rawTargets, rawWeights, start, deg)
#endif
                let mutable prevT = rawTargets[start]
                let mutable maxW = rawWeights[start]
                for k = start + 1 to stop - 1 do
                    let curT = rawTargets[k]
                    let curW = rawWeights[k]
                    if curT = prevT then
                        if curW > maxW then maxW <- curW
                    else
                        rawTargets[writePos] <- prevT
                        rawWeights[writePos] <- maxW
                        writePos <- writePos + 1
                        prevT <- curT
                        maxW <- curW
                rawTargets[writePos] <- prevT
                rawWeights[writePos] <- maxW
                writePos <- writePos + 1
        undirOffsets[n] <- writePos

        let undirTargets, undirWeights =
            if writePos = totalRaw then rawTargets, rawWeights
            else Array.sub rawTargets 0 writePos, Array.sub rawWeights 0 writePos

        { NodeCount = n
          EdgeCount = m
          Src = src
          Dst = dst
          Weight = wt
          MinLen = minLen
          OutOffsets = outOffsets
          OutEdges = outEdges
          InOffsets = inOffsets
          InEdges = inEdges
          UndirOffsets = undirOffsets
          UndirTargets = undirTargets
          UndirWeights = undirWeights }

    /// <summary>Finds all groups in <c>eff</c> containing at least one descendant node in <c>members</c> in O(|members| + G).</summary>
    let filterSubGroups (eff: EffectiveDiagram) (members: int[]) : (DiagramGroup * int)[] =
        let gCount = eff.Groups.Length
        if gCount = 0 then [||]
        else
            let gIdx = Dictionary<string, int>(StringComparer.Ordinal)
            for gi = 0 to gCount - 1 do gIdx.Add(eff.Groups[gi].Id, gi)
            let hasMember = Array.zeroCreate<bool> gCount
            for li = 0 to members.Length - 1 do
                match eff.Nodes[members[li]].ParentGroup with
                | Some gid ->
                    match gIdx.TryGetValue gid with
                    | true, gi -> hasMember[gi] <- true
                    | _ -> ()
                | None -> ()
            // eff.Groups is sorted ascending by depth, so walking backward propagates membership from nested groups to ancestors in O(G).
            for gi = gCount - 1 downto 0 do
                if hasMember[gi] then
                    match eff.Groups[gi].ParentGroup with
                    | Some pid ->
                        match gIdx.TryGetValue pid with
                        | true, pi -> hasMember[pi] <- true
                        | _ -> ()
                    | None -> ()
            let mutable hitCount = 0
            for gi = 0 to gCount - 1 do if hasMember[gi] then hitCount <- hitCount + 1
            let res = Array.zeroCreate<DiagramGroup * int> hitCount
            let mutable w = 0
            for gi = 0 to gCount - 1 do
                if hasMember[gi] then
                    res[w] <- (eff.Groups[gi], eff.GroupDepth[gi])
                    w <- w + 1
            res

    /// <summary>Computes local member index arrays <c>0 .. members.Length - 1</c> for each group in <c>subGroups</c> in O(|members| * depth + G).</summary>
    let subGroupMemberLists (eff: EffectiveDiagram) (members: int[]) (subGroups: (DiagramGroup * int)[]) : int[][] =
        let gCount = subGroups.Length
        if gCount = 0 then [||]
        else
            let gIdx = Dictionary<string, int>(StringComparer.Ordinal)
            for gi = 0 to gCount - 1 do gIdx.Add((fst subGroups[gi]).Id, gi)
            let gParent = Array.create gCount -1
            for gi = 0 to gCount - 1 do
                match (fst subGroups[gi]).ParentGroup with
                | Some pid ->
                    match gIdx.TryGetValue pid with
                    | true, pi -> gParent[gi] <- pi
                    | _ -> ()
                | None -> ()
            let buckets = Array.init gCount (fun _ -> ResizeArray<int>())
            for li = 0 to members.Length - 1 do
                match eff.Nodes[members[li]].ParentGroup with
                | Some gid ->
                    match gIdx.TryGetValue gid with
                    | true, startGi ->
                        let mutable cur = startGi
                        while cur >= 0 do
                            buckets[cur].Add li
                            cur <- gParent[cur]
                    | _ -> ()
                | None -> ()
            buckets |> Array.map (fun b -> b.ToArray())

    /// <summary>Slices <c>eff</c> to a connected component, reusing <c>eff</c> zero-copy when the component covers the entire graph.</summary>
    let sliceComponentEff (eff: EffectiveDiagram) (csr: CsrGraph) (members: int[]) (subGroups: (DiagramGroup * int)[]) : EffectiveDiagram =
        let subN = members.Length
        if subN = eff.Nodes.Length && subGroups.Length = eff.Groups.Length then
            if eff.Constraints.IsEmpty then eff
            else { eff with Constraints = [] }
        else
            let inComp = Array.zeroCreate<bool> eff.Nodes.Length
            for li = 0 to subN - 1 do inComp[members[li]] <- true
            let subNodes = Array.init subN (fun li -> eff.Nodes[members[li]])
            let mutable edgeHit = 0
            for e = 0 to csr.EdgeCount - 1 do
                if inComp[csr.Src[e]] && inComp[csr.Dst[e]] then edgeHit <- edgeHit + 1
            let subAssocs = Array.zeroCreate<Association> edgeHit
            let mutable ew = 0
            for e = 0 to csr.EdgeCount - 1 do
                if inComp[csr.Src[e]] && inComp[csr.Dst[e]] then
                    subAssocs[ew] <- eff.Associations[e]
                    ew <- ew + 1
#if FABLE_COMPILER
            let subMap = Dictionary<string, int>(StringComparer.Ordinal)
#else
            let subMap = Dictionary<string, int>(subN, StringComparer.Ordinal)
#endif
            for li = 0 to subN - 1 do subMap.Add(subNodes[li].Id, li)
            { Nodes = subNodes
              Groups = Array.init subGroups.Length (fun gi -> fst subGroups[gi])
              GroupDepth = Array.init subGroups.Length (fun gi -> snd subGroups[gi])
              Associations = subAssocs
              ReversedIdMap = subMap
              Constraints = [] }

    /// <summary>Finds connected components in O(V + E), also keeping nodes sharing a common compound group in the same visual component.</summary>
    let connectedComponents (eff: EffectiveDiagram) (csr: CsrGraph) : int[] * int[][] =
        let n = csr.NodeCount
        if n = 0 then [||], [||]
        else
            let compOf = Array.create n -1
            // Link nodes belonging to the same root compound group so sibling grouped nodes never get split across disconnected boxes.
            let groupExtra = Array.init n (fun _ -> ResizeArray<int>())
            if eff.Groups.Length > 0 then
                let groupParent = Dictionary<string, string option>(StringComparer.Ordinal)
                for g in eff.Groups do groupParent[g.Id] <- g.ParentGroup
                let rec rootGroup gid =
                    match groupParent.TryGetValue gid with
                    | true, Some pid -> rootGroup pid
                    | _ -> gid
                let firstByRoot = Dictionary<string, int>(StringComparer.Ordinal)
                for i = 0 to n - 1 do
                    match eff.Nodes[i].ParentGroup with
                    | Some gid ->
                        let rg = rootGroup gid
                        match firstByRoot.TryGetValue rg with
                        | true, rep ->
                            groupExtra[rep].Add i
                            groupExtra[i].Add rep
                        | _ -> firstByRoot.Add(rg, i)
                    | None -> ()

            let queue = Array.zeroCreate<int> n
            let comps = ResizeArray<int[]>()
            let mutable cid = 0
            for start = 0 to n - 1 do
                if compOf[start] < 0 then
                    let mutable head = 0
                    let mutable tail = 0
                    compOf[start] <- cid
                    queue[tail] <- start
                    tail <- tail + 1
                    while head < tail do
                        let u = queue[head]
                        head <- head + 1
                        for idx = csr.UndirOffsets[u] to csr.UndirOffsets[u + 1] - 1 do
                            let v = csr.UndirTargets[idx]
                            if compOf[v] < 0 then
                                compOf[v] <- cid
                                queue[tail] <- v
                                tail <- tail + 1
                        for v in groupExtra[u] do
                            if compOf[v] < 0 then
                                compOf[v] <- cid
                                queue[tail] <- v
                                tail <- tail + 1
                    let members = Array.sub queue 0 tail
                    Array.Sort(members)
                    comps.Add members
                    cid <- cid + 1
            compOf, comps.ToArray()

    /// <summary>Eades-Lin-Smyth (1993) greedy Feedback Arc Set cycle breaker, honoring InitialState sources and FinalState sinks.</summary>
    let feedbackArcSet (eff: EffectiveDiagram) (csr: CsrGraph) : bool[] =
        let n = csr.NodeCount
        let m = csr.EdgeCount
        let reversed = Array.zeroCreate<bool> m
        if n <= 1 || m = 0 then reversed
        else
            let inW = Array.zeroCreate<float> n
            let outW = Array.zeroCreate<float> n
            for e = 0 to m - 1 do
                let u, v = csr.Src[e], csr.Dst[e]
                if u <> v then
                    let w = csr.Weight[e]
                    outW[u] <- outW[u] + w
                    inW[v] <- inW[v] + w

            let active = Array.create n true
            let leftSeq = ResizeArray<int>(n)
            let rightSeq = ResizeArray<int>(n)
            let sources = Queue<int>()
            let sinks = Queue<int>()

            for i = 0 to n - 1 do
                if eff.Nodes[i].Kind = NodeKind.InitialState then
                    active[i] <- false
                    leftSeq.Add i
                elif eff.Nodes[i].Kind = NodeKind.FinalState then
                    active[i] <- false
                    rightSeq.Add i

            let removeNode u =
                for idx = csr.OutOffsets[u] to csr.OutOffsets[u + 1] - 1 do
                    let e = csr.OutEdges[idx]
                    let v = csr.Dst[e]
                    if u <> v && active[v] then
                        inW[v] <- max 0. (inW[v] - csr.Weight[e])
                        if inW[v] <= 1e-12 then sources.Enqueue v
                for idx = csr.InOffsets[u] to csr.InOffsets[u + 1] - 1 do
                    let e = csr.InEdges[idx]
                    let v = csr.Src[e]
                    if u <> v && active[v] then
                        outW[v] <- max 0. (outW[v] - csr.Weight[e])
                        if outW[v] <= 1e-12 then sinks.Enqueue v

            for u in leftSeq do removeNode u
            for u in rightSeq do removeNode u

            for i = 0 to n - 1 do
                if active[i] then
                    if inW[i] <= 1e-12 then sources.Enqueue i
                    elif outW[i] <= 1e-12 then sinks.Enqueue i

            let mutable remaining = 0
            for i = 0 to n - 1 do if active[i] then remaining <- remaining + 1

            while remaining > 0 do
                let mutable progressed = false
                while sources.Count > 0 do
                    let u = sources.Dequeue()
                    if active[u] then
                        active[u] <- false
                        remaining <- remaining - 1
                        leftSeq.Add u
                        removeNode u
                        progressed <- true
                while sinks.Count > 0 do
                    let u = sinks.Dequeue()
                    if active[u] then
                        active[u] <- false
                        remaining <- remaining - 1
                        rightSeq.Add u
                        removeNode u
                        progressed <- true
                if remaining > 0 && not progressed then
                    let mutable best = -1
                    let mutable bestDelta = Double.NegativeInfinity
                    for i = 0 to n - 1 do
                        if active[i] then
                            let delta = outW[i] - inW[i]
                            if delta > bestDelta then
                                bestDelta <- delta
                                best <- i
                    active[best] <- false
                    remaining <- remaining - 1
                    leftSeq.Add best
                    removeNode best

            let orderPos = Array.zeroCreate<int> n
            let mutable pos = 0
            for u in leftSeq do
                orderPos[u] <- pos
                pos <- pos + 1
            for k = rightSeq.Count - 1 downto 0 do
                orderPos[rightSeq[k]] <- pos
                pos <- pos + 1

            for e = 0 to m - 1 do
                let u, v = csr.Src[e], csr.Dst[e]
                if u <> v && orderPos[u] > orderPos[v] then
                    reversed[e] <- true
            reversed

    /// <summary>Unweighted k-center MaxMin pivot shortest-path matrix on a subset of component vertices. Returns (pivots: int[], dist: float[][] of shape k x subN).</summary>
    let componentPivotDistances
        (token: System.Threading.CancellationToken)
        (csr: CsrGraph)
        (members: int[])
        (maxPivots: int)
        : int[] * float[][] =
        let subN = members.Length
        let k = min subN (max 1 maxPivots)
        let isFull = (subN = csr.NodeCount)
        let globalToLocal =
            if isFull then [||]
            else
                let arr = Array.create csr.NodeCount -1
                for li = 0 to subN - 1 do arr[members[li]] <- li
                arr

        let pivots = Array.zeroCreate<int> k
        let dists = Array.init k (fun _ -> Array.create subN infinity)
        let minDist = Array.create subN infinity
        let queue = Array.zeroCreate<int> subN

        let bfsFrom (localStart: int) (targetRow: float[]) =
            Array.fill targetRow 0 subN infinity
            targetRow[localStart] <- 0.
            let mutable head = 0
            let mutable tail = 0
            queue[tail] <- localStart
            tail <- tail + 1
            if isFull then
                while head < tail do
                    SimdMath.check token head
                    let u = queue[head]
                    head <- head + 1
                    let dNext = targetRow[u] + 1.
                    for idx = csr.UndirOffsets[u] to csr.UndirOffsets[u + 1] - 1 do
                        let v = csr.UndirTargets[idx]
                        if targetRow[v] = infinity then
                            targetRow[v] <- dNext
                            queue[tail] <- v
                            tail <- tail + 1
            else
                while head < tail do
                    SimdMath.check token head
                    let lu = queue[head]
                    head <- head + 1
                    let dNext = targetRow[lu] + 1.
                    let gu = members[lu]
                    for idx = csr.UndirOffsets[gu] to csr.UndirOffsets[gu + 1] - 1 do
                        let lv = globalToLocal[csr.UndirTargets[idx]]
                        if lv >= 0 && targetRow[lv] = infinity then
                            targetRow[lv] <- dNext
                            queue[tail] <- lv
                            tail <- tail + 1

        // Choose first pivot by peripheral sweep from local vertex 0
        if k > 0 then
            let probe = Array.create subN infinity
            bfsFrom 0 probe
            let mutable first = 0
            let mutable farthest = -1.
            for li = 0 to subN - 1 do
                if Double.IsFinite probe[li] && probe[li] > farthest then
                    farthest <- probe[li]
                    first <- li
            pivots[0] <- first
            bfsFrom first dists[0]
            Array.blit dists[0] 0 minDist 0 subN

            for p = 1 to k - 1 do
                token.ThrowIfCancellationRequested()
                let mutable nextPivot = 0
                let mutable best = -1.
                for li = 0 to subN - 1 do
                    if minDist[li] > best then
                        best <- minDist[li]
                        nextPivot <- li
                pivots[p] <- nextPivot
                let row = dists[p]
                bfsFrom nextPivot row
                for li = 0 to subN - 1 do
                    if row[li] < minDist[li] then
                        minDist[li] <- row[li]

        pivots, dists

    /// <summary>Brandes &amp; Pich (2006) PivotMDS embedding into <c>dims</c> dimensions (2 or 3) for a single connected component.</summary>
    let pivotMdsComponent
        (token: System.Threading.CancellationToken)
        (csr: CsrGraph)
        (members: int[])
        (dims: int)
        (maxPivots: int)
        : float[][] =
        let subN = members.Length
        let coords = Array.init dims (fun _ -> Array.zeroCreate<float> subN)
        if subN <= 1 then coords
        elif subN = 2 then
            coords[0][0] <- -0.5
            coords[0][1] <- 0.5
            coords
        else
            let pivots, dists = componentPivotDistances token csr members maxPivots
            let k = pivots.Length
            // Reuse dists[p] in-place as double-centered matrix C (shape k rows x subN cols; contiguous length subN for SIMD!).
            let fallbackD = float subN
            for p = 0 to k - 1 do
                let dRow = dists[p]
                for i = 0 to subN - 1 do
                    let d = if Double.IsFinite dRow[i] then dRow[i] else fallbackD
                    dRow[i] <- d * d
            let cRows = dists

            let colMean = Array.zeroCreate<float> k // mean over subN for each pivot p
            let rowMean = Array.zeroCreate<float> subN // mean over k for each vertex i
            let mutable grandSum = 0.
            let invSubN = 1. / float subN
            for p = 0 to k - 1 do
                let pSum = SimdMath.accumRowAndSum cRows[p] rowMean subN
                colMean[p] <- pSum * invSubN
                grandSum <- grandSum + pSum
            let grandMean = grandSum / float (k * subN)
            SimdMath.scaleInPlace (1. / float k) rowMean subN
            for p = 0 to k - 1 do
                SimdMath.doubleCenterRowInPlace cRows[p] rowMean (grandMean - colMean[p]) subN

            // Small k x k PSD matrix M = C * C^T (where C here is k x subN, so M[p,q] = dot(cRows[p], cRows[q])).
            let mMat = Array.init k (fun _ -> Array.zeroCreate<float> k)
            for p = 0 to k - 1 do
                token.ThrowIfCancellationRequested()
                for q = p to k - 1 do
                    let v = SimdMath.dot cRows[p] cRows[q] subN
                    mMat[p][q] <- v
                    mMat[q][p] <- v

            // Deflated power iteration on k x k matrix M to extract top `dims` eigenvectors u_r, then x_r = C^T u_r / norm.
            let foundVecs = ResizeArray<float[]>(dims)
            for d = 0 to dims - 1 do
                let vec = Array.init k (fun p -> sin(float((p + 1) * (d + 3)) * 1.61803398875) + (if p = d % k then 1. else 0.))
                let nextVec = Array.zeroCreate<float> k
                let orthogonalize (v: float[]) =
                    for prev in foundVecs do
                        let proj = SimdMath.dot v prev k
                        for p = 0 to k - 1 do v[p] <- v[p] - proj * prev[p]
                let normalize (v: float[]) =
                    let nrm = sqrt(SimdMath.sumSquares v k)
                    if nrm > 1e-12 then
                        SimdMath.scaleInPlace (1. / nrm) v k
                        true
                    else false

                orthogonalize vec
                if normalize vec then
                    let mutable iter = 0
                    let mutable converged = false
                    while iter < 64 && not converged do
                        for p = 0 to k - 1 do
                            nextVec[p] <- SimdMath.dot mMat[p] vec k
                        orthogonalize nextVec
                        if not (normalize nextVec) then
                            converged <- true
                        else
                            // Align sign deterministically
                            let mutable firstNonZero = 0.
                            for p = 0 to k - 1 do
                                if firstNonZero = 0. && abs nextVec[p] > 1e-9 then firstNonZero <- nextVec[p]
                            if firstNonZero < 0. then SimdMath.scaleInPlace -1. nextVec k
                            let mutable diff = 0.
                            for p = 0 to k - 1 do
                                let delta = nextVec[p] - vec[p]
                                diff <- diff + delta * delta
                                vec[p] <- nextVec[p]
                            if diff < 1e-18 then converged <- true
                        iter <- iter + 1
                    foundVecs.Add(Array.copy vec)
                    // Project onto subN vertices: out = sum_p vec[p] * cRows[p]
                    let outCoord = coords[d]
                    for p = 0 to k - 1 do
                        SimdMath.axpy vec[p] cRows[p] outCoord subN
                    SimdMath.zeroMeanInPlace outCoord subN
                    let spread = sqrt(SimdMath.sumSquares outCoord subN / float subN)
                    if spread > 1e-12 then
                        // Scale by Fourth-root of eigenvalue (classic MDS coordinate scale) normalized cleanly
                        let mutable rayleigh = 0.
                        for p = 0 to k - 1 do
                            rayleigh <- rayleigh + vec[p] * SimdMath.dot mMat[p] vec k
                        let targetScale = if rayleigh > 1e-12 then Math.Pow(rayleigh, 0.25) / spread else 1. / spread
                        SimdMath.scaleInPlace targetScale outCoord subN
                else
                    // Degenerate rank (e.g. collinear path for 2nd/3rd axis): small deterministic orthogonal perturbation
                    let outCoord = coords[d]
                    for i = 0 to subN - 1 do
                        outCoord[i] <- 0.05 * sin(float(i * (d + 1) + 1) * 2.399963229728653)
                    SimdMath.zeroMeanInPlace outCoord subN
            coords

    /// <summary>Builds a Heavy-Edge Matching multilevel coarsening hierarchy (Walshaw 2003 / FM3) down to <c>minVertices</c>.</summary>
    let buildMultilevel (csr: CsrGraph) (masses: float[]) (radii: float[]) (minVertices: int) : CoarseLevel list =
        let baseEdges = ResizeArray<struct(int * int * float)>()
        for u = 0 to csr.NodeCount - 1 do
            for idx = csr.UndirOffsets[u] to csr.UndirOffsets[u + 1] - 1 do
                let v = csr.UndirTargets[idx]
                if u < v then baseEdges.Add(struct(u, v, csr.UndirWeights[idx]))
        let eCount = baseEdges.Count
        let eSrc = Array.init eCount (fun i -> let struct(u, _, _) = baseEdges[i] in u)
        let eDst = Array.init eCount (fun i -> let struct(_, v, _) = baseEdges[i] in v)
        let eWt = Array.init eCount (fun i -> let struct(_, _, w) = baseEdges[i] in w)

        let finest =
            { NodeCount = csr.NodeCount
              EdgeSrc = eSrc
              EdgeDst = eDst
              EdgeWeight = eWt
              FineToCoarse = [||]
              Mass = Array.copy masses
              Radius = Array.copy radii }

        let levels = ResizeArray<CoarseLevel>()
        levels.Add finest
        let mutable cur = finest
        let mutable depth = 0

        while cur.NodeCount > max 8 minVertices && depth < 12 do
            let n = cur.NodeCount
            let m = cur.EdgeSrc.Length
            let adj = Array.init n (fun _ -> ResizeArray<struct(int * float)>())
            for e = 0 to m - 1 do
                let u, v, w = cur.EdgeSrc[e], cur.EdgeDst[e], cur.EdgeWeight[e]
                adj[u].Add(struct(v, w))
                adj[v].Add(struct(u, w))

            // Sort vertices by ascending mass so light hubs merge evenly without creating a single super-star
            let order = Array.init n id
            Array.Sort(order, Comparer<int>.Create(fun a b ->
                let c = compare cur.Mass[a] cur.Mass[b]
                if c <> 0 then c else compare a b))

            let matched = Array.create n -1
            let mutable coarseCount = 0
            for idx = 0 to n - 1 do
                let u = order[idx]
                if matched[u] < 0 then
                    let mutable bestV = -1
                    let mutable bestScore = -1.
                    for pair in adj[u] do
                        let struct(v, w) = pair
                        if matched[v] < 0 then
                            let score = w / max 1e-6 (cur.Mass[v])
                            if score > bestScore then
                                bestScore <- score
                                bestV <- v
                    matched[u] <- coarseCount
                    if bestV >= 0 then matched[bestV] <- coarseCount
                    coarseCount <- coarseCount + 1

            if float coarseCount > 0.85 * float n then
                depth <- 99
            else
                levels[levels.Count - 1] <- { cur with FineToCoarse = matched }
                let cMass = Array.zeroCreate<float> coarseCount
                let cArea = Array.zeroCreate<float> coarseCount
                for i = 0 to n - 1 do
                    let ci = matched[i]
                    cMass[ci] <- cMass[ci] + cur.Mass[i]
                    cArea[ci] <- cArea[ci] + cur.Radius[i] * cur.Radius[i]
                let cRadius = Array.init coarseCount (fun ci -> sqrt cArea[ci])

                let cEdgeMap = Dictionary<uint64, float>()
                for e = 0 to m - 1 do
                    let cu = matched[cur.EdgeSrc[e]]
                    let cv = matched[cur.EdgeDst[e]]
                    if cu <> cv then
                        let a, b = min cu cv, max cu cv
                        let key = (uint64 a <<< 32) ||| uint64 (uint32 b)
                        match cEdgeMap.TryGetValue key with
                        | true, prev -> cEdgeMap[key] <- prev + cur.EdgeWeight[e]
                        | _ -> cEdgeMap.Add(key, cur.EdgeWeight[e])

                let pairs = cEdgeMap |> Seq.toArray
                Array.Sort(pairs, Comparer<KeyValuePair<uint64, float>>.Create(fun a b -> compare a.Key b.Key))
                let cm = pairs.Length
                let nextLevel =
                    { NodeCount = coarseCount
                      EdgeSrc = Array.init cm (fun i -> int (pairs[i].Key >>> 32))
                      EdgeDst = Array.init cm (fun i -> int (uint32 pairs[i].Key))
                      EdgeWeight = Array.init cm (fun i -> pairs[i].Value)
                      FineToCoarse = [||]
                      Mass = cMass
                      Radius = cRadius }
                levels.Add nextLevel
                cur <- nextLevel
                depth <- depth + 1

        List.ofSeq levels

    /// <summary>Resolves default port anchors distributed evenly along each node's cardinal boundaries.</summary>
    let resolveNodePorts (node: DiagramNode) (bounds: Bounds) (portSides: Map<string, PortSide>) : PositionedPort list =
        if node.Ports.IsEmpty then []
        else
            let bySide = Dictionary<PortSide, ResizeArray<DiagramPort>>()
            for s in [ PortSide.North; PortSide.South; PortSide.East; PortSide.West ] do
                bySide[s] <- ResizeArray<DiagramPort>()
            for p in node.Ports do
                let resolvedSide =
                    match p.Side with
                    | PortSide.Auto ->
                        match portSides.TryFind p.Id with
                        | Some s when s <> PortSide.Auto -> s
                        | _ -> PortSide.South
                    | explicitSide -> explicitSide
                bySide[resolvedSide].Add p

            let placed = ResizeArray<PositionedPort>(node.Ports.Length)
            let x0, y0, w, h = Bounds.x bounds, Bounds.y bounds, Bounds.width bounds, Bounds.height bounds
            for kv in bySide do
                let side = kv.Key
                let items = kv.Value
                let count = items.Count
                for idx = 0 to count - 1 do
                    let t = float (idx + 1) / float (count + 1)
                    let anchor =
                        match side with
                        | PortSide.North -> Point.create (x0 + w * t) y0
                        | PortSide.South -> Point.create (x0 + w * t) (y0 + h)
                        | PortSide.West -> Point.create x0 (y0 + h * t)
                        | PortSide.East
                        | PortSide.Auto -> Point.create (x0 + w) (y0 + h * t)
                    placed.Add { Id = items[idx].Id; Side = side; Anchor = anchor }
            placed.Sort(Comparison<PositionedPort>(fun a b -> StringComparer.Ordinal.Compare(a.Id, b.Id)))
            List.ofSeq placed

    /// <summary>Computes nested <c>PositionedGroup</c> rectangles bottom-up from positioned visible nodes.</summary>
    let computeGroupBounds (eff: EffectiveDiagram) (nodeBounds: Bounds[]) : PositionedGroup list =
        let gCount = eff.Groups.Length
        if gCount = 0 then []
        else
            let gIdx = Dictionary<string, int>(StringComparer.Ordinal)
            for gi = 0 to gCount - 1 do gIdx.Add(eff.Groups[gi].Id, gi)

            let directNodes = Array.init gCount (fun _ -> ResizeArray<int>())
            for ni = 0 to eff.Nodes.Length - 1 do
                match eff.Nodes[ni].ParentGroup with
                | Some gid ->
                    match gIdx.TryGetValue gid with
                    | true, gi -> directNodes[gi].Add ni
                    | _ -> ()
                | None -> ()

            let childGroups = Array.init gCount (fun _ -> ResizeArray<int>())
            for gi = 0 to gCount - 1 do
                match eff.Groups[gi].ParentGroup with
                | Some pid ->
                    match gIdx.TryGetValue pid with
                    | true, pi -> childGroups[pi].Add gi
                    | _ -> ()
                | None -> ()

            // eff.Groups is sorted ascending by depth, so iterating backward computes leaves before ancestors.
            let outerBounds = Array.zeroCreate<Bounds> gCount
            let innerBounds = Array.zeroCreate<Bounds> gCount
            let cxMean =
                if nodeBounds.Length = 0 then 0.
                else (nodeBounds |> Array.sumBy (fun b -> Bounds.x b + Bounds.width b * 0.5)) / float nodeBounds.Length
            let cyMean =
                if nodeBounds.Length = 0 then 0.
                else (nodeBounds |> Array.sumBy (fun b -> Bounds.y b + Bounds.height b * 0.5)) / float nodeBounds.Length

            for gi = gCount - 1 downto 0 do
                let g = eff.Groups[gi]
                let pad = g.Padding
                let mutable hasBox = false
                let mutable acc = Bounds.create 0. 0. 0. 0.
                for ni in directNodes[gi] do
                    acc <- if not hasBox then (hasBox <- true; nodeBounds[ni]) else Bounds.union acc nodeBounds[ni]
                for cgi in childGroups[gi] do
                    acc <- if not hasBox then (hasBox <- true; outerBounds[cgi]) else Bounds.union acc outerBounds[cgi]

                if not hasBox then
                    let w, h = g.MinSize.Width, g.MinSize.Height
                    let outer = Bounds.create (cxMean - w * 0.5 + float gi * 12.) (cyMean - h * 0.5) w h
                    let iw = max 0. (w - pad.Left - pad.Right)
                    let ih = max 0. (h - pad.Top - pad.Bottom)
                    innerBounds[gi] <- Bounds.create (Bounds.x outer + pad.Left) (Bounds.y outer + pad.Top) iw ih
                    outerBounds[gi] <- outer
                else
                    innerBounds[gi] <- acc
                    let rawW = Bounds.width acc + pad.Left + pad.Right
                    let rawH = Bounds.height acc + pad.Top + pad.Bottom
                    let finalW = max g.MinSize.Width rawW
                    let finalH = max g.MinSize.Height rawH
                    let extraX = (finalW - rawW) * 0.5
                    let extraY = (finalH - rawH) * 0.5
                    outerBounds[gi] <-
                        Bounds.create
                            (Bounds.x acc - pad.Left - extraX)
                            (Bounds.y acc - pad.Top - extraY)
                            finalW
                            finalH

            [ for gi = 0 to gCount - 1 do
                let g = eff.Groups[gi]
                yield
                    { Id = g.Id
                      ParentGroup = g.ParentGroup
                      Bounds = outerBounds[gi]
                      InnerBounds = innerBounds[gi]
                      Collapsed = false
                      Depth = eff.GroupDepth[gi] } ]

    /// <summary>Clips a ray from rectangle center toward <c>outsideTarget</c> onto the rectangle boundary.</summary>
    let clipRectBoundary (rect: Bounds) (outsideTarget: Point) : Point =
        let cx = Bounds.x rect + Bounds.width rect * 0.5
        let cy = Bounds.y rect + Bounds.height rect * 0.5
        let hw = max 0.5 (Bounds.width rect * 0.5)
        let hh = max 0.5 (Bounds.height rect * 0.5)
        let dx = outsideTarget.X - cx
        let dy = outsideTarget.Y - cy
        if abs dx < 1e-9 && abs dy < 1e-9 then
            Point.create cx (cy - hh)
        else
            let tx = if abs dx > 1e-12 then hw / abs dx else infinity
            let ty = if abs dy > 1e-12 then hh / abs dy else infinity
            let t = min tx ty
            Point.create (cx + dx * t) (cy + dy * t)

    /// <summary>Places source, center and target association labels cleanly along a polyline waypoint chain.</summary>
    let placeLabelsOnWaypoints
        (assoc: Association)
        (pts: Point[])
        : PositionedLabel option * PositionedLabel option * PositionedLabel option =
        if
            (assoc.SourceLabel.IsNone && assoc.CenterLabel.IsNone && assoc.TargetLabel.IsNone)
            || pts.Length = 0
        then
            None, None, None
        else
            let lengths scale =
                Array.init (pts.Length - 1) (fun i ->
                    let a, b = pts[i], pts[i + 1]
                    Double.Hypot(b.X * scale - a.X * scale, b.Y * scale - a.Y * scale))

            let ordinary = lengths 1.
            let total = Array.sum ordinary
            // 34 bits cover the diagonal, opposing signs and every segment in an Int32-sized array.
            let scale, segLen, totalLen =
                if Double.IsFinite total then
                    1., ordinary, total
                else
                    let factor = 2. ** -34.
                    let scaled = lengths factor
                    factor, scaled, Array.sum scaled

            let sampleAt (fraction: float) =
                if pts.Length = 1 || totalLen <= 1e-9 then
                    pts[0], 0., -1.
                else
                    let target = max 0. (min totalLen (fraction * totalLen))
                    let mutable walked = 0.
                    let mutable chosen = segLen.Length - 1
                    let mutable localT = 1.
                    let mutable found = false
                    let mutable idx = 0

                    while idx < segLen.Length && not found do
                        let l = segLen[idx]

                        if walked + l >= target || idx = segLen.Length - 1 then
                            chosen <- idx

                            localT <-
                                if l <= 1e-9 * scale then
                                    0.5
                                else
                                    max 0. (min 1. ((target - walked) / l))

                            found <- true
                        else
                            walked <- walked + l
                            idx <- idx + 1

                    let a, b = pts[chosen], pts[chosen + 1]

                    let interpolate x y =
                        if (x < 0.) <> (y < 0.) then
                            (1. - localT) * x + localT * y
                        else
                            x + (y - x) * localT

                    let px, py = interpolate a.X b.X, interpolate a.Y b.Y
                    let dx, dy = b.X * scale - a.X * scale, b.Y * scale - a.Y * scale
                    let len = Double.Hypot(dx, dy)
                    let nx, ny = if len <= 1e-9 * scale then 0., -1. else -dy / len, dx / len
                    Point.create px py, nx, ny

            let makeBox (size: TextSize) (frac: float) (normalSign: float) =
                let anchor, nx, ny = sampleAt frac
                let offset = 6. + 0.35 * min size.Width size.Height
                let cx = anchor.X + nx * offset * normalSign
                let cy = anchor.Y + ny * offset * normalSign

                { Bounds = Bounds.create (cx - size.Width * 0.5) (cy - size.Height * 0.5) size.Width size.Height
                  Center = Point.create cx cy }

            let srcLbl = assoc.SourceLabel |> Option.map (fun s -> makeBox s 0.16 1.)
            let midLbl = assoc.CenterLabel |> Option.map (fun s -> makeBox s 0.5 0.)
            let tgtLbl = assoc.TargetLabel |> Option.map (fun s -> makeBox s 0.84 -1.)
            srcLbl, midLbl, tgtLbl

    /// <summary>Routes direct polylines/curves for force, stress and radial layouts, separating parallel multi-edges and self-loops.</summary>
    let routeDirectAssociations
        (eff: EffectiveDiagram)
        (nodes: PositionedNode[])
        (reversedFlags: bool[] option)
        : RoutedAssociation list =
        let m = eff.Associations.Length
        if m = 0 then []
        else
            let srcIdx = Array.zeroCreate<int> m
            let dstIdx = Array.zeroCreate<int> m
#if FABLE_COMPILER
            let pairCounts = Dictionary<uint64, int>()
#else
            let pairCounts = Dictionary<uint64, int>(m)
#endif
            let mutable anyParallel = false
            for e = 0 to m - 1 do
                let a = eff.Associations[e]
                let ui = eff.ReversedIdMap[a.Source.NodeId]
                let vi = eff.ReversedIdMap[a.Target.NodeId]
                srcIdx[e] <- ui
                dstIdx[e] <- vi
                if ui <> vi then
                    let lo, hi = min ui vi, max ui vi
                    let key = (uint64 lo <<< 32) ||| uint64 (uint32 hi)
                    match pairCounts.TryGetValue key with
                    | true, c ->
                        pairCounts[key] <- c + 1
                        anyParallel <- true
                    | _ -> pairCounts.Add(key, 1)

            let lookupPort (node: PositionedNode) (portId: string option) =
                match portId with
                | None -> None
                | Some pid ->
                    if node.Ports.IsEmpty then None
                    else node.Ports |> List.tryFind (fun p -> p.Id = pid) |> Option.map (fun p -> p.Anchor)

            let outArr = Array.zeroCreate<RoutedAssociation> m
#if FABLE_COMPILER
            let pairSeen = if anyParallel then Dictionary<uint64, int>() else Unchecked.defaultof<_>
#else
            let pairSeen = if anyParallel then Dictionary<uint64, int>(m) else Unchecked.defaultof<_>
#endif

            for e = 0 to m - 1 do
                let a = eff.Associations[e]
                let ui, vi = srcIdx[e], dstIdx[e]
                let uNode, vNode = nodes[ui], nodes[vi]
                let rev = match reversedFlags with Some flags -> flags[e] | None -> false
                let hasLabels = a.SourceLabel.IsSome || a.CenterLabel.IsSome || a.TargetLabel.IsSome
                if ui = vi then
                    let b = uNode.Bounds
                    let rx = Bounds.x b + Bounds.width b
                    let ty = Bounds.y b
                    let p0 = lookupPort uNode a.Source.PortId |> Option.defaultValue (Point.create (rx - min 12. (Bounds.width b * 0.25)) ty)
                    let p3 = lookupPort uNode a.Target.PortId |> Option.defaultValue (Point.create rx (ty + min 12. (Bounds.height b * 0.35)))
                    let c1 = Point.create (rx + 22.) (ty - 24.)
                    let c2 = Point.create (rx + 26.) (ty + 18.)
                    let mid = Point.create (rx + 18.) (ty - 4.)
                    let wps = [ p0; mid; p3 ]
                    let path = Path.ofCommands [ MoveTo p0; CubicTo(c1, c2, p3) ]
                    let sLbl, mLbl, tLbl = if hasLabels then placeLabelsOnWaypoints a [| p0; mid; p3 |] else None, None, None
                    outArr[e] <-
                        { Id = a.Id
                          Source = a.Source
                          Target = a.Target
                          Kind = a.Kind
                          Waypoints = wps
                          Path = path
                          ReversedInCycle = rev
                          SourceLabel = sLbl
                          CenterLabel = mLbl
                          TargetLabel = tLbl }
                else
                    let totalParallel, slot =
                        if not anyParallel then 1, 0
                        else
                            let lo, hi = min ui vi, max ui vi
                            let key = (uint64 lo <<< 32) ||| uint64 (uint32 hi)
                            let tot = pairCounts[key]
                            if tot <= 1 then 1, 0
                            else
                                let sl =
                                    match pairSeen.TryGetValue key with
                                    | true, cur -> pairSeen[key] <- cur + 1; cur
                                    | _ -> pairSeen.Add(key, 1); 0
                                tot, sl

                    let rawStart =
                        match a.Source.PortId with
                        | None -> clipRectBoundary uNode.Bounds vNode.Center
                        | Some _ -> lookupPort uNode a.Source.PortId |> Option.defaultValue (clipRectBoundary uNode.Bounds vNode.Center)
                    let rawEnd =
                        match a.Target.PortId with
                        | None -> clipRectBoundary vNode.Bounds uNode.Center
                        | Some _ -> lookupPort vNode a.Target.PortId |> Option.defaultValue (clipRectBoundary vNode.Bounds uNode.Center)

                    if totalParallel <= 1 then
                        let wps = [ rawStart; rawEnd ]
                        let path = Path.ofCommands [ MoveTo rawStart; LineTo rawEnd ]
                        let sLbl, mLbl, tLbl = if hasLabels then placeLabelsOnWaypoints a [| rawStart; rawEnd |] else None, None, None
                        outArr[e] <-
                            { Id = a.Id
                              Source = a.Source
                              Target = a.Target
                              Kind = a.Kind
                              Waypoints = wps
                              Path = path
                              ReversedInCycle = rev
                              SourceLabel = sLbl
                              CenterLabel = mLbl
                              TargetLabel = tLbl }
                    else
                        let offsetIndex = float slot - float (totalParallel - 1) * 0.5
                        let dx, dy = rawEnd.X - rawStart.X, rawEnd.Y - rawStart.Y
                        let dist = sqrt (dx * dx + dy * dy)
                        let nx, ny = if dist <= 1e-9 then 0., -1. else -dy / dist, dx / dist
                        // eff.Nodes is sorted by ordinal Id, so ui <= vi <=> String.CompareOrdinal(s, t) <= 0!
                        let signFlip = if ui <= vi then 1. else -1.
                        let bend = offsetIndex * 18. * signFlip
                        let ctrl = Point.create ((rawStart.X + rawEnd.X) * 0.5 + nx * bend) ((rawStart.Y + rawEnd.Y) * 0.5 + ny * bend)
                        let midOnQuad = Point.create (0.25 * rawStart.X + 0.5 * ctrl.X + 0.25 * rawEnd.X) (0.25 * rawStart.Y + 0.5 * ctrl.Y + 0.25 * rawEnd.Y)
                        let wps = [ rawStart; midOnQuad; rawEnd ]
                        let path = Path.ofCommands [ MoveTo rawStart; QuadraticTo(ctrl, rawEnd) ]
                        let sLbl, mLbl, tLbl = if hasLabels then placeLabelsOnWaypoints a [| rawStart; midOnQuad; rawEnd |] else None, None, None
                        outArr[e] <-
                            { Id = a.Id
                              Source = a.Source
                              Target = a.Target
                              Kind = a.Kind
                              Waypoints = wps
                              Path = path
                              ReversedInCycle = rev
                              SourceLabel = sLbl
                              CenterLabel = mLbl
                              TargetLabel = tLbl }

            let mutable res = []
            for e = m - 1 downto 0 do
                res <- outArr[e] :: res
            res

    /// <summary>Computes the enclosing <c>Bounds</c> of nodes, groups, route waypoints and labels.</summary>
    let computeDiagramBounds
        (fallback: Bounds)
        (nodes: PositionedNode list)
        (groups: PositionedGroup list)
        (assocs: RoutedAssociation list)
        : Bounds =
        let mutable hasAny = false
        let mutable minX = infinity
        let mutable minY = infinity
        let mutable maxX = -infinity
        let mutable maxY = -infinity
        let inline includeBox (b: Bounds) =
            let x0 = Bounds.x b
            let y0 = Bounds.y b
            let x1 = x0 + Bounds.width b
            let y1 = y0 + Bounds.height b
            hasAny <- true
            if x0 < minX then minX <- x0
            if y0 < minY then minY <- y0
            if x1 > maxX then maxX <- x1
            if y1 > maxY then maxY <- y1
        let inline includePt (p: Point) =
            hasAny <- true
            if p.X < minX then minX <- p.X
            if p.Y < minY then minY <- p.Y
            if p.X > maxX then maxX <- p.X
            if p.Y > maxY then maxY <- p.Y
        for n in nodes do includeBox n.Bounds
        for g in groups do includeBox g.Bounds
        for a in assocs do
            for wp in a.Waypoints do includePt wp
            match a.SourceLabel with Some l -> includeBox l.Bounds | None -> ()
            match a.CenterLabel with Some l -> includeBox l.Bounds | None -> ()
            match a.TargetLabel with Some l -> includeBox l.Bounds | None -> ()
        if hasAny then Bounds.create minX minY (maxX - minX) (maxY - minY) else fallback

    /// <summary>Translates an entire <c>DiagramLayout2D</c> by <c>(dx, dy)</c>.</summary>
    let translateLayout (dx: float) (dy: float) (layout: DiagramLayout2D) : DiagramLayout2D =
        if dx = 0. && dy = 0. then layout
        else
            let shiftPt (p: Point) = Point.create (p.X + dx) (p.Y + dy)
            let shiftBox (b: Bounds) = Bounds.create (Bounds.x b + dx) (Bounds.y b + dy) (Bounds.width b) (Bounds.height b)
            let shiftPath (p: Path) =
                Path.commands p
                |> List.map (function
                    | MoveTo a -> MoveTo(shiftPt a)
                    | LineTo a -> LineTo(shiftPt a)
                    | QuadraticTo(a, b) -> QuadraticTo(shiftPt a, shiftPt b)
                    | CubicTo(a, b, c) -> CubicTo(shiftPt a, shiftPt b, shiftPt c)
                    | ArcTo(rx, ry, rot, lg, cw, d) -> ArcTo(rx, ry, rot, lg, cw, shiftPt d)
                    | Close -> Close)
                |> Path.ofCommands
            let shiftLbl (l: PositionedLabel) = { Bounds = shiftBox l.Bounds; Center = shiftPt l.Center }
            let nodes =
                layout.Nodes
                |> List.map (fun n ->
                    { n with
                        Bounds = shiftBox n.Bounds
                        Center = shiftPt n.Center
                        Ports = n.Ports |> List.map (fun p -> { p with Anchor = shiftPt p.Anchor }) })
            let groups =
                layout.Groups
                |> List.map (fun g -> { g with Bounds = shiftBox g.Bounds; InnerBounds = shiftBox g.InnerBounds })
            let assocs =
                layout.Associations
                |> List.map (fun a ->
                    { a with
                        Waypoints = a.Waypoints |> List.map shiftPt
                        Path = shiftPath a.Path
                        SourceLabel = a.SourceLabel |> Option.map shiftLbl
                        CenterLabel = a.CenterLabel |> Option.map shiftLbl
                        TargetLabel = a.TargetLabel |> Option.map shiftLbl })
            { Bounds = shiftBox layout.Bounds; Nodes = nodes; Groups = groups; Associations = assocs }

/// <summary>Backbone spanning-tree extraction policy for general directed/undirected graphs (used by Radial, H3 and Walrus engines).</summary>
[<RequireQualifiedAccess>]
type SpanningTreeStrategy =
    /// <summary>Breadth-first minimum-hop tree, preferring forward directed associations before undirected fallback edges.</summary>
    | Bfs
    /// <summary>Maximum-weight Prim spanning tree prioritizing high-weight structural associations.</summary>
    | MaxWeight
    /// <summary>Shortest weighted hop-distance Dijkstra arborescence.</summary>
    | MinDepth

/// <summary>Extracted spanning forest separating structural backbone tree associations from non-tree cross-links.</summary>
type SpanningForest =
    { /// <summary>Ordered root node IDs (one per connected component).</summary>
      Roots: string list
      /// <summary>Maps every node ID to its parent node ID (<c>None</c> for roots).</summary>
      ParentOf: Map<string, string option>
      /// <summary>Maps every node ID to its hop depth from its component root.</summary>
      DepthOf: Map<string, int>
      /// <summary>Ordered child node IDs for every node ID.</summary>
      ChildrenOf: Map<string, string list>
      /// <summary>Association IDs selected into the spanning forest backbone.</summary>
      TreeAssociationIds: Set<string>
      /// <summary>Association IDs not in the spanning backbone (cross-links, back-edges, self-loops and parallel edges).</summary>
      CrossAssociationIds: Set<string> }

/// <summary>Extracts rooted spanning trees and classifies backbone vs. cross-link associations over any <c>DiagramGraph</c>.</summary>
[<RequireQualifiedAccess>]
module SpanningTree =
    /// <summary>Zero-Map/Set index-space spanning forest extractor returning <c>(rootIndices, parentIdx, childrenIdx, depthArr, isTreeAssoc)</c>.</summary>
    let internal extractIndexed
        (strategy: SpanningTreeStrategy)
        (preferredRoot: string option)
        (eff: EffectiveDiagram)
        (csr: CsrGraph)
        : int[] * int[] * int[][] * int[] * bool[] =
        let n = csr.NodeCount
        let m = csr.EdgeCount
        if n = 0 then
            [||], [||], [||], [||], [||]
        else
            let visited = Array.zeroCreate<bool> n
            let parentIdx = Array.create n -1
            let depthArr = Array.zeroCreate<int> n
            let isTreeAssoc = Array.zeroCreate<bool> m
            let roots = ResizeArray<int>()

            // Candidate root priority: preferredRoot first, then InitialState, then highest (outDeg - inDeg), then ordinal index.
            // Pack (-score <<< 32) ||| uint32 u into int64 so primitive Array.Sort preserves exact tie-breaking with zero delegate allocations!
            let packedPriority = Array.zeroCreate<int64> n
            for u = 0 to n - 1 do
                let outD = csr.OutOffsets[u + 1] - csr.OutOffsets[u]
                let inD = csr.InOffsets[u + 1] - csr.InOffsets[u]
                let kindBonus =
                    match eff.Nodes[u].Kind with
                    | NodeKind.InitialState -> 1_000_000
                    | NodeKind.FinalState -> -100_000
                    | _ -> (if inD = 0 && outD > 0 then 50_000 else 0)
                let sc = kindBonus + (outD - inD) * 16 + outD
                packedPriority[u] <- ((-int64 sc) <<< 32) ||| int64 (uint32 u)
            Array.Sort(packedPriority)

            let prefIdx =
                match preferredRoot with
                | Some id ->
                    match eff.ReversedIdMap.TryGetValue id with
                    | true, idx -> idx
                    | _ -> -1
                | None -> -1

            let bfsQueue = if strategy = SpanningTreeStrategy.Bfs then Array.zeroCreate<int> n else [||]

            let runFromRoot (candidate: int) =
                if not visited[candidate] then
                    roots.Add candidate
                    match strategy with
                    | SpanningTreeStrategy.Bfs ->
                        visited[candidate] <- true
                        depthArr[candidate] <- 0
                        let mutable head = 0
                        let mutable tail = 0
                        bfsQueue[tail] <- candidate
                        tail <- tail + 1
                        while head < tail do
                            let u = bfsQueue[head]
                            head <- head + 1
                            let nextD = depthArr[u] + 1
                            // First pass: forward outgoing associations
                            for idx = csr.OutOffsets[u] to csr.OutOffsets[u + 1] - 1 do
                                let e = csr.OutEdges[idx]
                                let v = csr.Dst[e]
                                if not visited[v] then
                                    visited[v] <- true
                                    parentIdx[v] <- u
                                    depthArr[v] <- nextD
                                    isTreeAssoc[e] <- true
                                    bfsQueue[tail] <- v
                                    tail <- tail + 1
                            // Second pass: incoming associations treated undirected so weakly connected nodes attach
                            for idx = csr.InOffsets[u] to csr.InOffsets[u + 1] - 1 do
                                let e = csr.InEdges[idx]
                                let v = csr.Src[e]
                                if not visited[v] then
                                    visited[v] <- true
                                    parentIdx[v] <- u
                                    depthArr[v] <- nextD
                                    isTreeAssoc[e] <- true
                                    bfsQueue[tail] <- v
                                    tail <- tail + 1
                    | SpanningTreeStrategy.MaxWeight
                    | SpanningTreeStrategy.MinDepth ->
#if FABLE_COMPILER
                        let pq = PriorityQueue<struct(int * int * int * int), float>()
#else
                        let pq = System.Collections.Generic.PriorityQueue<struct(int * int * int * int), float>()
#endif
                        visited[candidate] <- true
                        depthArr[candidate] <- 0
                        let pushNeighbors u =
                            for idx = csr.OutOffsets[u] to csr.OutOffsets[u + 1] - 1 do
                                let e = csr.OutEdges[idx]
                                let v = csr.Dst[e]
                                if not visited[v] then
                                    let pri =
                                        match strategy with
                                        | SpanningTreeStrategy.MaxWeight -> -csr.Weight[e]
                                        | _ -> float (depthArr[u] + 1) + 1. / (1. + csr.Weight[e])
                                    pq.Enqueue(struct(v, u, e, depthArr[u] + 1), pri)
                            for idx = csr.InOffsets[u] to csr.InOffsets[u + 1] - 1 do
                                let e = csr.InEdges[idx]
                                let v = csr.Src[e]
                                if not visited[v] then
                                    let pri =
                                        match strategy with
                                        | SpanningTreeStrategy.MaxWeight -> -csr.Weight[e] * 0.85
                                        | _ -> float (depthArr[u] + 1) + 1.25 / (1. + csr.Weight[e])
                                    pq.Enqueue(struct(v, u, e, depthArr[u] + 1), pri)
                        pushNeighbors candidate
                        while pq.Count > 0 do
                            let struct(v, p, e, d) = pq.Dequeue()
                            if not visited[v] then
                                visited[v] <- true
                                parentIdx[v] <- p
                                depthArr[v] <- d
                                isTreeAssoc[e] <- true
                                pushNeighbors v

            if prefIdx >= 0 then runFromRoot prefIdx
            for k = 0 to n - 1 do
                let u = int (uint32 packedPriority[k])
                if not visited[u] then runFromRoot u

            let childDeg = Array.zeroCreate<int> n
            for i = 0 to n - 1 do
                let p = parentIdx[i]
                if p >= 0 then childDeg[p] <- childDeg[p] + 1
            let childrenIdx = Array.init n (fun i -> if childDeg[i] = 0 then [||] else Array.zeroCreate<int> childDeg[i])
            let childCur = Array.zeroCreate<int> n
            for i = 0 to n - 1 do
                let p = parentIdx[i]
                if p >= 0 then
                    let c = childCur[p]
                    childrenIdx[p][c] <- i
                    childCur[p] <- c + 1

            roots.ToArray(), parentIdx, childrenIdx, depthArr, isTreeAssoc

    /// <summary>Extracts a spanning forest from <c>graph</c> (resolving collapsed groups), optionally starting at <c>preferredRoot</c>.</summary>
    let extract (strategy: SpanningTreeStrategy) (preferredRoot: string option) (graph: DiagramGraph) : SpanningForest =
        let eff = DiagramGraph.effective graph
        let csr = GraphKernels.buildCsr eff
        let n = csr.NodeCount
        if n = 0 then
            { Roots = []
              ParentOf = Map.empty
              DepthOf = Map.empty
              ChildrenOf = Map.empty
              TreeAssociationIds = Set.empty
              CrossAssociationIds = Set.empty }
        else
            let rootArr, parentIdx, childrenIdx, depthArr, isTreeAssoc =
                extractIndexed strategy preferredRoot eff csr

            let parentMap =
                [ for i in 0 .. n - 1 ->
                    eff.Nodes[i].Id, (if parentIdx[i] < 0 then None else Some eff.Nodes[parentIdx[i]].Id) ]
                |> Map.ofList
            let depthMap = [ for i in 0 .. n - 1 -> eff.Nodes[i].Id, depthArr[i] ] |> Map.ofList
            let childMap =
                [ for i in 0 .. n - 1 ->
                    eff.Nodes[i].Id, (childrenIdx[i] |> Array.map (fun ci -> eff.Nodes[ci].Id) |> Array.toList) ]
                |> Map.ofList
            let treeIds = ResizeArray<string>()
            let crossIds = ResizeArray<string>()
            for e = 0 to eff.Associations.Length - 1 do
                if isTreeAssoc[e] then treeIds.Add eff.Associations[e].Id
                else crossIds.Add eff.Associations[e].Id

            { Roots = rootArr |> Array.map (fun i -> eff.Nodes[i].Id) |> Array.toList
              ParentOf = parentMap
              DepthOf = depthMap
              ChildrenOf = childMap
              TreeAssociationIds = Set.ofSeq treeIds
              CrossAssociationIds = Set.ofSeq crossIds }
