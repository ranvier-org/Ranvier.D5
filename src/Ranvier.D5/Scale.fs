namespace Ranvier.D5

open System

/// <summary>An immutable numeric mapping with a reversible domain transform.</summary>
type Continuous = private {
    Domain: float * float
    Range: float * float
    ForwardA: float
    ForwardB: float
    ForwardSpan: float
    RangeSpan: float
    Forward: float -> float
    Backward: float -> float
    Accepts: float -> bool
    IsLinear: bool
    Clamped: bool
}

/// <summary>Immutable, strictly monotone domain and range knots of equal count, created by Scale.piecewise; mapping interpolates linearly between knots and is reversible.</summary>
type Piecewise = private { Knots:float array; Outputs:float array }

/// <summary>Immutable category positions and a shared band width, created by Scale.band or Scale.point.</summary>
type Band<'Key when 'Key: comparison> = private { Keys: 'Key array; Positions: Map<'Key,float>; Width: float }

/// <summary>UTC calendar units used to align ticks.</summary>
[<RequireQualifiedAccess>]
type TimeInterval = Second | Minute | Hour | Day | Week | Month | Year

/// <summary>A UTC time mapping; inversion rounds to the nearest millisecond.</summary>
type TimeScale = private { Numeric: Continuous; First: DateTimeOffset; Last: DateTimeOffset }

/// <summary>Immutable scales. Constructors reject invalid configuration; tryMap omits invalid observations.</summary>
[<RequireQualifiedAccess>]
module Scale =
    let private createCore isLinear forward backward accepts domain range =
        Check.interval "domain" domain
        Check.interval "range" range
        let a, b = domain
        let c, d = range
        if not (accepts a && accepts b) then invalidArg "domain" "Domain is outside the transform."
        let fa, fb = forward a, forward b
        Check.interval "domain" (fa, fb)
        { Domain = domain
          Range = range
          ForwardA = fa
          ForwardB = fb
          ForwardSpan = fb - fa
          RangeSpan = d - c
          Forward = forward
          Backward = backward
          Accepts = accepts
          IsLinear = isLinear
          Clamped = false }

    let private create forward backward accepts domain range =
        createCore false forward backward accepts domain range

    /// <summary>Maps a finite numeric domain to a finite numeric range.</summary>
    let linear domain range = createCore true id id (fun _ -> true) domain range

    /// <summary>Returns a copy that clamps mapping and inversion to the configured intervals.</summary>
    let clamp enabled scale = { scale with Clamped = enabled }

    let inline private lerpWithSpan c d span t =
        if t = 1. then d
        elif t = 0. then c
        else
            let value = c + span * t
            if Double.IsFinite value then value else c * (1. - t) + d * t

    let inline private tryMapV (scale: Continuous) (value: float) : float voption =
        if not (Double.IsFinite value) then ValueNone
        elif scale.IsLinear then
            let a, _ = scale.Domain
            let c, d = scale.Range
            let rawT = if scale.ForwardSpan = 0. then 0.5 else (value - a) / scale.ForwardSpan
            let t = if scale.Clamped then Math.Clamp(rawT, 0., 1.) else rawT
            let result = lerpWithSpan c d scale.RangeSpan t
            if Double.IsFinite result then ValueSome result else ValueNone
        elif not (scale.Accepts value) then ValueNone
        else
            let c, d = scale.Range
            let fv = scale.Forward value
            let rawT = if scale.ForwardSpan = 0. then 0.5 else (fv - scale.ForwardA) / scale.ForwardSpan
            let t = if scale.Clamped then Math.Clamp(rawT, 0., 1.) else rawT
            let result = lerpWithSpan c d scale.RangeSpan t
            if Double.IsFinite result then ValueSome result else ValueNone

    /// <summary>Returns None for non-finite or transform-invalid observations, including arithmetic overflow.</summary>
    let tryMap scale value =
        match tryMapV scale value with
        | ValueSome result -> Some result
        | ValueNone -> None

    /// <summary>Maps an observation; rejects invalid observations with ArgumentException.</summary>
    let map scale value =
        match tryMapV scale value with
        | ValueSome result -> result
        | ValueNone -> invalidArg "value" "Observation cannot be mapped to a finite value."

    /// <summary>Inverts a range value; a constant range maps to the transformed domain midpoint.</summary>
    let invert scale value =
        Check.finite "value" value
        let c, _ = scale.Range
        let rawT = if scale.RangeSpan = 0. then 0.5 else (value - c) / scale.RangeSpan
        let t = if scale.Clamped then Math.Clamp(rawT, 0., 1.) else rawT
        let interpolated = lerpWithSpan scale.ForwardA scale.ForwardB scale.ForwardSpan t
        let result = if scale.IsLinear then interpolated else scale.Backward interpolated
        Check.finite "value" result
        result

    /// <summary>Creates a logarithmic scale; domain endpoints must be nonzero and have the same sign.</summary>
    let log basis ((a,b) as domain) range =
        Check.interval "domain" domain
        Check.positive "basis" basis
        if basis = 1. then invalidArg "basis" "Logarithm base cannot be one."
        if a = 0. || b = 0. || Math.Sign a <> Math.Sign b then invalidArg "domain" "Log domain must have one nonzero sign."
        let sign = if a < 0. then -1. else 1.
        create (fun x -> sign * Math.Log(abs x, basis)) (fun x -> sign * Math.Pow(basis,sign*x))
            (fun x -> x*sign > 0.) domain range

    /// <summary>Creates a sign-preserving power scale with a positive exponent.</summary>
    let power exponent domain range =
        Check.positive "exponent" exponent
        let signedPow power x = if x < 0. then -Math.Pow(-x,power) else Math.Pow(x,power)
        create (signedPow exponent) (signedPow (1./exponent)) (fun _ -> true) domain range

    /// <summary>Creates a sign-preserving square-root scale; equivalent to <c>power 0.5</c>.</summary>
    let sqrt domain range = power 0.5 domain range

    /// <summary>Creates a reversible piecewise scale with strictly monotone domains and ranges.</summary>
    let piecewise domain range =
        let check name values =
            let a=List.toArray values
            if a.Length<2 then invalidArg name "At least two knots required."
            a |> Array.iter (Check.finite name)
            let ascending=a[1]>a[0]
            for i in 1..a.Length-1 do
                if (if ascending then a[i]<=a[i-1] else a[i]>=a[i-1]) then invalidArg name "Knots must be strictly monotone."
                Check.interval name (a[i-1],a[i])
            a
        let d,r=check "domain" domain,check "range" range
        if d.Length<>r.Length then invalidArg "range" "Knot counts differ."
        {Knots=d;Outputs=r}

    let private piecewiseValue (domain:float array) (range:float array) value =
        Check.finite "value" value
        let ascending=domain[1]>domain[0]
        let mutable lo=0
        let mutable hi=domain.Length
        while lo<hi do
            let mid=lo+(hi-lo)/2
            if (if ascending then domain[mid]<=value else domain[mid]>=value) then lo<-mid+1 else hi<-mid
        let i=max 0 (min (domain.Length-2) (lo-1))
        let result=Check.lerp range[i] range[i+1] ((value-domain[i])/(domain[i+1]-domain[i]))
        Check.finite "value" result
        result

    /// <summary>Maps a value by linear interpolation between the enclosing domain knots, extrapolating from the end segments. Raises
    /// ArgumentException for a non-finite value or result.</summary>
    let piecewiseMap scale value = piecewiseValue scale.Knots scale.Outputs value
    /// <summary>Maps a range value back to the domain by linear interpolation between the enclosing range knots, extrapolating from the end segments.
    /// Raises ArgumentException for a non-finite value or result.</summary>
    let piecewiseInvert scale value = piecewiseValue scale.Outputs scale.Knots value

    /// <summary>Creates a symmetric logarithmic scale with a positive linear-region constant.</summary>
    let symlog constant domain range =
        Check.positive "constant" constant
        let forward (x: float) = float (Math.Sign x) * Double.LogP1(abs x/constant)
        let backward (x: float) = float (Math.Sign x) * Double.ExpM1(abs x) * constant
        create forward backward (fun _ -> true) domain range

    let private tickStep lo hi count =
        let raw = (hi - lo) / float count

        if raw = 0. then
            0.
        else
            let unit = Math.Pow(10., floor (Math.Log10 raw))

            if unit = 0. then
                0.
            else
                let error = raw / unit

                let factor =
                    if error >= Math.Sqrt 50. then 10.
                    elif error >= Math.Sqrt 10. then 5.
                    elif error >= Math.Sqrt 2. then 2.
                    else 1.

                let step = factor * unit
                Check.positive "domain" step
                step

    /// <summary>Returns approximately count nice numeric ticks in domain order, bounded to 10,001 ticks.</summary>
    let ticks count scale =
        if count <= 0 then []
        elif count > 10000 then invalidArg "count" "Tick count cannot exceed 10,000."
        else
            let a,b = scale.Domain
            if a=b then [a]
            else
                let lo,hi = min a b,max a b
                let step = tickStep lo hi count
                if step = 0. then [a;b]
                else
                    let first,last = ceil (lo/step), floor (hi/step)
                    let number = last-first
                    if not (Double.IsFinite number) || number > 10000. then invalidArg "domain" "Tick range exceeds the bounded capacity."
                    let values = [for i in 0..int number -> (first+float i)*step]
                    if a>b then List.rev values else values

    /// <summary>Logarithmic ticks, including integer-base minor ticks for short spans; bounded to 10,001 values.</summary>
    let logTicks basis count scale =
        Check.positive "basis" basis
        if basis<=1. then invalidArg "basis" "Tick base must exceed one."
        if count<=0 then [] else
        if count>10000 then invalidArg "count" "Tick count exceeds capacity."
        let a,b=scale.Domain
        if a=0. || b=0. || Math.Sign a<>Math.Sign b then invalidArg "scale" "Log ticks require one nonzero sign."
        let lo,hi=min (abs a) (abs b),max (abs a) (abs b)
        let start,finish=Math.Log(lo,basis),Math.Log(hi,basis)
        let values =
            if basis=floor basis && basis<=100. && finish-start<float count then
                [for exponent in int(floor start)..int(ceil finish) do
                    let power=Math.Pow(basis,float exponent)
                    for k in 1..int basis-1 do
                        let v=float k*power
                        if v>=lo && v<=hi && Double.IsFinite v then yield v]
            else ticks count (linear (start,finish) (0.,1.)) |> List.map (fun exponent -> Math.Pow(basis,exponent))
        let values=if values.Length<2 && lo<hi then ticks count (linear (lo,hi) (0.,1.)) else values
        if values.Length>10001 then invalidArg "scale" "Tick capacity exceeded."
        let values=values |> List.map (fun v -> if a<0. then -v else v) |> List.sort
        if a>b then List.rev values else values

    /// <summary>Expands a numeric domain to nice tick boundaries while preserving direction.</summary>
    let nice count scale =
        if count <= 0 then
            scale
        else
            if count > 10000 then
                invalidArg "count" "Tick count exceeds capacity."

            let a, b = scale.Domain
            let lo, hi = min a b, max a b
            let step = tickStep lo hi count

            if step = 0. then
                scale
            else
                let endpoint original quotient direction encloses =
                    let rounded = quotient * step

                    let v =
                        if encloses rounded original then
                            rounded
                        else
                            (quotient + direction) * step

                    if
                        Double.IsFinite v
                        && encloses v original
                        && scale.Accepts v
                        && Double.IsFinite(scale.Forward v)
                    then
                        v
                    else
                        original

                let low = endpoint lo (floor (lo / step)) -1. (<=)
                let high = endpoint hi (ceil (hi / step)) 1. (>=)
                let domain = if a <= b then low, high else high, low

                if
                    not (
                        Double.IsFinite(high - low)
                        && Double.IsFinite(scale.Forward high - scale.Forward low)
                    )
                then
                    scale
                else
                    let candidate =
                        createCore scale.IsLinear scale.Forward scale.Backward scale.Accepts domain scale.Range

                    { candidate with
                        Clamped = scale.Clamped }

    let private categories domain =
        Check.unique "domain" id domain
        domain |> List.toArray

    /// <summary>Creates evenly spaced bands; inner padding is in [0,1], outer padding is nonnegative.</summary>
    let band domain (start,finish) inner outer =
        Check.interval "range" (start,finish)
        Check.finite "inner" inner
        Check.finite "outer" outer
        if inner<0. || inner>1. || outer<0. then invalidArg "padding" "Invalid band padding."
        let keys = categories domain
        let lo,hi = min start finish,max start finish
        let step = (hi-lo)/max 1. (float keys.Length-inner+2.*outer)
        let width = step*(1.-inner)
        let offset = lo + ((hi-lo)-step*(float keys.Length-inner))/2.
        let positions =
            keys |> Array.mapi (fun i key ->
                let index = if finish<start then keys.Length-1-i else i
                key, offset+float index*step) |> Map.ofArray
        { Keys=keys; Positions=positions; Width=width }

    /// <summary>Creates centered point positions; padding is the number of half-steps outside the endpoints.</summary>
    let point domain range padding = band domain range 1. padding

    /// <summary>Returns the left edge of a category band, or None for an unknown category.</summary>
    let bandPosition band key = Map.tryFind key band.Positions

    /// <summary>Returns the positive width of a band; point scales have zero width.</summary>
    let bandwidth band = band.Width

    /// <summary>Returns the ordered category keys of a band or point scale.</summary>
    let bandCategories (band: Band<'Key>) : 'Key list = Array.toList band.Keys

    /// <summary>Creates a fixed ordinal domain, cycling the range; unknown categories return None.</summary>
    let ordinal domain range =
        let keys = categories domain
        let values = List.toArray range
        if values.Length=0 then invalidArg "range" "An ordinal range cannot be empty."
        let mapping = keys |> Array.mapi (fun i key -> key,values[i%values.Length]) |> Map.ofArray
        fun key -> Map.tryFind key mapping

    /// <summary>Creates right-inclusive threshold selection with exactly one more output than boundaries.</summary>
    let threshold boundaries range =
        let edges,values = List.toArray boundaries,List.toArray range
        if values.Length <> edges.Length+1 then invalidArg "range" "Expected one output per threshold interval."
        edges |> Array.iter (Check.finite "boundaries")
        for i in 1..edges.Length-1 do
            if edges[i]<=edges[i-1] then invalidArg "boundaries" "Thresholds must increase strictly."
        fun value -> if Double.IsFinite value then Some values[Data.bisectRight edges value] else None

    /// <summary>Returns every interval mapped to an output; None denotes an unbounded endpoint.</summary>
    let invertExtent boundaries range output =
        threshold boundaries range |> ignore
        let edges=List.toArray boundaries
        range |> List.indexed |> List.choose (fun (i,value) ->
            if value=output then Some((if i=0 then None else Some edges[i-1]),(if i=edges.Length then None else Some edges[i])) else None)

    /// <summary>Divides an ascending domain into equal intervals; finite outliers clamp to the first or last output.</summary>
    let quantize (a,b) range =
        Check.interval "domain" (a,b)
        if a>=b then invalidArg "domain" "Quantize domain must increase."
        if List.isEmpty range then invalidArg "range" "Range cannot be empty."
        let n = List.length range
        threshold [for i in 1..n-1 -> Check.lerp a b (float i/float n)] range

    /// <summary>Divides finite samples at empirical quantiles; repeated quantiles select the rightmost interval.</summary>
    let quantile samples range =
        let values = List.toArray range
        if values.Length=0 then invalidArg "range" "Range cannot be empty."
        let sample = Quickselect.copyFinite samples
        if sample.Length=0 then invalidArg "samples" "At least one finite sample is required."
        Array.Sort sample
        let interp p =
            let pos = p * float (sample.Length - 1)
            let lo = int (floor pos)
            let hi = min (lo + 1) (sample.Length - 1)
            Check.lerp sample[lo] sample[hi] (pos - float lo)
        let edges = [|for i in 1..values.Length-1 -> interp (float i/float values.Length)|]
        fun value -> if Double.IsFinite value then Some values[Data.bisectRight edges value] else None

    /// <summary>Maps a numeric domain through a caller-supplied interpolator; values extrapolate.</summary>
    let sequential domain interpolate =
        let scale = linear domain (0.,1.)
        fun value ->
            match tryMapV scale value with
            | ValueSome t -> Some(interpolate t)
            | ValueNone -> None

    /// <summary>Maps an ascending three-point domain to progress 0, 0.5 and 1 for a caller-supplied interpolator.</summary>
    let diverging (a,middle,b) interpolate =
        Check.interval "domain" (a,b)
        Check.finite "middle" middle
        if not (a<middle && middle<b) then invalidArg "domain" "Diverging domain must increase strictly."
        let lower,upper = linear (a,middle) (0.,0.5),linear (middle,b) (0.5,1.)
        fun value ->
            match tryMapV (if value<=middle then lower else upper) value with
            | ValueSome t -> Some(interpolate t)
            | ValueNone -> None

    /// <summary>Creates a UTC scale using millisecond precision and immutable endpoint values.</summary>
    let utcTime (first:DateTimeOffset,last:DateTimeOffset) range =
        { Numeric=linear (float(first.ToUnixTimeMilliseconds()),float(last.ToUnixTimeMilliseconds())) range
          First=first.ToUniversalTime(); Last=last.ToUniversalTime() }

    /// <summary>Maps an instant to the configured numeric range.</summary>
    let timeMap scale (value:DateTimeOffset) = map scale.Numeric (float(value.ToUnixTimeMilliseconds()))

    /// <summary>Inverts to a UTC instant, rounded to the nearest millisecond.</summary>
    let timeInvert scale value =
        let milliseconds = invert scale.Numeric value |> Math.Round
        if milliseconds < -62135596800000. || milliseconds > 253402300799999. then invalidArg "value" "Instant exceeds DateTimeOffset range."
        DateTimeOffset.FromUnixTimeMilliseconds(int64 milliseconds)

    /// <summary>Produces UTC calendar-aligned ticks, including exact endpoints and preserving domain direction.</summary>
    let timeTicks interval scale =
        let first,last = min scale.First scale.Last,max scale.First scale.Last
        let at y m d h minute second = DateTimeOffset(y,m,d,h,minute,second,TimeSpan.Zero)
        let floorTime =
            match interval with
            | TimeInterval.Second -> at first.Year first.Month first.Day first.Hour first.Minute first.Second
            | TimeInterval.Minute -> at first.Year first.Month first.Day first.Hour first.Minute 0
            | TimeInterval.Hour -> at first.Year first.Month first.Day first.Hour 0 0
            | TimeInterval.Day -> at first.Year first.Month first.Day 0 0 0
            | TimeInterval.Week -> (at first.Year first.Month first.Day 0 0 0).AddDays(-float ((int first.DayOfWeek+6)%7))
            | TimeInterval.Month -> at first.Year first.Month 1 0 0 0
            | TimeInterval.Year -> at first.Year 1 1 0 0 0
        let advance (value:DateTimeOffset) =
            match interval with
            | TimeInterval.Second -> value.AddSeconds 1.
            | TimeInterval.Minute -> value.AddMinutes 1.
            | TimeInterval.Hour -> value.AddHours 1.
            | TimeInterval.Day -> value.AddDays 1.
            | TimeInterval.Week -> value.AddDays 7.
            | TimeInterval.Month -> value.AddMonths 1
            | TimeInterval.Year -> value.AddYears 1
        let result = ResizeArray<_>()
        let mutable current = floorTime
        let mutable finished = false
        while current<=last && not finished do
            if current>=first then result.Add current
            if result.Count>10000 then invalidArg "interval" "Time tick count exceeds 10,000."
            try current <- advance current
            with :? ArgumentOutOfRangeException -> finished <- true
        let values = Data.resizeToList result
        if scale.First>scale.Last then List.rev values else values
