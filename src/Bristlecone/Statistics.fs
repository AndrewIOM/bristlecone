namespace Bristlecone.Statistics

/// <summary>Statistics returned during n-step ahead analysis</summary>
type NStepStatistics = { RMSE: float }

module Distributions =

    open MathNet.Numerics.LinearAlgebra

    [<RequireQualifiedAccess>]
    module ContinuousUniform =

        let draw<[<Measure>] 'u> random (min: float<'u>) (max: float<'u>) : unit -> float<'u> =
            let min, max =
                Bristlecone.Units.removeUnitFromFloat min, Bristlecone.Units.removeUnitFromFloat max

            let distribution =
                MathNet.Numerics.Distributions.ContinuousUniform(min, max, random)

            fun () -> distribution.Sample() |> LanguagePrimitives.FloatWithMeasure<'u>

    [<RequireQualifiedAccess>]
    module DiscreteUniform =

        let draw<[<Measure>] 'u> random (min: int<'u>) (max: int<'u>) : unit -> int<'u> =
            let min, max =
                Bristlecone.Units.removeUnitFromInt min, Bristlecone.Units.removeUnitFromInt max

            let distribution = MathNet.Numerics.Distributions.DiscreteUniform(min, max, random)

            fun () -> distribution.Sample() |> LanguagePrimitives.Int32WithMeasure<'u>

    [<RequireQualifiedAccess>]
    module Normal =

        /// Unit-generic normal draw
        let draw<[<Measure>] 'u> (random: System.Random) (mean: float<'u>) (stdev: float<'u>) : unit -> float<'u> =

            // Strip units for MathNet
            let meanF = float mean
            let stdevF = float stdev

            let distribution = MathNet.Numerics.Distributions.Normal(meanF, stdevF, random)

            // Return a function that samples and reapplies the unit
            fun () ->
                let sample = distribution.Sample()
                LanguagePrimitives.FloatWithMeasure<'u> sample


    [<RequireQualifiedAccess>]
    module MultivariateNormal =

        // Helpers to strip/apply units for matrices
        let private stripUnitsM (m: Matrix<float<'u>>) : Matrix<float> = m.Map float

        let private applyUnitsM<[<Measure>] 'u> (m: Matrix<float>) : Matrix<float<'u>> =
            m.Map LanguagePrimitives.FloatWithMeasure<'u>

        /// Compute factor A such that A * A^T = cov
        let private factorFromCov<[<Measure>] 'u> (cov: Matrix<float<'u^2>>) : Matrix<float<'u>> =

            let covF = stripUnitsM cov

            let factorF =
                if covF.Determinant() = 0.0 then
                    let svd = covF.Svd(true)
                    let u, d = svd.U, svd.W
                    let sqrtD = d.Map(fun x -> if x > 0.0 then sqrt x else 0.0)
                    (sqrtD * u.Transpose()).QR().R.Transpose()
                else
                    covF.Cholesky().Factor

            applyUnitsM<'u> factorF

        /// Unit-generic multivariate normal sampler
        let sample<[<Measure>] 'u> (cov: Matrix<float<'u^2>>) (random: System.Random) : unit -> Vector<float<'u>> =

            let factor = factorFromCov<'u> cov
            let dim = cov.ColumnCount

            fun () ->
                // Use unit-generic Normal.draw to get each component
                let stdDraw =
                    Normal.draw
                        random
                        (LanguagePrimitives.FloatWithMeasure<'u> 0.)
                        (LanguagePrimitives.FloatWithMeasure<'u> 1.)

                let z = Array.init dim (fun _ -> stdDraw ()) |> vector
                factor * z


    [<RequireQualifiedAccess>]
    module Cauchy =

        /// Unit-generic Cauchy draw
        let draw<[<Measure>] 'u> (random: System.Random) (location: float<'u>) (scale: float<'u>) : unit -> float<'u> =

            // Strip units for MathNet
            let locF = float location
            let scaleF = float scale

            let dist = MathNet.Numerics.Distributions.Cauchy(locF, scaleF, random)

            fun () -> dist.Sample() |> LanguagePrimitives.FloatWithMeasure<'u>


/// <summary>Basic statistical functions for sequences of observations.</summary>
module Observations =

    let variance (obs: seq<float<'u>>) =
        let mean = obs |> Seq.average

        let sumSqDiff =
            obs
            |> Seq.sumBy (fun x ->
                let diff = x - mean
                diff * diff)

        sumSqDiff / float (Seq.length obs - 1)


module LinearAlgebra =

    open MathNet.Numerics.LinearAlgebra

    /// Generate a covariance matrix
    let covarianceMatrix parameterCount (scale: float) =
        let m4 = DiagonalMatrix.identity<float> parameterCount
        (m4 * scale) / sqrt (float parameterCount)

    /// Calculates the covariance of a given matrix
    let computeCovariance<[<Measure>] 'u> (matrix: Matrix<float<'u>>) =
        let columnAverages =
            matrix.ColumnSums()
            / LanguagePrimitives.FloatWithMeasure<'u>(float matrix.RowCount)

        let centredColumns =
            matrix.EnumerateColumns()
            |> Seq.zip columnAverages
            |> Seq.map (fun (col, avg) -> col - avg)
            |> Seq.toList

        let centred = DenseMatrix.ofColumns centredColumns

        let normalisationFactor =
            float <| if matrix.RowCount = 1 then 1 else matrix.RowCount - 1

        // MathNet does not propagate units correctly during multiply. Manual override.
        let rawCov = centred.TransposeThisAndMultiply(centred)

        let covWithUnits =
            rawCov.Map(fun x -> LanguagePrimitives.FloatWithMeasure<'u> 1. * x)

        covWithUnits / LanguagePrimitives.FloatWithMeasure<'u^2> normalisationFactor


module Interpolate =

    open Bristlecone.Time

    /// Interpolates between two data points, for a given time `t`.
    let bilinear ((t1: float<'u ``time index``>, v1)) ((t2: float<'u ``time index``>, v2)) t =
        v1 + (t - t1) * ((v2 - v1) / (t2 - t1))

    /// Use the previous point
    let lower ((t1: float<'u ``time index``>, v1)) ((t2: float<'u ``time index``>, v2)) t = v1

    /// Use the next point
    let upper ((t1: float<'u ``time index``>, v1)) ((t2: float<'u ``time index``>, v2)) t = v2


module Regression =

    open MathNet.Numerics.Statistics
    open MathNet.Numerics.Distributions

    /// Returns (slope, p-value) for the slope coefficient in simple linear regression.
    /// p-value is NaN if the data is perfectly flat.
    let slopeAndPValue (x: float[]) (y: float[]) =
        let n = float x.Length

        if n < 3 then
            nan, nan
        else
            let meanX = Statistics.Mean x
            let meanY = Statistics.Mean y

            let ssX = Array.sumBy (fun xi -> (xi - meanX) ** 2.0) x
            let ssXY = Array.map2 (fun xi yi -> (xi - meanX) * (yi - meanY)) x y |> Array.sum

            let slope = ssXY / ssX
            let intercept = meanY - slope * meanX

            let residuals = Array.map2 (fun xi yi -> yi - (slope * xi + intercept)) x y
            let sse = Array.sumBy (fun r -> r ** 2.0) residuals
            let seSlope = sqrt (sse / (n - 2.0)) / sqrt ssX

            if seSlope = 0.0 then
                slope, nan
            else
                let tStat = slope / seSlope
                let tDist = StudentT(0.0, 1.0, n - 2.0)
                let pVal = 2.0 * (1.0 - tDist.CumulativeDistribution(abs tStat))
                slope, pVal


/// Statistics to determine whether there are trends within series.
module TrendAnalysis =

    open Bristlecone.Time

    /// TODO Finish implementation
    let theilSen (timeDiff: System.TimeSpan -> 'a) (ts: TimeSeries<'a, System.DateTime, 'timeunit, 'timespan>) =
        let allPoints = ts |> TimeSeries.toObservations

        let allSlopes =
            allPoints
            |> Seq.allPairs allPoints // Calculate the product of points
            |> Seq.filter (fun ((_, t1), (_, t2)) -> t1 <> t2) // Sen (1968): remove duplicate ts
            |> Seq.map (fun ((y1, x1), (y2, x2)) -> (y2 - y1) / (timeDiff (x2 - x1))) // Calculate slope (x = t)

        let medianSlope =
            allSlopes
            |> Seq.sortBy id
            |> Seq.skip ((allSlopes |> Seq.length) / 2)
            |> Seq.head

        // Determine line by setting y-intercept b to median of values yi - mxi

        medianSlope


/// Statistics for determining the root of non-linear equations.
module RootFinding =

    open Bristlecone.Numerics
    open Bristlecone.Numerics.Typed

    /// Secant method for finding root of non-linear equations. This method is faster than bisection, but may not converge on a root.
    let rec secant
        (engine: NumericEngine<'S, 'V, 'M>)
        (n: int)
        maxIter
        (f: FsScalar<'S, 'u> -> FsScalar<'S, 'u>)
        x0
        x1
        : FsScalar<'S, 'u> =
        if n >= maxIter then
            x1
        else
            let fx0 = f x0
            let fx1 = f x1
            let x = x1 - fx1 * ((x1 - x0) / (fx1 - fx0))
            secant engine (n + 1) maxIter f x1 x

    /// Bisect method for finding root of non-linear equations.
    let bisect
        (backend: NumericBackend<'S, 'C>)
        (f: 'C -> 'C)
        (target: 'C)
        (lo: 'C)
        (hi: 'C)
        (tol: 'C)
        (maxIter: int)
        : 'C =

        let fa0 = backend.sub (f lo) target
        let fb0 = backend.sub (f hi) target

        let len = backend.length lo
        let zero = backend.promote backend.atomic.constants.zero len
        let half = backend.promote backend.atomic.constants.half len
        let one = backend.promote backend.atomic.constants.one len

        let rec loop (a: 'C, fa: 'C) (b: 'C, fb: 'C) i =
            let c = backend.mul (backend.add a b) half
            let fc = backend.sub (f c) target

            if i >= maxIter then
                // One interpolation step at the end
                let denom = backend.sub fb fa
                let isZeroDenom = backend.eq denom zero
                let safeDenom = backend.add denom (backend.mul isZeroDenom one)
                let secant = backend.sub a (backend.div (backend.mul fa (backend.sub b a)) safeDenom)
                let useSecant = backend.sub one isZeroDenom
                backend.add (backend.mul c isZeroDenom) (backend.mul secant useSecant)
            else
                let mask1 = backend.lt (backend.abs fc) tol
                let mask2 = backend.lt (backend.mul (backend.sub b a) half) tol
                let stopF = backend.max mask1 mask2
                let contF = backend.sub one stopF

                let prod = backend.mul fa fc
                let mask = backend.gt prod zero
                let invMask = backend.sub one mask

                //let a' = a * stopF + (a * invMask + c * mask) * contF
                let a' =
                    backend.add
                        (backend.mul a stopF)
                        (backend.mul (backend.add (backend.mul a invMask) (backend.mul c mask)) contF)
                //let b' = b * stopF + (b * mask + c * invMask) * contF
                let b' =
                    backend.add
                        (backend.mul b stopF)
                        (backend.mul (backend.add (backend.mul b mask) (backend.mul c invMask)) contF)

                // fa' = fa * stopF + (fa * invMask + fc * mask) * contF
                let fa' =
                    backend.add
                        (backend.mul fa stopF)
                        (backend.mul (backend.add (backend.mul fa invMask) (backend.mul fc mask)) contF)
                // fb' = fb * stopF + (fb * mask + fc * invMask) * contF
                let fb' =
                    backend.add
                        (backend.mul fb stopF)
                        (backend.mul (backend.add (backend.mul fb mask) (backend.mul fc invMask)) contF)

                loop (a', fa') (b', fb') (i + 1)

        loop (lo, fa0) (hi, fb0) 0


    /// Functions for constraining the interval over which to conduct
    /// root-finding.
    module Interval =

        open Bristlecone.Numerics.Typed

        let makeGrid (backend: NumericBackend<'S,'C>) (n: int) (lo: 'C) (hi: 'C) =
            Stats.linspace backend lo hi (n + 1)

        /// Fast O(log2 N) binary search over precomputed `'C` grids (8 steps for N = 256).
        /// Uses `backend.reduce` + `toFloatS` so `'S` and `'C` need no equality constraints.
        let narrowBatch
            (backend: NumericBackend<'S, 'C>)
            (gridX: 'C[])
            (gridY: 'C[])
            (target: 'C)
            (lo: 'C)
            (hi: 'C)
            : 'C * 'C =

            let len      = backend.length target
            let one      = backend.promote backend.atomic.constants.one len
            let n        = gridX.Length - 1
            let sumMask m = backend.reduce backend.atomic.addS m |> backend.atomic.toFloatS

            // 1. Ascending vs descending check & out-of-range mask
            let asc      = backend.lt gridY.[0] gridY.[n]
            let desc     = backend.sub one asc
            let minY     = backend.add (backend.mul asc gridY.[0]) (backend.mul desc gridY.[n])
            let maxY     = backend.add (backend.mul asc gridY.[n]) (backend.mul desc gridY.[0])
            let inRange  = backend.mul (backend.lt minY target) (backend.lt target maxY)
            let outRange = backend.sub one inRange

            // 2. O(log2 N) binary search (8 steps when len = 1 or all batch lanes agree)
            let rec search l r =
                if r - l <= 1 then
                    gridX.[l], gridX.[r]
                else
                    let mid = (l + r) >>> 1
                    let goRight =
                        backend.add
                            (backend.mul asc (backend.lt gridY.[mid] target))
                            (backend.mul desc (backend.lt target gridY.[mid]))

                    let rightCount = sumMask goRight
                    if rightCount > float len - 0.5 then
                        // All lanes go right (always taken when len = 1 and goRight = 1)
                        search mid r
                    elif rightCount < 0.5 then
                        // All lanes go left (always taken when len = 1 and goRight = 0)
                        search l mid
                    else
                        // Mixed batch lanes (future vectorized case): blend both halves
                        let keepLeft = backend.sub one goRight
                        let xL1, xR1 = search mid r
                        let xL0, xR0 = search l mid
                        backend.add (backend.mul goRight xL1) (backend.mul keepLeft xL0),
                        backend.add (backend.mul goRight xR1) (backend.mul keepLeft xR0)

            let loNarrow, hiNarrow = search 0 n
            backend.add (backend.mul inRange loNarrow) (backend.mul outRange lo),
            backend.add (backend.mul inRange hiNarrow) (backend.mul outRange hi)

            // let detectOutOfRange (penaltyScale: FsScalar<'S,1>) (target: FsScalar<'S,'u>) (values: FsVector<'S,'V,'u>) =
            //     let fLo, fHi = Vector.itemAt 0 values, Vector.itemAt (Vector.length values - 1) values
            //     let below = Scalar.lt target fLo |> fun m -> Typed.clamp (Typed.sumVector m) Typed.Constants.zero Typed.Constants.one

            //     let above = Typed.gt target fHi |> fun m -> Typed.clamp (m.sum ()) Typed.Constants.zero Typed.Constants.one
            //     let outOfRange = below + above
            //     let inRange = Typed.Constants.one - outOfRange

            //     let dist = (fLo - target) * below + (target - fHi) * above
            //     let penalty = Typed.pow dist Typed.Constants.two * penaltyScale

            //     below, above, outOfRange, inRange, penalty

//     let narrowInterval (grid: TypedVector<'u>) (values: TypedVector<'u>) (target: TypedScalar<'u>) =
//         let n = grid.nelement - 1

//         let diffs = values - target
//         let signs = Typed.signVector diffs
//         let prod = signs.[0 .. n - 1] * signs.[1..n]

//         let zeros = dsharp.zerosLike prod
//         let changeMask = dsharp.lt (prod, zeros) |> fun t -> dsharp.cast (t, grid.dtype)

//         // For a single sign change, these sums pick out exactly that interval.
//         let loNarrow = (changeMask * grid.[0 .. n - 1]).sum ()
//         let hiNarrow = (changeMask * grid.[1..n]).sum ()

//         let hasChange = changeMask.sum () |> fun s -> dsharp.clamp (s, 0.0, 1.0)

//         loNarrow, hiNarrow, hasChange

//     let identify n penaltyScale f (target: TypedScalar<'u>) (lo: TypedScalar<'u>) (hi: TypedScalar<'u>) =
//         let grid = makeGrid n lo hi
//         let values = f grid

//         let below, above, outOfRange, inRange, penalty =
//             detectOutOfRange penaltyScale target values

//         let clamped = below * lo + above * hi
//         let loNarrow, hiNarrow, hasChange = narrowInterval grid values target

//         let lo2 =
//             outOfRange * clamped + inRange * (hasChange * loNarrow + (Typed.Constants.one - hasChange) * lo)

//         let hi2 =
//             outOfRange * clamped + inRange * (hasChange * hiNarrow + (Typed.Constants.one - hasChange) * hi)

//         {| Low = lo2
//            High = hi2
//            Penalty = penalty
//            InRange = inRange
//            Grid = grid
//            Values = values |}


// /// Finds the root of a non-linear equation by solving f() over
// /// an equally-spaced grid of size `nGrid`. Uses AD gradients.
// let refinedGrid
//     (f: TypedVector<1> -> TypedVector<'v>)
//     (target: TypedScalar<'v>)
//     (grid: TypedVector<'u>)
//     (values: TypedVector<'v>)
//     (lo: TypedScalar<'u>)
//     (hi: TypedScalar<'u>)
//     : TypedScalar<'u> =

//     let errors = Typed.absVector (values - target)
//     let minErr = Typed.minVector errors
//     let minErrExpanded = dsharp.fullLike (errors, minErr)

//     let eps =
//         let raw = dsharp.max (absTol, dsharp.abs minErr * relTol)
//         dsharp.fullLike (errors, raw)

//     let diff = dsharp.abs (errors - minErrExpanded)
//     let mask = dsharp.le (diff, eps) |> fun t -> dsharp.cast (t, grid.dtype)

//     let x0 = (mask * grid).sum ()

//     let fLifted z = f z - target
//     let fx = fLifted x0
//     let dfx = dsharp.grad fLifted x0
//     let x1 = x0 - fx / dfx

//     Scalar.max lo (Scalar.min hi x1)

//     /// Newton–Raphson root finder using AD for derivative.
//     let newtonRaphson
//         (f: TypedScalar<'u> -> TypedScalar<'v>)
//         (target: TypedScalar<'v>)
//         (x0: TypedScalar<'u>)
//         (lo: TypedScalar<'u>)
//         (hi: TypedScalar<'u>)
//         (maxIter: int)
//         : TypedScalar<'u> =

//         let step x _ =
//             let fLifted z = f z - target
//             let fx = fLifted x
//             let dfx = Typed.grad fLifted x
//             let xNext = x - fx / dfx
//             Typed.max lo (Typed.min hi xNext)

//         [ 1 .. maxIter ] |> List.fold step x0


/// Statistics to measure the convergence of multiple trajectories,
/// for example for chains in a Monte Carlo analysis.
module Convergence =

    module GelmanRubin =

        let internal w m sj2s = (1. / m) * (Seq.sum sj2s)

        let internal b n m overallMean chainMeans =
            (n / (m - 1.)) * (chainMeans |> Seq.sumBy (fun xm -> (xm - overallMean) ** 2.))

        let internal sjSquared chainMean chainValues =
            let n = chainValues |> Seq.length |> float

            (1. / (n - 1.))
            * (chainValues |> Seq.sumBy (fun thetai -> (thetai - chainMean) ** 2.))

        let internal varianceHat W B n = (1. - (1. / n)) * W + (1. / n) * B

        let internal rHat' varianceHat w = sqrt (varianceHat / w)

        /// R-hat tends downwards to one as convergence increases. It is often
        /// accepted that a value below 1.1 indicates convergence for chains
        /// within a Monte Carlo Markov Chain analysis.
        let rHat (chains: float seq seq) =
            if chains |> Seq.map Seq.length |> Seq.distinct |> Seq.length > 1 then
                failwith "Chains were different lengths"

            let overallMean = chains |> Seq.concat |> Seq.average // Mean for all chains when combined
            let chainMeans = chains |> Seq.map Seq.average // Per-chain mean
            let m = chains |> Seq.length |> float // Number of chains
            let n = chains |> Seq.head |> Seq.length |> float // Iterations per chain
            let b = b n m overallMean chainMeans

            let sSquared =
                chainMeans
                |> Seq.zip chains
                |> Seq.map (fun (history, mean) -> sjSquared mean history)

            let w = w m sSquared
            let varHat = varianceHat w b n
            rHat' varHat w
