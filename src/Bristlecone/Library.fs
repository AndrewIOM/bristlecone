namespace Bristlecone

open System
open Bristlecone.Logging

/// <namespacedoc>
///   <summary>The core library of Bristlecone, containing model-fitting functions.</summary>
/// </namespacedoc>
///
/// Main functionality of Bristlecone, including functions to scaffold
/// `ModelSystem`s and for model-fitting (tests and real fits).
[<RequireQualifiedAccess>]
module Bristlecone =

    open Bristlecone.Time
    open Bristlecone.ModelSystem
    open Bristlecone.EstimationEngine
    open Bristlecone.Statistics
    open Bristlecone.Numerics.Typed

    /// <summary>A basic estimation engine for discrete-time equations, using a Nelder-Mead optimiser.</summary>
    let mkDiscrete () =
        { TimeHandling = Discrete
          OptimiseWith = Optimisation.Amoeba.single Optimisation.Amoeba.Solver.Default
          LogTo = Console.logger 1000<iteration>
          CreateRandom =
            fun seed ->
                let seed = seed |> Option.defaultWith (fun _ -> System.Random.Shared.Next ())
                MathNet.Numerics.Random.MersenneTwister(seed,false), seed
          Seed = None
          ToModelTime = DateMode.Conversion.CalendarDates.toYears
          InterpolationGlobal = Solver.InterpolationMode.Upper
          InterpolationPerVariable = Map.empty
          Backend = Numerics.Backends.FsDiff.engine
          Conditioning = Conditioning.NoConditioning }

    /// <summary>A basic estimation engine for ordinary differential equations, using a Nelder-Mead optimiser.</summary>
    let mkContinuous () =
        { TimeHandling = Continuous <| Integration.RungeKutta.rk4
          OptimiseWith = Optimisation.Amoeba.swarm 5 10 Optimisation.Amoeba.Solver.Default
          LogTo = Console.logger 1000<iteration>
          CreateRandom =
            fun seed ->
                let seed = seed |> Option.defaultWith (fun _ -> System.Random.Shared.Next ())
                MathNet.Numerics.Random.MersenneTwister(seed,false), seed
          Seed = None
          ToModelTime = DateMode.Conversion.CalendarDates.toYears
          InterpolationGlobal = Solver.InterpolationMode.Lower
          InterpolationPerVariable = Map.empty
          Backend = Numerics.Backends.FsDiff.engine
          Conditioning = Conditioning.RepeatFirstDataPoint }


    /// <summary>Substitute a specific logger into</summary>
    /// <param name="out"></param>
    /// <param name="engine"></param>
    /// <typeparam name="'a"></typeparam>
    /// <typeparam name="'b"></typeparam>
    /// <returns></returns>
    let withOutput out (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with LogTo = out }

    /// Hold the earlier (left-hand) environment observation constant until the next timestamp.
    let withInterpolationEarlier (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with InterpolationGlobal = Solver.InterpolationMode.Lower }

    /// Hold the later (right-hand) environment observation constant until the next timestamp.
    let withInterpolationLater (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with InterpolationGlobal = Solver.InterpolationMode.Upper }

    /// Linearly interpolate between adjacent environment observations.
    let withInterpolationLinear (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with InterpolationGlobal = Solver.InterpolationMode.Linear }

    /// Require exact timestamp matches for all environment observations (no interpolation).
    let withInterpolationExact (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with InterpolationGlobal = Solver.InterpolationMode.Exact }

    let withTimeConversion<'S, 'V, 'M, 'd, 'd2, 'timespan, 'timespan2, [<Measure>] 'modelTimeUnit, 'o1, [<Measure>] 'o2, [<Measure>] 'u, [<Measure>] 'optimSpace>
        (fn: DateMode.Conversion.ResolutionToModelUnits<'d2, 'timespan2, 'modelTimeUnit>)
        (engine: EstimationEngine<'S, 'V, 'M, 'd, 'o1, 'o2, 'u, 'optimSpace>)
        : EstimationEngine<'S, 'V, 'M, 'd2, 'timespan2, 'modelTimeUnit, 'u, 'optimSpace> =
        { TimeHandling = engine.TimeHandling
          OptimiseWith = engine.OptimiseWith
          LogTo = engine.LogTo
          CreateRandom = engine.CreateRandom
          Seed = engine.Seed
          ToModelTime = fn
          InterpolationGlobal = engine.InterpolationGlobal
          InterpolationPerVariable = engine.InterpolationPerVariable
          Backend = engine.Backend
          Conditioning = engine.Conditioning }

    let forDailyModel engine =
        withTimeConversion DateMode.Conversion.CalendarDates.toDays engine

    let forMonthlyModel engine =
        withTimeConversion DateMode.Conversion.CalendarDates.toMonths engine

    /// Use a mersenne twister random number generator
    /// with a specific seed.
    let withSeed seed (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with
            Seed = Some seed }

    /// Use a custom integration method
    let withContinuousTime t (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'space>) =
        { engine with
            TimeHandling = Continuous t }

    /// Choose how the start point is chosen when solving the model system
    let withConditioning c engine = { engine with Conditioning = c }

    let withCustomOptimisation<'S, 'V, 'M, 'date, 'timespan, [<Measure>] 'modelTimeUnit, [<Measure>] 'state, [<Measure>] 'optimSpace, [<Measure>] 'newSpace>
        optim
        (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'optimSpace>)
        : EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'newSpace> =
        { TimeHandling = engine.TimeHandling
          OptimiseWith = optim
          LogTo = engine.LogTo
          CreateRandom = engine.CreateRandom
          Seed = engine.Seed
          ToModelTime = engine.ToModelTime
          InterpolationGlobal = engine.InterpolationGlobal
          InterpolationPerVariable = engine.InterpolationPerVariable
          Backend = engine.Backend
          Conditioning = engine.Conditioning }

    let withTunedMCMC tuning engine =
        withCustomOptimisation (Optimisation.MonteCarlo.randomWalk tuning) engine

    let withBristleconeOptimiser engine =
        withCustomOptimisation (Optimisation.MonteCarlo.bristleconeSampler ()) engine


    module internal Fit =

        /// Places a map of `TimeSeries` into a `TimeFrame` that has data
        /// that shares a common timeline. If no timeline is shared, returns
        /// an `Error`.
        let observationsToCommonTimeFrame (dynamicEquationKeys: ShortCode.ShortCode seq) timeSeriesData =
            timeSeriesData
            |> Map.map (fun _ v ->
                v
                |> TimeSeries.map (fun (v, _) -> v |> Units.removeUnitFromFloat |> (*) 1.<state>))
            |> Map.filter (fun k _ -> dynamicEquationKeys |> Seq.contains k)
            |> TimeFrame.tryCreate
            |> Result.ofOption "Observations for dynamic variables must share a common sampling time sequence"

        /// Finds environmental data in a timeseries map (i.e. those datasets that are not
        /// dynamic variables or measures), and constructs a common `TimeFrame`.
        /// Returns None if there is no environmental data.
        let environmentDataToCommonTimeFrame dynamicVariableKeys measureKeys timeSeriesData =
            let environmentSeries =
                timeSeriesData
                |> Map.map (fun _ v ->
                    v
                    |> TimeSeries.map (fun (v, _) -> v |> Units.removeUnitFromFloat |> (*) 1.<environment>))
                |> Map.filter (fun k _ -> dynamicVariableKeys |> Seq.append measureKeys |> Seq.contains k |> not)

            match environmentSeries.Count with
            | 0 -> None |> Ok
            | _ ->
                match TimeFrame.tryCreate environmentSeries with
                | Some e -> e |> Some |> Ok
                | None ->
                    Error
                        "Forcing variables were specified on differing timelines. Pre-process your data to make environmental data conform to a common temporal baseline and time interval"

        /// TODO make function to check if time-series one is a subset of
        /// time-series two.
        let exactSubsetOf one two =
            // match environmentVariableResolution with
            // | None -> ()
            // | Some eRes ->
            Ok(one, two)

        /// Determines which interpolation scheme to use for a particular
        /// environmental time-series, for cases when the exact time is not
        /// present.
        let interpolationFor engine key =
            engine.InterpolationPerVariable
            |> Map.tryFind key
            |> Option.defaultValue engine.InterpolationGlobal


    module internal Metadata =

        let genMetadata (conditioned: Solver.Conditioning.Resolved<'S, 'date, 'yearType, 'timespan>) timeTaken seed =
            let version = Reflection.Assembly.GetExecutingAssembly().GetName().Version
            let joinValues items = items |> Seq.map (fun (s: ShortCode.ShortCode) -> s.Value) |> String.concat ", "

            let observed = joinValues conditioned.StatesObservedForSolver.Keys
            let hidden = joinValues (Map.keys conditioned.StatesHiddenForSolver)
            let exog =
                conditioned.ExogenousForSolver
                |> Option.map (fun t -> joinValues t.Keys)
                |> Option.defaultValue ""

            [ "Bristlecone: version", version.ToString()
              "Data: conditioning", conditioned.Log |> Option.defaultValue ""
              "Model: states (observed)", observed
              "Model: states (hidden)", hidden
              "Model: time-series used in likelihood calculation", hidden
              "Model: time-varying values", exog
              "Fit: time taken (seconds)", sprintf "%f" timeTaken
              "Fit: random seed", string seed ]


    let private dynamicVariableKeys (models: ModelSystem.ModelForm<'S, 'V, 'modelTimeUnit>) =
        match models with
        | ModelForm.DifferenceEqs eqs -> eqs |> Map.keys
        | ModelForm.DifferentialEqs eqs -> eqs |> Map.keys

    /// Convert a list of optimiser-space solutions into real-space solutions
    let internal toRealSpaceSolutions
        (numEngine: Numerics.NumericEngine<'S, 'V, 'M>)
        (config: Parameter.Pool.OptimiserConfig<'S, 'V, 'space>)
        (solutions: Solution<'space> list)
        : (float<``-logL``> * float<``parameter``>[]) list =
        solutions
        |> List.map (fun (ll, pointOptSpace) ->
            let realVec =
                config.Compiled.Forward(pointOptSpace |> ofVector numEngine.vectorBackend numEngine.vectorAccess)

            ll, realVec |> Vector.toArrayFloat numEngine.scalarBackend)

    let internal validateEnvData expectedKeys actualMap =
        let expectedSet = expectedKeys |> Set.ofList
        let actualSet = actualMap |> Map.keys |> Set.ofSeq

        if Set.isSubset expectedSet actualSet then
            Ok()
        else
            Error
            <| sprintf
                "Environment data keys do not match model definition. Expected %A but provided with %A."
                expectedKeys
                (Map.keys actualMap)

    let internal validateConditionedStartData
        (conditioned: Solver.Conditioning.Resolved<'S, _, _, _>)
        (initialisers: CodedMap<Initialiser<'S, 'V, state>>)
        equationKeys
        =
        let conditionedStates =
            Seq.concat
                [ Map.keys conditioned.StatesHiddenForSolver
                  conditioned.StatesObservedForSolver.Keys
                  initialisers.Keys ]

        let missing = Set.difference (Set.ofSeq equationKeys) (Set.ofSeq conditionedStates)

        if missing.IsEmpty then
            Ok()
        else
            Error
            <| sprintf
                "Some states were not conditioned at t0: %A. If these are hidden states, a custom start may be required."
                missing

    let internal measureTime fn =
        let watch = Diagnostics.Stopwatch.StartNew()
        watch.Start()
        let result = fn ()
        watch.Stop()
        result, watch.Elapsed.TotalSeconds


    /// <summary>
    /// Fit a time-series model to data.
    ///
    /// Please note: it is strongly recommended that you test that the given `EstimationEngine`
    /// can correctly identify known parameters for your model. Refer to the `Bristlecone.testModel`
    /// function, which can be used to generate known data and complete this process.
    /// </summary>
    /// <param name="engine">The engine encapsulates all settings that form part of the estimation
    /// method. Importantly, this includes the random number generator used for all stages
    /// of the analysis; if this is set using a fixed seed, the result will be reproducable.</param>
    /// <param name="endCondition">You must specify a stopping condition, after which
    /// the optimisation process will cease. Bristlecone includes built-in end conditions
    /// in the `Bristlecone.Optimisation.EndConditions` module.</param>
    /// <param name="timeSeriesData"></param>
    /// <param name="model"></param>
    /// <returns></returns>
    let tryFit
        (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'stateUnit, 'optimSpace>)
        (endCondition: EndCondition<'optimSpace>)
        (observedSeries: CodedMap<TimeSeries<float<'stateUnit>, 'date, 'yearType, 'timespan>>)
        (model: ModelSystem<'S, 'V, 'modelTimeUnit>)
        =

        let resultId = Guid.NewGuid()

        let requiredByLikelihood =
            model.NegLogLikelihood.RequiredCodes
            |> List.map (fun c ->
                match c with
                | Measure c -> c
                | State c -> c)

        // TODO Ensure that ODEs + measures actually produce the states required by likelihood function.

        let requireObservedForLikelihood
            : Result<CodedMap<TimeSeries<float<'stateUnit>, 'date, 'yearType, 'timespan>>, string> =
            if model.NegLogLikelihood.RequiredCodes.IsEmpty then
                Error "The set likelihood function required no data"
            else if observedSeries.IsEmpty then
                Error "No time-series data was specified"
            else if Set.isSubset (requiredByLikelihood |> set) (observedSeries |> Map.keys |> set) then
                Ok observedSeries
            else
                Error(
                    sprintf
                        "Required time-series data were missing. Need: %A"
                        (requiredByLikelihood |> Seq.map (fun k -> k.Value) |> String.concat " + ")
                )

        result {

            // 1. Check required dynamic time-series are present
            let! tsData = requireObservedForLikelihood

            // 2. Build common timeline time-frames
            let! observedOnCommonTimeline = Fit.observationsToCommonTimeFrame requiredByLikelihood observedSeries

            let! exogenousOnCommonTimeline =
                Fit.environmentDataToCommonTimeFrame requiredByLikelihood (Map.keys model.Measures) observedSeries

            do!
                validateEnvData
                    model.EnvironmentKeys
                    (exogenousOnCommonTimeline
                     |> Option.map (fun tf -> tf.Series)
                     |> Option.defaultValue Map.empty)

            // 3. Resolve time-series given requested conditioning of t0.
            let equationKeys = dynamicVariableKeys model.Equations

            let conditioned =
                Solver.Conditioning.resolve
                    (ofScalar engine.Backend.scalarBackend)
                    engine.Conditioning
                    observedOnCommonTimeline
                    exogenousOnCommonTimeline
                    equationKeys
                    (Map.keys model.Measures)

            conditioned.Log |> Option.iter (GeneralEvent >> engine.LogTo)

            // Check that conditioned contains t0 all required states
            do! validateConditionedStartData conditioned model.Initialisers equationKeys

            engine.LogTo
            <| GeneralEvent(
                sprintf
                    "Time-series (conditioned) start at %A with resolution %A."
                    conditioned.StatesObservedForSolver.StartDate
                    (conditioned.StatesObservedForSolver |> TimeFrame.resolution)
            )

            // Log out variables
            engine.LogTo
            <| GeneralEvent(
                sprintf
                    "Observed states: %A. Hidden states: %A. Used in likelihood: %A\nExogeneous time-series: %A"
                    conditioned.StatesObservedForSolver.Keys
                    (Map.keys conditioned.StatesHiddenForSolver)
                    conditioned.ObservedForPairing.Keys
                    (conditioned.ExogenousForSolver |> Option.map (fun t -> t.Keys))
            )

            observedOnCommonTimeline.Series
            |> Map.iter (fun k v ->
                engine.LogTo
                <| GeneralEvent(sprintf "Common timeline (states and measures): %s (start at %A)" k.Value v.StartDate))

            exogenousOnCommonTimeline
            |> Option.iter (fun c ->
                c.Series
                |> Map.iter (fun k v ->
                    engine.LogTo
                    <| GeneralEvent(sprintf "Common timeline (environment): %s (start at %A)" k.Value v.StartDate)))

            let! _ = Fit.exactSubsetOf observedOnCommonTimeline exogenousOnCommonTimeline

            // 4. Compile solver (auto‑selects discrete/differential)
            let solver stepType =
                Solver.SolverCompiler.compile
                    engine.Backend
                    engine.LogTo
                    engine.ToModelTime
                    model.Equations
                    engine.TimeHandling
                    stepType
                    conditioned.StatesObservedForSolver
                    conditioned.MeasuresForSolver
                    conditioned.StatesHiddenForSolver
                    model.Initialisers
                    conditioned.ExogenousForSolver
                    (Fit.interpolationFor engine)

            // A centralised transform for parameters between point and parameter space.
            let optimConfig =
                engine.OptimiseWith.MakeTransformToSpace engine.Backend model.Parameters

            let obsDataForObjective =
                Solver.Conditioning.toObservationData conditioned.ObservedForPairing

            engine.LogTo
            <| GeneralEvent(sprintf "Time-series used within objective: %A." (Map.keys obsDataForObjective))

            let obsTimes = conditioned.ObservedForPairing |> TimeFrame.dates

            engine.LogTo <| GeneralEvent(sprintf "Observation times: %A." obsTimes)

            let constants = Scalar.constants engine.Backend

            let objective =
                Objective.create
                    engine.Backend.scalarBackend
                    model.NegLogLikelihood.Evaluate
                    model.Measures
                    (solver (Solver.StepType.External obsTimes))
                    optimConfig
                    (constants.invalid |> Scalar.retype)
                    (obsDataForObjective
                     |> Map.map (fun _ v -> ofVector engine.Backend.vectorBackend engine.Backend.vectorAccess v))

            // The boundary between generic numeric space and float-space (NB optimisers work on float-space).
            let evaluator (fn: EstimationEngine.Objective<'S, 'V, 'space>) : Optimisation.EvaluateObjective<'space> =
                { Evaluate =
                    fun p ->
                        p
                        |> ofVector engine.Backend.vectorBackend engine.Backend.vectorAccess
                        |> fn
                        |> Scalar.toFloat
                  Gradient = fun p -> failwith "gradients unavailable" // TODO
                  EvaluateVectorised = fun p -> failwith "vectorised objective unavailable" // TODO
                }

            let rng, actualSeed = engine.CreateRandom engine.Seed
            let optimise =
                engine.OptimiseWith.Optimise rng engine.LogTo endCondition optimConfig.Domain None

            let result, timeTaken = measureTime (fun _ -> objective |> evaluator |> optimise)

            let lowestLikelihood, bestPoint =
                match result |> Optimisation.Optimiser.tryGetSolution with
                | Some sol -> sol
                | None -> failwith "The optimisation algorithm did not return any results."

            let bestPointVec =
                ofVector engine.Backend.vectorBackend engine.Backend.vectorAccess bestPoint

            let estimatedSeries =
                Objective.createPredictor
                    (constants.invalid |> Scalar.retype)
                    model.Measures
                    (solver (Solver.StepType.External obsTimes))
                    optimConfig
                    bestPointVec

            let estimatedHighRes =
                Objective.createPredictor
                    (constants.invalid |> Scalar.retype)
                    model.Measures
                    (solver Solver.StepType.Internal)
                    optimConfig
                    bestPointVec

            let paired =
                conditioned.ObservedForPairing.Series
                |> Map.filter (fun key _ -> estimatedSeries |> Map.containsKey key)
                |> Map.map (fun k observedSeries ->
                    let expected =
                        estimatedSeries
                        |> Map.find k
                        |> Vector.toArrayFloat engine.Backend.scalarBackend

                    observedSeries
                    |> TimeSeries.toObservations
                    |> Seq.zip expected
                    |> Seq.map (fun (e, (o, d)) ->
                        ({ Obs = o |> Units.removeUnitFromFloat |> (*) 1.<state>
                           Fit = e },
                         d))
                    |> TimeSeries.fromObservations observedSeries.DateMode)

            let bestPoint = optimConfig.Compiled.Forward bestPointVec

            let bestPointPool =
                Parameter.Pool.fromRealVector
                    (bestPoint |> Vector.toArrayFloat engine.Backend.scalarBackend)
                    model.Parameters

            let estimatedHighResFloat =
                estimatedHighRes
                |> Map.map (fun _ v -> v |> Vector.toArrayFloat engine.Backend.scalarBackend)
                |> Some

            engine.LogTo CompleteEvent

            let trace =
                result
                |> List.map (fun r ->
                    { ComponentName = r.Component
                      StageName = r.Stage
                      ReplicateNumber = r.Replicate
                      Results = r.Results |> toRealSpaceSolutions engine.Backend optimConfig })

            let metadata = Metadata.genMetadata conditioned timeTaken actualSeed

            return
                { ResultId = resultId
                  Metadata = metadata
                  Likelihood = lowestLikelihood
                  Parameters = bestPointPool
                  Series = paired
                  Trace = trace
                  InternalDynamics = estimatedHighResFloat }
        }

    /// <summary>Fit a time-series model to data.</summary>
    /// <param name="engine">An estimation engine configured and tested for the given model.</param>
    /// <param name="endCondition">The condition at which optimisation should cease.</param>
    /// <param name="timeSeriesData">Time-series dataset that contains a series for each equation in the model system.</param>
    /// <param name="model">A model system of equations, likelihood function, estimatible parameters, and optional measures.</param>
    /// <returns>The result of the model-fitting procedure. If an error occurs, throws an exception.</returns>
    let fit engine endCondition timeSeriesData (model: ModelSystem<'S, 'V, 'modelTimeUnit>) =
        tryFit engine endCondition timeSeriesData model |> Result.forceOk

    /// Simulate a model given the specified parameters.
    /// Given a time, current state, and forcing data, will step
    /// one time increment.
    /// If unestimated, draws parameters from the distribution.
    let simulate
        (simulationEngine: SimulationEngine<'date, 'timespan, 'modelUnit, 'S, 'V, 'M>)
        (model: ModelSystem<'S, 'V, 'modelUnit>)
        (startDate: 'date)
        (envData: TimeFrame.TimeFrame<float<``environment``>, 'date, 'timeunit, 'timespan> option)
        =

        // Parameters are assumed to be unestimated.
        let paramValues =
            model.Parameters
            |> Parameter.Pool.toOptimiserConfigBounded simulationEngine.NumEngine
            |> fun o -> o.Domain
            |> Array.map (fun (mi, ma, _) -> mi * 1.<``parameter`` / ``optim-space``>) // TODO Somehow sample from domain.
            |> Numerics.Typed.ofVector simulationEngine.NumEngine.vectorBackend simulationEngine.NumEngine.vectorAccess

        // Simulations run on model time = internal time index
        let factorToIndex =
            LanguagePrimitives.FloatWithMeasure<'modelUnit / ``time index``> 1.

        let factorFromIndex =
            LanguagePrimitives.FloatWithMeasure<``time index`` / 'modelUnit> 1.

        let eqs = Solver.TimeWrapping.wrapModelForm factorToIndex model.Equations

        // Setup environment data
        let getInteroplateMode key =
            simulationEngine.InteroplateModeFor
            |> Map.tryFind key
            |> Option.defaultValue simulationEngine.InterpolateMode

        let interpFunction =
            function
            | Solver.Exact -> TimeIndex.IndexMode.Exact
            | Solver.Lower -> TimeIndex.IndexMode.Interpolate Statistics.Interpolate.lower
            | Solver.Upper -> TimeIndex.IndexMode.Interpolate Statistics.Interpolate.upper
            | Solver.Linear -> TimeIndex.IndexMode.Interpolate Statistics.Interpolate.bilinear

        let eraseModelUnit (x: float<'modelTimeUnit>) : float<1> = Units.retype x

        let envIndex =
            envData
            |> Option.map (fun f ->
                f.Series
                |> Map.map (fun sc v ->
                    let mode = sc |> getInteroplateMode |> interpFunction
                    TimeIndex.TimeIndex(startDate, simulationEngine.ResolutionToModelUnits >> eraseModelUnit, mode, v)))
            |> Option.defaultValue Map.empty

        // Make a runner that does a single step in time, either
        // continuous or discrete time.
        let runner =
            match simulationEngine.TimeHandling with
            | Discrete ->
                match eqs with
                | DifferenceEqs(eqs: CodedMap<StateEquation<'S, 'V, ``time index``>>) ->
                    fun state (t: float<'modelUnit>) ->
                        // t = time of current state in units since baseline (i.e. 0 for first step).
                        // This is so the environment can be looked up, and t is correct if used.

                        let tIndex: float<``time index``> = t * factorFromIndex

                        let tEnv =
                            envIndex
                            |> Map.map (fun _ ts ->
                                ts.Item tIndex
                                |> Numerics.Typed.ofScalar simulationEngine.NumEngine.scalarBackend)

                        let result =
                            Solver.SolverRunners.DiscreteTime.stepOnce
                                eqs
                                paramValues
                                tEnv
                                (t * factorFromIndex
                                 |> Numerics.Typed.ofScalar simulationEngine.NumEngine.scalarBackend)
                                state
                        // TODO Add measures here.
                        result, t + LanguagePrimitives.FloatWithMeasure<'modelTime> 1.
                | _ -> failwith "Mismatch between model time and "
            | Continuous i ->

                match eqs with
                | DifferentialEqs eqs ->

                    fun state (t: float<'modelUnit>) -> // Time since baseline?

                        let newTime = t + LanguagePrimitives.FloatWithMeasure<'modelTime> 1.
                        let timeline = [| t * factorFromIndex; newTime * factorFromIndex |]

                        let output =
                            Solver.SolverRunners.DifferentialTime.fixedRunner
                                simulationEngine.NumEngine
                                eqs
                                i
                                timeline
                                envIndex
                                (fun _ -> state)
                                paramValues

                        let constants = Scalar.constants simulationEngine.NumEngine

                        match output with
                        | Solver.Paired p ->
                            let r =
                                p
                                |> Map.map (fun _ series ->
                                    series
                                    |> Array.map snd
                                    |> Vector.ofArray
                                        simulationEngine.NumEngine.vectorBackend
                                        simulationEngine.NumEngine.vectorAccess)

                            let measured =
                                Objective.measure
                                    model.Measures
                                    paramValues
                                    r
                                    state
                                    (constants.invalid |> Scalar.retype)

                            let lastState =
                                measured
                                |> Map.map (fun _ v ->
                                    v
                                    |> Vector.itemAt simulationEngine.NumEngine.scalarBackend (Vector.length v - 1))

                            lastState, newTime

                        | Solver.Unpaired(t, p) ->
                            let measured =
                                Objective.measure
                                    model.Measures
                                    paramValues
                                    p
                                    state
                                    (constants.invalid |> Scalar.retype)

                            let lastState =
                                measured
                                |> Map.map (fun _ v ->
                                    v
                                    |> Vector.itemAt simulationEngine.NumEngine.scalarBackend (Vector.length v - 1))

                            lastState, newTime

                | _ -> failwith "Mismatch of engine vs model time mode (differential vs discrete time)."

        runner

    /// <summary>Run a model simulation from time zero until endTime.</summary>
    let simulateAll
        (endTime: float<'modelUnit>)
        initialState
        (simulationEngine: SimulationEngine<'date, 'timespan, 'modelUnit, 'S, 'V, 'M>)
        (model: ModelSystem<'S, 'V, 'modelUnit>)
        (startDate: 'date)
        (envData: TimeFrame.TimeFrame<float<``environment``>, 'date, 'timeunit, 'timespan> option)
        =

        let run = simulate simulationEngine model startDate envData
        let t0 = LanguagePrimitives.FloatWithMeasure<'modelUnit> 0.
        let one = LanguagePrimitives.FloatWithMeasure<'modelUnit> 1.
        let timeline = [ t0..one .. endTime - one ]

        List.scan (fun (state, _) currentTime -> run state ((currentTime |> float) * one)) (initialState, t0) timeline
        |> List.tail


    open Test

    /// <summary>Tests that the specified estimation engine can correctly
    /// estimate known parameters given specfici test settings.
    /// Random parameter sets and resultant fake time-series data are generated
    /// for the model system by using the rules and noise generation settings
    /// in the stated test settings.</summary>
    /// <param name="engine"></param>
    /// <param name="settings"></param>
    /// <param name="model"></param>
    /// <returns>A test result that indicates the error structure.
    /// It is wrapped in an F# Result, indicating if the procedure
    /// was successful or not.</returns>
    let tryTestModel
        (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'optimSpace>)
        (endCondition: EndCondition<'optimSpace>)
        (settings: Test.TestSettings<'state, 'date, 'timeunit, 'timespan>)
        (model: ModelSystem<'S, 'V, 'modelTimeUnit>)
        =

        engine.LogTo <| GeneralEvent "Attempting to generate parameter set."

        engine.LogTo
        <| GeneralEvent(
            sprintf
                "The data must comply with %i rules after %i tries."
                settings.GenerationRules.Length
                settings.RetryDataGen
        )

        result {

            // Validate settings and generate synthetic data
            let! settings = Test.isValidSettings model settings
            let! trueData, trueParamPool = Test.Compute.tryGenerateData engine settings model settings.RetryDataGen

            // Only keep data used by likelihood function.
            let trueData =
                model.NegLogLikelihood.RequiredCodes
                |> List.map (fun r ->
                    match r with
                    | Measure m -> m
                    | State m -> m)
                |> fun keep -> trueData |> Map.filter (fun k _ -> keep |> Seq.contains k)

            // Merge dynamic + environmental data into one coded map
            let mergedData = Map.merge trueData settings.EnvironmentalData (fun dyn _env -> dyn)

            engine.LogTo <| GeneralEvent(sprintf "Dataset is %A" mergedData)

            engine.LogTo
            <| GeneralEvent(
                sprintf
                    "Parameters to test are %A"
                    (trueParamPool |> Parameter.Pool.toVectorWithKeysReal engine.Backend)
            )

            let fakeEngine = engine |> withCustomOptimisation (Optimisation.None.none ())

            // Fit with true parameters (no optimisation)
            let! realEstimate =
                tryFit
                    fakeEngine
                    (Optimisation.EndConditions.atIteration 0<iteration>)
                    mergedData
                    { model with
                        Parameters = Parameter.Pool.fromEstimated trueParamPool }

            // Fit normally (optimisation enabled)
            let! estimated = tryFit engine endCondition mergedData model

            let paramDiffs: Test.ParameterTestResult list =
                estimated.Parameters
                |> Parameter.Pool.toList
                |> List.map (fun (sc, _) ->
                    match
                        Parameter.Pool.tryGetRealValue sc.Value estimated.Parameters,
                        Parameter.Pool.tryGetRealValue sc.Value trueParamPool
                    with
                    | Some e, Some r ->
                        { Identifier = sc.Value
                          RealValue = r
                          EstimatedValue = e }
                    | _ -> failwithf "Missing estimate for parameter %s" sc.Value)

            // Per-series squared error
            let errorStructure =
                let squared (x: float<state>) = x * x

                estimated.Series
                |> Seq.map (fun kv ->
                    let key = kv.Key.Value
                    let errs = kv.Value.Values |> Seq.map (fun t -> t.Fit - t.Obs |> squared)
                    key, errs)
                |> Map.ofSeq

            engine.LogTo CompleteEvent

            return
                { ErrorStructure = errorStructure
                  IterationsRun = (estimated.Trace |> List.sumBy (fun i -> i.Results.Length)) * 1<iteration>
                  Parameters = paramDiffs
                  Series = estimated.Series |> Seq.map (fun k -> k.Key.Value, k.Value) |> Map.ofSeq
                  RealLikelihood = realEstimate.Likelihood
                  EstimatedLikelihood = estimated.Likelihood
                  Trace = estimated.Trace }
        }

    /// <summary>Test that the specified estimation engine can correctly
    /// estimate known parameters. Random parameter sets are generated
    /// from the given model system.</summary>
    /// <param name="engine">An estimation engine containing the method used for model-fitting.</param>
    /// <param name="settings">Test settings that define how the test will be conducted.</param>
    /// <param name="model">The model system to test against the estimation engine.</param>
    /// <returns>A test result that indicates differences between the expected and actual fit.</returns>
    let testModel
        (engine: EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 'state, 'optimSpace>)
        endCondition
        (settings: TestSettings<'state, 'date, 'yearUnit, 'timespan>)
        (model: ModelSystem<'S, 'V, 'modelTimeUnit>)
        =
        tryTestModel engine endCondition settings model |> Result.forceOk

    /// <summary>Repeat a model fit many times, removing a single data point at random each time.</summary>
    /// <param name="engine">The estimation engine / fitting method</param>
    /// <param name="endCondition">The end condition for each model fit</param>
    /// <param name="bootstrapCount">Number of times to bootstrap data</param>
    /// <param name="model">A model system / hypothesis to fit</param>
    /// <param name="series">Time-series to fit with model</param>
    /// <returns>A list of estimation results (one for each bootstrap) for further analysis</returns>
    let bootstrap
        (engine: EstimationEngine.EstimationEngine<'S, 'V, 'M, 'date, 'timespan, 'modelTimeUnit, 1, 'optimSpace>)
        (endCondition: EndCondition<'space>)
        bootstrapCount
        (model: ModelSystem<'S, 'V, 'modelTimeUnit>)
        (series: Map<ShortCode.ShortCode, TimeSeries.TimeSeries<float, 'date, 'timeunit, 'timespan>>)
        =
        let rec bootstrap
            (s: Map<ShortCode.ShortCode, TimeSeries.TimeSeries<float, 'date, 'timeunit, 'timespan>>)
            numberOfTimes
            solutions
            =
            if numberOfTimes > 0 then
                let resolution = series |> Seq.head |> (fun s -> s.Value |> TimeSeries.resolution)

                let stepping =
                    match resolution with
                    | Resolution.Variable -> failwith "Cannot boostrap variable resolution data"
                    | Resolution.Fixed f -> f

                let rng, _ = engine.CreateRandom engine.Seed
                let subset = TimeSeries.Bootstrap.removeSingle rng stepping s
                let result = fit engine endCondition subset model

                engine.LogTo <| GeneralEvent(sprintf "Completed bootstrap %i" numberOfTimes)

                bootstrap s (numberOfTimes - 1) (solutions |> List.append [ result ])
            else
                solutions

        bootstrap series bootstrapCount []

    /// <summary>Addresses the question: "How good am I at predicting the next data point?. Given fitted parameters,
    /// assesses how well the model predicts the next data point from each point in the time-series data.
    /// This approach can provide another indication of model performance.</summary>
    /// <param name="engine">The exact estimation engine used for the existing model fit</param>
    /// <param name="hypothesis">The exact model system / hypothesis from which parameters have been already estimated</param>
    /// <param name="preTransform">A function that may transform each shorter time-series before prediction. This may be needed,
    /// for example, if there are custom start values that need to be configured in a complex way (e.g. for derived mesaurement
    /// variables).</param>
    /// <param name="timeSeries">The observed data to predict against.</param>
    /// <param name="estimatedTheta">A parameter pool containing already estimated parameters from model fitting step</param>
    /// <returns>A time-series for each variable containing a step-ahead prediction</returns>
    let oneStepAhead
        engine
        (hypothesis: ModelSystem<'S, 'V, 'modelTimeUnit>)
        preTransform
        (timeSeries: Map<ShortCode.ShortCode, TimeSeries.TimeSeries<float, 'date, 'timeunit, 'timespan>>)
        estimatedTheta
        =

        let hypothesisMle =
            { hypothesis with
                Parameters = Parameter.Pool.fromEstimated estimatedTheta }

        let dateMode = (timeSeries |> Seq.head).Value.DateMode

        // Helper: fit to first point, predict second
        let predictNext dataset =
            let est =
                fit
                    (engine
                     |> withCustomOptimisation (Optimisation.None.none ())
                     |> withConditioning Conditioning.RepeatFirstDataPoint)
                    (Optimisation.EndConditions.atIteration 0<iteration>)
                    dataset
                    hypothesisMle

            let nextObs =
                dataset
                |> Map.map (fun _ ts -> ts |> TimeSeries.toObservations |> Seq.skip 1 |> Seq.head)

            nextObs
            |> Seq.map (fun kv ->
                let nextFit = est.Series.[kv.Key].Values |> Seq.head |> (fun p -> p.Fit)

                kv.Key,
                { Obs = kv.Value |> fst |> (*) 1.<state>
                  Fit = nextFit },
                kv.Value |> snd)

        let squared (x: float<state>) = x * x

        // Stream over each time step, building 2‑point datasets on the fly
        timeSeries
        |> Seq.collect (fun (KeyValue(_, ts)) ->
            ts
            |> TimeSeries.toObservations
            |> Seq.pairwise
            |> Seq.mapi (fun i (t1, t2) ->
                // Build a mini‑series for all variables at this index
                let dataset =
                    timeSeries
                    |> Map.map (fun _ fullTs ->
                        fullTs
                        |> TimeSeries.toObservations
                        |> Seq.skip i
                        |> Seq.truncate 2
                        |> TimeSeries.fromObservations fullTs.DateMode)
                    |> preTransform

                dataset))
        |> Seq.collect predictNext
        |> Seq.groupBy (fun (k, _, _) -> k)
        |> Seq.map (fun (name, triples) ->
            let rmse =
                triples |> Seq.averageBy (fun (_, v, _) -> squared (v.Obs - v.Fit)) |> sqrt

            name,
            (triples
             |> Seq.map (fun (_, v, t) -> v, t)
             |> TimeSeries.fromObservations dateMode,
             { RMSE = rmse |> Units.removeUnitFromFloat }))
        |> Map.ofSeq


    /// <summary>Wrappers for fitting functions that use `Array.Parallel` to run many analyses at once.</summary>
    module Parallel =

        /// <summary>A wrapper for `Bristlecone.fit` that uses Array.Parallel to run many analyses at once.</summary>
        /// <param name="engine">An estimation engine</param>
        /// <param name="endCondition">An end condition</param>
        /// <param name="model">The model / hypothesis to fit</param>
        /// <param name="timeSeries">Time-series data to fit with the model</param>
        /// <returns>A list of estimation results</returns>
        let fit engine endCondition model timeSeries =
            timeSeries
            |> Array.Parallel.map (fun g -> fit engine endCondition g model)
            |> Array.toList
