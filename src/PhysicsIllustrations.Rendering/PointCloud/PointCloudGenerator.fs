namespace PhysicsIllustrations.Rendering.PointCloud

open System
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Core.Physics

/// Point cloud generation using Monte Carlo sampling
module PointCloudGenerator =

    /// A point in 3D Cartesian space with density information
    type ColoredPoint = {
        /// Position in Cartesian coordinates (in Bohr radii or scaled)
        X: float
        Y: float
        Z: float
        /// Probability density at this point (for coloring)
        Density: float
    }
        with
        /// Distance from origin
        member this.Magnitude = sqrt (this.X * this.X + this.Y * this.Y + this.Z * this.Z)

    /// Configuration for point cloud generation
    type GenerationConfig = {
        /// Number of points to generate
        NumPoints: int
        /// Maximum radius to sample (in Bohr radii)
        MaxRadius: float
        /// Random seed for reproducibility (None for random)
        Seed: int option
        /// Use rejection sampling (slower but accurate) vs acceptance-rejection (faster)
        UseRejectionSampling: bool
    }
        with
        static member Default = {
            NumPoints = 50000
            MaxRadius = 15.0
            Seed = None
            UseRejectionSampling = true
        }

    /// Generate a point cloud using Monte Carlo rejection sampling
    /// This accurately samples from the probability density |ψ|²
    let generateWithRejection (orbital: Orbitals.Orbital) (config: GenerationConfig) : ColoredPoint array =
        let random =
            match config.Seed with
            | Some seed -> Random(seed)
            | None -> Random()

        // First, find the maximum density for normalization
        let maxRadius = config.MaxRadius * 1.0<Units.bohr>
        let maxDensity = ProbabilityDensity.findMaxDensitySpherical orbital maxRadius 50 30

        if maxDensity = 0.0 then
            [||]  // No points to generate
        else
            let points = ResizeArray<ColoredPoint>(config.NumPoints)
            let mutable generated = 0
            let mutable attempts = 0
            let maxAttempts = config.NumPoints * 100  // Prevent infinite loops

            while generated < config.NumPoints && attempts < maxAttempts do
                attempts <- attempts + 1

                // Generate random spherical coordinates
                // Sample r with probability proportional to r² (spherical volume element)
                let u = random.NextDouble()
                let r = config.MaxRadius * (u ** (1.0/3.0)) * 1.0<Units.bohr>

                // Sample θ uniformly in [0, π] with sin(θ) weighting
                let cosTheta = 2.0 * random.NextDouble() - 1.0  // Uniform in [-1, 1]
                let theta = acos cosTheta * 1.0<Units.rad>

                // Sample φ uniformly in [0, 2π]
                let phi = 2.0 * Math.PI * random.NextDouble() * 1.0<Units.rad>

                // Evaluate probability density at this point
                let point : WaveFunction.SphericalPoint = { R = r; Theta = theta; Phi = phi }
                let density = ProbabilityDensity.density orbital point

                // Rejection sampling: accept with probability density/maxDensity
                let acceptProbability = density / maxDensity
                if random.NextDouble() < acceptProbability then
                    // Convert to Cartesian coordinates
                    let rf = float r
                    let thetaf = float theta
                    let phif = float phi
                    let x = rf * sin thetaf * cos phif
                    let y = rf * sin thetaf * sin phif
                    let z = rf * cos thetaf

                    points.Add({ X = x; Y = y; Z = z; Density = density })
                    generated <- generated + 1

            points.ToArray()

    /// Generate a point cloud using simple uniform sampling (faster but less accurate)
    let generateUniform (orbital: Orbitals.Orbital) (config: GenerationConfig) : ColoredPoint array =
        let random =
            match config.Seed with
            | Some seed -> Random(seed)
            | None -> Random()

        let points = ResizeArray<ColoredPoint>(config.NumPoints)

        for i in 0 .. config.NumPoints - 1 do
            // Generate random position in sphere
            let u = random.NextDouble()
            let r = config.MaxRadius * (u ** (1.0/3.0))

            let cosTheta = 2.0 * random.NextDouble() - 1.0
            let theta = acos cosTheta

            let phi = 2.0 * Math.PI * random.NextDouble()

            // Convert to Cartesian
            let x = r * sin theta * cos phi
            let y = r * sin theta * sin phi
            let z = r * cos theta

            // Calculate density at this point
            let density = ProbabilityDensity.densityCartesian orbital x y z

            points.Add({ X = x; Y = y; Z = z; Density = density })

        points.ToArray()

    /// Generate a point cloud (chooses method based on config)
    let generate (orbital: Orbitals.Orbital) (config: GenerationConfig) : ColoredPoint array =
        if config.UseRejectionSampling then
            generateWithRejection orbital config
        else
            generateUniform orbital config

    /// Generate with default configuration
    let generateDefault (orbital: Orbitals.Orbital) (numPoints: int) : ColoredPoint array =
        let config = { GenerationConfig.Default with NumPoints = numPoints }
        generate orbital config

    /// Generate with custom radius
    let generateWithRadius (orbital: Orbitals.Orbital) (numPoints: int) (maxRadius: float) : ColoredPoint array =
        let config = {
            GenerationConfig.Default with
                NumPoints = numPoints
                MaxRadius = maxRadius
        }
        generate orbital config

    /// Filter point cloud to remove low-density points
    /// This can improve visual clarity by removing "noise"
    let filterByDensity (threshold: float) (points: ColoredPoint array) : ColoredPoint array =
        points |> Array.filter (fun p -> p.Density >= threshold)

    /// Normalize density values to [0, 1] range
    let normalizeDensities (points: ColoredPoint array) : ColoredPoint array =
        if points.Length = 0 then
            points
        else
            let maxDens = points |> Array.maxBy (fun p -> p.Density) |> fun p -> p.Density
            if maxDens = 0.0 then
                points
            else
                points |> Array.map (fun p -> { p with Density = p.Density / maxDens })

    /// Scale point cloud to fit within a specific radius
    let scaleToRadius (targetRadius: float) (points: ColoredPoint array) : ColoredPoint array =
        if points.Length = 0 then
            points
        else
            let maxDist = points |> Array.map (fun p -> p.Magnitude) |> Array.max
            if maxDist = 0.0 then
                points
            else
                let scaleFactor = targetRadius / maxDist
                points |> Array.map (fun p ->
                    { X = p.X * scaleFactor
                      Y = p.Y * scaleFactor
                      Z = p.Z * scaleFactor
                      Density = p.Density })

    /// Get statistics about a point cloud
    type PointCloudStats = {
        NumPoints: int
        MinDensity: float
        MaxDensity: float
        AvgDensity: float
        BoundingRadius: float
    }

    let getStatistics (points: ColoredPoint array) : PointCloudStats =
        if points.Length = 0 then
            {
                NumPoints = 0
                MinDensity = 0.0
                MaxDensity = 0.0
                AvgDensity = 0.0
                BoundingRadius = 0.0
            }
        else
            {
                NumPoints = points.Length
                MinDensity = points |> Array.minBy (fun p -> p.Density) |> fun p -> p.Density
                MaxDensity = points |> Array.maxBy (fun p -> p.Density) |> fun p -> p.Density
                AvgDensity = points |> Array.averageBy (fun p -> p.Density)
                BoundingRadius = points |> Array.map (fun p -> p.Magnitude) |> Array.max
            }

    /// Module for testing and debugging
    module Tests =

        /// Generate test point clouds for common orbitals
        let generateTestClouds() =
            [
                ("1s", Orbitals.CommonOrbitals.orbital1s, 10000)
                ("2s", Orbitals.CommonOrbitals.orbital2s, 15000)
                ("2p_z", Orbitals.CommonOrbitals.orbital2pz, 20000)
                ("2p_x", Orbitals.CommonOrbitals.orbital2px, 20000)
                ("3d_z2", Orbitals.CommonOrbitals.orbital3dz2, 30000)
            ]
            |> List.map (fun (name, orbital, numPoints) ->
                let points = generateDefault orbital numPoints
                let stats = getStatistics points
                (name, points, stats))

        /// Test that point cloud is approximately normalized
        /// (total probability should be close to 1)
        let testNormalization (orbital: Orbitals.Orbital) (numPoints: int) : float =
            let points = generateDefault orbital numPoints
            let totalDensity = points |> Array.sumBy (fun p -> p.Density)
            // This is approximate - Monte Carlo integration
            totalDensity / float numPoints

        /// Verify point cloud covers expected regions
        let testCoverage (orbital: Orbitals.Orbital) =
            let points = generateDefault orbital 10000
            let stats = getStatistics points
            let expectedRadius = RadialFunctions.expectedRadius orbital.N orbital.L
            (stats.BoundingRadius, float expectedRadius, stats.NumPoints)
