namespace PhysicsIllustrations.Core.Physics

open System
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Core.Mathematics

/// Probability density |ψ|² for electron location in atomic orbitals
module ProbabilityDensity =

    /// Compute probability density |ψ_nlm|²(r, θ, φ)
    /// This represents the probability per unit volume of finding the electron at a given point
    let density (orbital: Orbitals.Orbital) (point: WaveFunction.SphericalPoint) : float =
        let psi = WaveFunction.evaluate orbital point
        psi * psi

    /// Compute probability density at Cartesian coordinates
    let densityCartesian (orbital: Orbitals.Orbital) (x: float) (y: float) (z: float) : float =
        let psi = WaveFunction.evaluateCartesian orbital x y z
        psi * psi

    /// Compute probability density at Cartesian point
    let densityAtPoint (orbital: Orbitals.Orbital) (point: WaveFunction.CartesianPoint) : float =
        densityCartesian orbital point.X point.Y point.Z

    /// Compute radial probability density P(r) = r² × R²_nl(r)
    /// This is the probability of finding the electron at distance r (integrated over all angles)
    let radialDensity (n: int) (l: int) (r: float<Units.bohr>) : float =
        RadialFunctions.radialProbabilityDensity n l r

    /// Compute angular probability density |Y_l^m(θ, φ)|²
    /// This shows the angular distribution of the orbital
    let angularDensity (l: int) (m: int) (theta: float<Units.rad>) (phi: float<Units.rad>) : float =
        let ylm = SphericalHarmonics.evaluateReal { L = l; M = m } theta phi
        ylm * ylm

    /// Find maximum density in a region (useful for normalization in visualization)
    let findMaxDensity (orbital: Orbitals.Orbital) (maxRadius: float) (numSamples: int) : float =
        let mutable maxDens = 0.0
        let step = 2.0 * maxRadius / float numSamples

        for i in 0 .. numSamples - 1 do
            let x = -maxRadius + float i * step
            for j in 0 .. numSamples - 1 do
                let y = -maxRadius + float j * step
                for k in 0 .. numSamples - 1 do
                    let z = -maxRadius + float k * step
                    let dens = densityCartesian orbital x y z
                    if dens > maxDens then
                        maxDens <- dens

        maxDens

    /// Find maximum density using spherical sampling (more efficient for spherically symmetric parts)
    let findMaxDensitySpherical (orbital: Orbitals.Orbital) (maxR: float<Units.bohr>) (numSamplesR: int) (numSamplesAngular: int) : float =
        let mutable maxDens = 0.0
        let dr = maxR / float numSamplesR
        let dTheta = Math.PI / float numSamplesAngular
        let dPhi = 2.0 * Math.PI / float numSamplesAngular

        for i in 1 .. numSamplesR do
            let r = float i * dr
            for j in 0 .. numSamplesAngular - 1 do
                let theta = (float j + 0.5) * dTheta * 1.0<Units.rad>
                for k in 0 .. numSamplesAngular - 1 do
                    let phi = (float k + 0.5) * dPhi * 1.0<Units.rad>
                    let point : WaveFunction.SphericalPoint = { R = r; Theta = theta; Phi = phi }
                    let dens = density orbital point
                    if dens > maxDens then
                        maxDens <- dens

        maxDens

    /// Compute probability within a spherical shell [r, r+dr]
    let probabilityInShell (orbital: Orbitals.Orbital) (r: float<Units.bohr>) (dr: float<Units.bohr>) (numAngularSamples: int) : float =
        let dTheta = Math.PI / float numAngularSamples
        let dPhi = 2.0 * Math.PI / float numAngularSamples
        let mutable sum = 0.0

        for j in 0 .. numAngularSamples - 1 do
            let theta = (float j + 0.5) * dTheta * 1.0<Units.rad>
            for k in 0 .. numAngularSamples - 1 do
                let phi = (float k + 0.5) * dPhi * 1.0<Units.rad>
                let point : WaveFunction.SphericalPoint = { R = r; Theta = theta; Phi = phi }
                let dens = density orbital point
                let rf = float r
                let sinTheta = sin (float theta)
                // Volume element: r² sin(θ) dr dθ dφ
                sum <- sum + dens * rf * rf * sinTheta * float dr * dTheta * dPhi

        sum

    /// Compute total probability within a sphere of radius R
    /// Should approach 1.0 as R → ∞ (normalization check)
    let probabilityWithinRadius (orbital: Orbitals.Orbital) (maxR: float<Units.bohr>) (numRadialSamples: int) (numAngularSamples: int) : float =
        let dr = maxR / float numRadialSamples
        let mutable totalProb = 0.0

        for i in 1 .. numRadialSamples do
            let r = (float i - 0.5) * dr
            let prob = probabilityInShell orbital r dr numAngularSamples
            totalProb <- totalProb + prob

        totalProb

    /// Find radius containing specified percentage of probability
    /// e.g., find radius containing 90% of electron density
    let findRadiusContaining (orbital: Orbitals.Orbital) (percentage: float) (maxR: float<Units.bohr>) (numSamples: int) : float<Units.bohr> =
        let targetProb = percentage / 100.0
        let dr = maxR / float numSamples
        let numAngularSamples = 20
        let mutable cumulativeProb = 0.0

        let mutable result = maxR
        for i in 1 .. numSamples do
            let r = (float i - 0.5) * dr
            let prob = probabilityInShell orbital r dr numAngularSamples
            cumulativeProb <- cumulativeProb + prob

            if cumulativeProb >= targetProb && result = maxR then
                result <- r

        result

    /// Module for visualization helpers
    module Visualization =

        /// Generate a density map on a 2D slice (e.g., xy-plane at z=0)
        let densitySliceXY (orbital: Orbitals.Orbital) (z: float) (gridSize: int) (maxRadius: float) : float[,] =
            let grid = Array2D.create gridSize gridSize 0.0
            let step = 2.0 * maxRadius / float gridSize

            for i in 0 .. gridSize - 1 do
                let x = -maxRadius + (float i + 0.5) * step
                for j in 0 .. gridSize - 1 do
                    let y = -maxRadius + (float j + 0.5) * step
                    let dens = densityCartesian orbital x y z
                    grid.[i, j] <- dens

            grid

        /// Generate a density map on a 2D slice (xz-plane at y=0)
        let densitySliceXZ (orbital: Orbitals.Orbital) (y: float) (gridSize: int) (maxRadius: float) : float[,] =
            let grid = Array2D.create gridSize gridSize 0.0
            let step = 2.0 * maxRadius / float gridSize

            for i in 0 .. gridSize - 1 do
                let x = -maxRadius + (float i + 0.5) * step
                for j in 0 .. gridSize - 1 do
                    let z = -maxRadius + (float j + 0.5) * step
                    let dens = densityCartesian orbital x y z
                    grid.[i, j] <- dens

            grid

        /// Generate a density map on a 2D slice (yz-plane at x=0)
        let densitySliceYZ (orbital: Orbitals.Orbital) (x: float) (gridSize: int) (maxRadius: float) : float[,] =
            let grid = Array2D.create gridSize gridSize 0.0
            let step = 2.0 * maxRadius / float gridSize

            for i in 0 .. gridSize - 1 do
                let y = -maxRadius + (float i + 0.5) * step
                for j in 0 .. gridSize - 1 do
                    let z = -maxRadius + (float j + 0.5) * step
                    let dens = densityCartesian orbital x y z
                    grid.[i, j] <- dens

            grid

        /// Sample density along a line (useful for cross-section plots)
        let densityAlongLine (orbital: Orbitals.Orbital) (start: WaveFunction.CartesianPoint) (end': WaveFunction.CartesianPoint) (numPoints: int) : (float * float) array =
            [| for i in 0 .. numPoints - 1 do
                let t = float i / float (numPoints - 1)
                let x = start.X + t * (end'.X - start.X)
                let y = start.Y + t * (end'.Y - start.Y)
                let z = start.Z + t * (end'.Z - start.Z)
                let distance = sqrt ((x - start.X) ** 2.0 + (y - start.Y) ** 2.0 + (z - start.Z) ** 2.0)
                let dens = densityCartesian orbital x y z
                (distance, dens) |]

        /// Create isosurface points (points where density equals a threshold)
        /// This is a simple sampling approach - returns points near the isosurface
        let isosurfacePoints (orbital: Orbitals.Orbital) (threshold: float) (gridSize: int) (maxRadius: float) (tolerance: float) : WaveFunction.CartesianPoint list =
            let step = 2.0 * maxRadius / float gridSize
            let points = ResizeArray<WaveFunction.CartesianPoint>()

            for i in 0 .. gridSize - 1 do
                let x = -maxRadius + (float i + 0.5) * step
                for j in 0 .. gridSize - 1 do
                    let y = -maxRadius + (float j + 0.5) * step
                    for k in 0 .. gridSize - 1 do
                        let z = -maxRadius + (float k + 0.5) * step
                        let dens = densityCartesian orbital x y z
                        if abs (dens - threshold) < tolerance then
                            points.Add({ X = x; Y = y; Z = z })

            points |> List.ofSeq

    /// Test module
    module Tests =

        /// Test normalization: ∫∫∫ |ψ|² dV = 1
        let testNormalization (orbital: Orbitals.Orbital) (maxR: float<Units.bohr>) (numSamples: int) : float =
            probabilityWithinRadius orbital maxR numSamples 20

        /// Test that density is non-negative everywhere
        let testNonNegativity (orbital: Orbitals.Orbital) (maxRadius: float) (numSamples: int) : bool =
            let step = 2.0 * maxRadius / float numSamples
            let mutable allNonNegative = true

            for i in 0 .. numSamples - 1 do
                let x = -maxRadius + float i * step
                for j in 0 .. numSamples - 1 do
                    let y = -maxRadius + float j * step
                    for k in 0 .. numSamples - 1 do
                        let z = -maxRadius + float k * step
                        let dens = densityCartesian orbital x y z
                        if dens < -1e-10 then
                            allNonNegative <- false

            allNonNegative

        /// Compare radial density with analytical expectation
        let compareRadialDensity() =
            // For 1s orbital, maximum should be at origin
            let r_values = [| 0.0<Units.bohr>; 0.5<Units.bohr>; 1.0<Units.bohr>; 2.0<Units.bohr> |]
            let densities = r_values |> Array.map (radialDensity 1 0)
            densities
