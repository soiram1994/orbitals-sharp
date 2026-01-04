namespace PhysicsIllustrations.Core.Physics

open System
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Core.Mathematics

/// Complete wave function ψ_nlm(r, θ, φ) for hydrogen-like atoms
module WaveFunction =

    /// Point in 3D space using spherical coordinates
    type SphericalPoint = {
        R: float<Units.bohr>      // Radial distance
        Theta: float<Units.rad>   // Polar angle (0 to π)
        Phi: float<Units.rad>     // Azimuthal angle (0 to 2π)
    }
        with
        /// Convert to Cartesian coordinates
        member this.ToCartesian() =
            let r = float this.R
            let theta = float this.Theta
            let phi = float this.Phi
            let x = r * sin theta * cos phi
            let y = r * sin theta * sin phi
            let z = r * cos theta
            (x, y, z)

        /// Create from Cartesian coordinates
        static member FromCartesian(x: float, y: float, z: float) =
            let r = sqrt (x*x + y*y + z*z) * 1.0<Units.bohr>
            let theta =
                if r = 0.0<Units.bohr> then 0.0<Units.rad>
                else acos (z / sqrt (x*x + y*y + z*z)) * 1.0<Units.rad>
            let phi = atan2 y x * 1.0<Units.rad>
            { R = r; Theta = theta; Phi = phi }

    /// Point in 3D space using Cartesian coordinates
    type CartesianPoint = {
        X: float
        Y: float
        Z: float
    }
        with
        /// Convert to spherical coordinates
        member this.ToSpherical() =
            SphericalPoint.FromCartesian(this.X, this.Y, this.Z)

        /// Distance from origin
        member this.Magnitude = sqrt (this.X * this.X + this.Y * this.Y + this.Z * this.Z)

    /// Evaluate the complete wave function ψ_nlm(r, θ, φ)
    /// ψ_nlm = R_nl(r) × Y_l^m(θ, φ)
    /// Returns the real-valued wave function (using real spherical harmonics)
    let evaluate (orbital: Orbitals.Orbital) (point: SphericalPoint) : float =
        let n = orbital.N
        let l = orbital.L
        let m = orbital.M

        // Radial part
        let radial = RadialFunctions.evaluate n l point.R

        // Angular part (real spherical harmonic)
        let angular = SphericalHarmonics.evaluateReal { L = l; M = m } point.Theta point.Phi

        // Complete wave function
        radial * angular

    /// Evaluate wave function at Cartesian coordinates
    let evaluateCartesian (orbital: Orbitals.Orbital) (x: float) (y: float) (z: float) : float =
        let point = SphericalPoint.FromCartesian(x, y, z)
        evaluate orbital point

    /// Evaluate wave function at Cartesian point
    let evaluateAtPoint (orbital: Orbitals.Orbital) (point: CartesianPoint) : float =
        evaluateCartesian orbital point.X point.Y point.Z

    /// Get the quantum numbers from an orbital
    let getQuantumNumbers (orbital: Orbitals.Orbital) =
        (orbital.N, orbital.L, orbital.M)

    /// Evaluate wave function using quantum numbers directly
    let evaluateFromQuantumNumbers (n: int) (l: int) (m: int) (point: SphericalPoint) : float =
        let orbital = Orbitals.Helpers.create n l m
        evaluate orbital point

    /// Module for visualization helpers
    module Visualization =

        /// Sample the wave function on a grid in 3D space
        /// Returns array of (x, y, z, ψ) tuples
        let sampleOnGrid (orbital: Orbitals.Orbital) (gridSize: int) (maxRadius: float) : (float * float * float * float) array =
            let step = 2.0 * maxRadius / float gridSize
            let points = ResizeArray<float * float * float * float>()

            for i in 0 .. gridSize - 1 do
                let x = -maxRadius + float i * step
                for j in 0 .. gridSize - 1 do
                    let y = -maxRadius + float j * step
                    for k in 0 .. gridSize - 1 do
                        let z = -maxRadius + float k * step
                        let psi = evaluateCartesian orbital x y z
                        points.Add((x, y, z, psi))

            points.ToArray()

        /// Sample wave function along a radial line (useful for plotting)
        let sampleRadial (orbital: Orbitals.Orbital) (theta: float<Units.rad>) (phi: float<Units.rad>)
                        (maxR: float<Units.bohr>) (numPoints: int) : (float<Units.bohr> * float) array =
            [| for i in 0 .. numPoints - 1 do
                let r = (float i / float (numPoints - 1)) * maxR
                let point = { R = r; Theta = theta; Phi = phi }
                let psi = evaluate orbital point
                (r, psi) |]

        /// Find the maximum absolute value of wave function in a region
        /// Useful for normalization in visualization
        let findMaxAbsValue (orbital: Orbitals.Orbital) (maxRadius: float) (numSamples: int) : float =
            let mutable maxVal = 0.0
            let step = 2.0 * maxRadius / float numSamples

            for i in 0 .. numSamples - 1 do
                let x = -maxRadius + float i * step
                for j in 0 .. numSamples - 1 do
                    let y = -maxRadius + float j * step
                    for k in 0 .. numSamples - 1 do
                        let z = -maxRadius + float k * step
                        let psi = evaluateCartesian orbital x y z
                        if abs psi > maxVal then
                            maxVal <- abs psi

            maxVal

    /// Test module
    module Tests =

        /// Test wave function values at specific points
        let testSpecificPoints() =
            let orbital1s = Orbitals.CommonOrbitals.orbital1s

            [
                // Test 1s at origin (should be non-zero)
                (orbital1s, { R = 0.0<Units.bohr>; Theta = 0.0<Units.rad>; Phi = 0.0<Units.rad> }, true)

                // Test 1s at some distance
                (orbital1s, { R = 1.0<Units.bohr>; Theta = 0.0<Units.rad>; Phi = 0.0<Units.rad> }, true)
            ]
            |> List.map (fun (orb, point, shouldBeNonZero) ->
                let psi = evaluate orb point
                if shouldBeNonZero then
                    abs psi > 1e-10
                else
                    abs psi < 1e-10)

        /// Test symmetry properties
        /// For s orbitals, ψ should be spherically symmetric
        let testSphericalSymmetry (orbital: Orbitals.Orbital) (r: float<Units.bohr>) : bool =
            if orbital.L <> 0 then
                true  // Only test s orbitals
            else
                let rad = 1.0<Units.rad>
                let angles = [
                    (0.0 * rad, 0.0 * rad)
                    ((Math.PI/4.0) * rad, 0.0 * rad)
                    ((Math.PI/2.0) * rad, 0.0 * rad)
                    ((Math.PI/4.0) * rad, (Math.PI/4.0) * rad)
                ]

                let values =
                    angles
                    |> List.map (fun (theta, phi) ->
                        let point = { R = r; Theta = theta; Phi = phi }
                        evaluate orbital point)

                // All values should be approximately equal for s orbital
                let first = values.[0]
                values |> List.forall (fun v -> abs (v - first) < 1e-8)

        /// Test orthogonality (should integrate to 0 for different orbitals)
        let testOrthogonality (orbital1: Orbitals.Orbital) (orbital2: Orbitals.Orbital) (maxR: float<Units.bohr>) (numSamples: int) : float =
            let dr = maxR / float numSamples
            let dTheta = Math.PI / float numSamples
            let dPhi = 2.0 * Math.PI / float numSamples
            let mutable sum = 0.0

            for i in 1 .. numSamples do
                let r = (float i - 0.5) * dr
                for j in 0 .. numSamples - 1 do
                    let theta = (float j + 0.5) * dTheta * 1.0<Units.rad>
                    for k in 0 .. numSamples - 1 do
                        let phi = (float k + 0.5) * dPhi * 1.0<Units.rad>
                        let point = { R = r; Theta = theta; Phi = phi }
                        let psi1 = evaluate orbital1 point
                        let psi2 = evaluate orbital2 point
                        let rf = float r
                        let sinTheta = sin (float theta)
                        sum <- sum + psi1 * psi2 * rf * rf * sinTheta * float dr * dTheta * dPhi

            sum
