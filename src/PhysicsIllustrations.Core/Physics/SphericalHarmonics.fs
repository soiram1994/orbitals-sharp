namespace PhysicsIllustrations.Core.Physics

open System
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Core.Mathematics

/// Spherical Harmonics Y_l^m(θ, φ) - angular part of atomic wave functions
module SphericalHarmonics =

    /// Complex number representation
    type Complex = {
        Real: float
        Imag: float
    }
        with
        /// Magnitude |z|
        member this.Magnitude = sqrt (this.Real * this.Real + this.Imag * this.Imag)

        /// Magnitude squared |z|²
        member this.MagnitudeSquared = this.Real * this.Real + this.Imag * this.Imag

        /// Create complex number from real part
        static member FromReal(r: float) = { Real = r; Imag = 0.0 }

        /// Create complex number from imaginary part
        static member FromImag(i: float) = { Real = 0.0; Imag = i }

        /// Complex multiplication
        static member (*) (a: Complex, b: Complex) =
            { Real = a.Real * b.Real - a.Imag * b.Imag
              Imag = a.Real * b.Imag + a.Imag * b.Real }

        /// Complex addition
        static member (+) (a: Complex, b: Complex) =
            { Real = a.Real + b.Real; Imag = a.Imag + b.Imag }

        /// Complex subtraction
        static member (-) (a: Complex, b: Complex) =
            { Real = a.Real - b.Real; Imag = a.Imag - b.Imag }

        /// Scale by real number
        static member (*) (scalar: float, z: Complex) =
            { Real = scalar * z.Real; Imag = scalar * z.Imag }

    /// Spherical harmonic quantum numbers
    type SphericalHarmonic = {
        L: int  // Angular momentum quantum number
        M: int  // Magnetic quantum number
    }
        with
        member this.IsValid() = abs this.M <= this.L && this.L >= 0

    /// Compute normalization constant for Y_l^m
    /// N_lm = sqrt[(2l+1)/(4π) × (l-|m|)!/(l+|m|)!]
    let normalizationConstant (l: int) (m: int) : float =
        let absM = abs m
        if absM > l then
            0.0
        else
            let lf = float l
            let factor1 = (2.0 * lf + 1.0) / (4.0 * Math.PI)
            let factor2 = MathHelpers.factorial (l - absM) / MathHelpers.factorial (l + absM)
            sqrt (factor1 * factor2)

    /// Evaluate complex spherical harmonic Y_l^m(θ, φ)
    /// Y_l^m(θ,φ) = N_lm × P_l^|m|(cos θ) × e^(imφ)
    let evaluateComplex (sh: SphericalHarmonic) (theta: float<Units.rad>) (phi: float<Units.rad>) : Complex =
        let l, m = sh.L, sh.M
        if not (sh.IsValid()) then
            invalidArg "sh" (sprintf "Invalid spherical harmonic: l=%d, m=%d" l m)

        let absM = abs m
        let norm = normalizationConstant l m

        // Evaluate associated Legendre polynomial at cos(θ)
        let cosTheta = cos (float theta)
        let legendre = AssociatedLegendre.evaluate l absM cosTheta

        // Compute e^(imφ) = cos(mφ) + i×sin(mφ)
        let mPhi = float m * float phi
        let expImPhi = { Real = cos mPhi; Imag = sin mPhi }

        // Condon-Shortley phase (-1)^m for m ≥ 0
        let phase = if m >= 0 && m % 2 = 1 then -1.0 else 1.0

        // Y_l^m = phase × norm × P_l^|m| × e^(imφ)
        phase * norm * legendre * expImPhi

    /// Evaluate real spherical harmonic for visualization
    /// Uses real linear combinations:
    /// - For m = 0: Y_l^0 (already real)
    /// - For m > 0: (Y_l^m + Y_l^(-m)) / sqrt(2) = sqrt(2) × Re(Y_l^m)
    /// - For m < 0: (Y_l^|m| - Y_l^(-|m|)) / (i×sqrt(2)) = sqrt(2) × Im(Y_l^|m|)
    let evaluateReal (sh: SphericalHarmonic) (theta: float<Units.rad>) (phi: float<Units.rad>) : float =
        let l, m = sh.L, sh.M

        match m with
        | 0 ->
            // m = 0: already real, just take real part
            (evaluateComplex sh theta phi).Real

        | _ when m > 0 ->
            // m > 0: real part of Y_l^m, scaled by sqrt(2)
            let ylm = evaluateComplex sh theta phi
            sqrt 2.0 * ylm.Real

        | _ ->
            // m < 0: imaginary part of Y_l^|m|, scaled by sqrt(2)
            let absM = abs m
            let shPos = { L = l; M = absM }
            let ylm = evaluateComplex shPos theta phi
            sqrt 2.0 * ylm.Imag

    /// Evaluate real spherical harmonic using Cartesian-like naming
    /// This provides the standard chemistry textbook orbitals (px, py, pz, dxy, etc.)
    let evaluateRealNamed (l: int) (m: int) (theta: float<Units.rad>) (phi: float<Units.rad>) : float =
        let sh = { L = l; M = m }
        evaluateReal sh theta phi

    /// Convert Cartesian coordinates to spherical
    let cartesianToSpherical (x: float) (y: float) (z: float) : float * float<Units.rad> * float<Units.rad> =
        let r = sqrt (x*x + y*y + z*z)
        let theta =
            if r = 0.0 then 0.0<Units.rad>
            else acos (z / r) * 1.0<Units.rad>
        let phi = atan2 y x * 1.0<Units.rad>
        (r, theta, phi)

    /// Evaluate real spherical harmonic at Cartesian coordinates
    let evaluateRealCartesian (l: int) (m: int) (x: float) (y: float) (z: float) : float =
        let r, theta, phi = cartesianToSpherical x y z
        if r = 0.0 then
            // At origin, use limiting behavior
            if l = 0 then 1.0 / sqrt (4.0 * Math.PI)
            else 0.0
        else
            evaluateRealNamed l m theta phi

    /// Get all spherical harmonics for a given l (all m values)
    let getAllForL (l: int) : SphericalHarmonic list =
        [ for m in -l .. l -> { L = l; M = m } ]

    /// Module for predefined orbitals
    module Orbitals =

        // s orbitals (l=0)
        let s = { L = 0; M = 0 }

        // p orbitals (l=1)
        let pz = { L = 1; M = 0 }
        let px = { L = 1; M = 1 }
        let py = { L = 1; M = -1 }

        // d orbitals (l=2)
        let dz2 = { L = 2; M = 0 }
        let dxz = { L = 2; M = 1 }
        let dyz = { L = 2; M = -1 }
        let dx2y2 = { L = 2; M = 2 }
        let dxy = { L = 2; M = -2 }

        // f orbitals (l=3)
        let fz3 = { L = 3; M = 0 }
        let fxz2 = { L = 3; M = 1 }
        let fyz2 = { L = 3; M = -1 }
        let fzx2y2 = { L = 3; M = 2 }
        let fxyz = { L = 3; M = -2 }
        let fxx23y2 = { L = 3; M = 3 }
        let fy3x2y2 = { L = 3; M = -3 }

    /// Test module for verification
    module Tests =

        /// Test normalization of spherical harmonics
        /// ∫∫ |Y_l^m|² sin(θ) dθ dφ = 1
        let testNormalization (l: int) (m: int) (numSamples: int) : float =
            let sh = { L = l; M = m }
            let mutable sum = 0.0
            let dTheta = Math.PI / float numSamples
            let dPhi = 2.0 * Math.PI / float numSamples

            for i in 0 .. numSamples - 1 do
                let theta = (float i + 0.5) * dTheta * 1.0<Units.rad>
                for j in 0 .. numSamples - 1 do
                    let phi = (float j + 0.5) * dPhi * 1.0<Units.rad>
                    let ylm = evaluateComplex sh theta phi
                    let sinTheta = sin (float theta)
                    sum <- sum + ylm.MagnitudeSquared * sinTheta * dTheta * dPhi

            sum

        /// Test orthogonality of different spherical harmonics
        /// ∫∫ Y_l^m × conj(Y_l'^m') sin(θ) dθ dφ = δ_ll' δ_mm'
        let testOrthogonality (l1: int) (m1: int) (l2: int) (m2: int) (numSamples: int) : float =
            let sh1 = { L = l1; M = m1 }
            let sh2 = { L = l2; M = m2 }
            let mutable sum = 0.0
            let dTheta = Math.PI / float numSamples
            let dPhi = 2.0 * Math.PI / float numSamples

            for i in 0 .. numSamples - 1 do
                let theta = (float i + 0.5) * dTheta * 1.0<Units.rad>
                for j in 0 .. numSamples - 1 do
                    let phi = (float j + 0.5) * dPhi * 1.0<Units.rad>
                    let y1 = evaluateComplex sh1 theta phi
                    let y2 = evaluateComplex sh2 theta phi
                    // Compute Y1 × conj(Y2) = Y1 × (Re(Y2) - i×Im(Y2))
                    let product = y1.Real * y2.Real + y1.Imag * y2.Imag
                    let sinTheta = sin (float theta)
                    sum <- sum + product * sinTheta * dTheta * dPhi

            sum

        /// Test specific values at known points
        let testKnownValues() =
            let rad = 1.0<Units.rad>
            let theta0 = 0.0 * rad
            let theta90 = (Math.PI / 2.0) * rad
            let phi0 = 0.0 * rad

            [
                // Y_0^0(θ,φ) = 1/(2√π) for all θ, φ
                (0, 0, theta0, phi0, 1.0 / (2.0 * sqrt Math.PI))

                // Y_1^0(θ,φ) = √(3/4π) cos(θ)
                (1, 0, theta90, phi0, 0.0)  // cos(π/2) = 0

                // Y_1^0 at θ=0 (north pole)
                (1, 0, theta0, phi0, sqrt (3.0 / (4.0 * Math.PI)))
            ]
            |> List.map (fun (l, m, theta, phi, expected) ->
                let sh = { L = l; M = m }
                let actual = (evaluateComplex sh theta phi).Real
                let diff = abs (actual - expected)
                (l, m, expected, actual, diff < 1e-10))
