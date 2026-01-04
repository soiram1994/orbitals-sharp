namespace PhysicsIllustrations.Core.Physics

open System
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Core.Mathematics

/// Radial wave functions R_nl(r) for hydrogen-like atoms
module RadialFunctions =

    /// Compute the radial wave function R_nl(r) for hydrogen-like atoms
    /// R_nl(r) = N_nl × ρ^l × e^(-ρ/2) × L_{n-l-1}^{2l+1}(ρ)
    /// where ρ = 2r/n (in atomic units, Bohr radii)
    /// Parameters:
    ///   n - principal quantum number (n ≥ 1)
    ///   l - angular momentum quantum number (0 ≤ l < n)
    ///   r - radial distance in Bohr radii
    /// Returns: Value of R_nl(r)
    let evaluate (n: int) (l: int) (r: float<Units.bohr>) : float =
        if n < 1 then
            invalidArg "n" "Principal quantum number n must be >= 1"
        if l < 0 || l >= n then
            invalidArg "l" (sprintf "Angular momentum l must satisfy 0 <= l < n (got l=%d, n=%d)" l n)

        let nf = float n
        let lf = float l
        let rf = float r

        // Normalized radial coordinate ρ = 2r/n
        let rho = 2.0 * rf / nf

        // Normalization constant
        // N_nl = sqrt[(2/n)³ × (n-l-1)! / (2n × ((n+l)!))]
        let normFactor =
            let factor1 = pown (2.0 / nf) 3
            let factor2 = MathHelpers.factorial (n - l - 1)
            let factor3 = 2.0 * nf * MathHelpers.factorial (n + l)
            sqrt (factor1 * factor2 / factor3)

        // Associated Laguerre polynomial L_{n-l-1}^{2l+1}(ρ)
        let laguerreN = n - l - 1
        let laguerreK = 2 * l + 1
        let laguerre = LaguerrePolynomials.associated laguerreN laguerreK rho

        // Complete radial function
        // R_nl(r) = N_nl × ρ^l × e^(-ρ/2) × L_{n-l-1}^{2l+1}(ρ)
        normFactor * pown rho l * exp (-rho / 2.0) * laguerre

    /// Compute radial probability density r² × R_nl²(r)
    /// This gives the probability of finding the electron at distance r
    /// The radial probability is obtained by integrating over angles
    let radialProbabilityDensity (n: int) (l: int) (r: float<Units.bohr>) : float =
        let rnl = evaluate n l r
        let rf = float r
        rf * rf * rnl * rnl

    /// Find the radius of maximum radial probability for a given orbital
    /// This is useful for visualization scaling
    let findMaxProbabilityRadius (n: int) (l: int) (maxR: float<Units.bohr>) (numSamples: int) : float<Units.bohr> =
        let mutable maxProb = 0.0
        let mutable maxRadius = 0.0<Units.bohr>
        let dr = maxR / float numSamples

        for i in 1 .. numSamples do
            let r = float i * dr
            let prob = radialProbabilityDensity n l r
            if prob > maxProb then
                maxProb <- prob
                maxRadius <- r

        maxRadius

    /// Get the expected radius <r> for an orbital
    /// <r> = n² × [1 + 0.5 × (1 - l(l+1)/n²)] in Bohr radii
    let expectedRadius (n: int) (l: int) : float<Units.bohr> =
        let nf = float n
        let lf = float l
        let factor = 1.0 + 0.5 * (1.0 - lf * (lf + 1.0) / (nf * nf))
        (nf * nf * factor) * 1.0<Units.bohr>

    /// Get a reasonable maximum radius for visualization (where probability becomes negligible)
    /// We use approximately 3-4 times the expected radius
    let visualizationRadius (n: int) (l: int) : float<Units.bohr> =
        let rExpected = expectedRadius n l
        4.0 * rExpected

    /// Compute the derivative of the radial function dR/dr
    let derivative (n: int) (l: int) (r: float<Units.bohr>) : float =
        if n < 1 || l < 0 || l >= n then
            0.0
        else
            let rf = float r
            let nf = float n
            let rho = 2.0 * rf / nf

            // Use numerical derivative for simplicity (more stable)
            let dr = 0.0001<Units.bohr>
            let r1 = r - dr / 2.0
            let r2 = r + dr / 2.0
            let rnl1 = evaluate n l r1
            let rnl2 = evaluate n l r2
            (rnl2 - rnl1) / float dr

    /// Module for common radial functions
    module Common =

        /// 1s orbital: R_10(r)
        let r1s (r: float<Units.bohr>) = evaluate 1 0 r

        /// 2s orbital: R_20(r)
        let r2s (r: float<Units.bohr>) = evaluate 2 0 r

        /// 2p orbital: R_21(r)
        let r2p (r: float<Units.bohr>) = evaluate 2 1 r

        /// 3s orbital: R_30(r)
        let r3s (r: float<Units.bohr>) = evaluate 3 0 r

        /// 3p orbital: R_31(r)
        let r3p (r: float<Units.bohr>) = evaluate 3 1 r

        /// 3d orbital: R_32(r)
        let r3d (r: float<Units.bohr>) = evaluate 3 2 r

        /// 4s orbital: R_40(r)
        let r4s (r: float<Units.bohr>) = evaluate 4 0 r

    /// Test module for verification
    module Tests =

        /// Test normalization: ∫₀^∞ r² R_nl²(r) dr = 1
        let testNormalization (n: int) (l: int) (maxR: float<Units.bohr>) (numSamples: int) : float =
            let dr = maxR / float numSamples
            let mutable sum = 0.0

            for i in 1 .. numSamples do
                let r = (float i - 0.5) * dr
                let rnl = evaluate n l r
                let rf = float r
                sum <- sum + rf * rf * rnl * rnl * float dr

            sum

        /// Test radial function values at origin
        let testAtOrigin() =
            [
                // R_10(0) = 2
                (1, 0, 0.0<Units.bohr>, 2.0)

                // R_20(0) = 1/√2
                (2, 0, 0.0<Units.bohr>, 1.0 / sqrt 2.0)

                // R_nl(0) = 0 for l > 0 (due to ρ^l term)
                (2, 1, 0.0<Units.bohr>, 0.0)
                (3, 1, 0.0<Units.bohr>, 0.0)
                (3, 2, 0.0<Units.bohr>, 0.0)
            ]
            |> List.map (fun (n, l, r, expected) ->
                let actual = evaluate n l r
                let diff = abs (actual - expected)
                (n, l, expected, actual, diff < 1e-10 || (expected = 0.0 && abs actual < 1e-10)))

        /// Test that R_nl has the correct number of radial nodes
        /// Number of radial nodes = n - l - 1
        let countRadialNodes (n: int) (l: int) (maxR: float<Units.bohr>) (numSamples: int) : int =
            let dr = maxR / float numSamples
            let mutable nodeCount = 0
            let mutable previousSign = 0.0

            for i in 1 .. numSamples do
                let r = float i * dr
                let rnl = evaluate n l r
                if i = 1 then
                    previousSign <- rnl
                else
                    if sign rnl <> sign previousSign && abs rnl > 1e-10 then
                        nodeCount <- nodeCount + 1
                        previousSign <- rnl

            nodeCount

        /// Find positions of radial nodes
        let findRadialNodes (n: int) (l: int) (maxR: float<Units.bohr>) (numSamples: int) : float<Units.bohr> list =
            let dr = maxR / float numSamples
            let nodes = ResizeArray<float<Units.bohr>>()
            let mutable previousValue = evaluate n l dr
            let mutable previousSign = sign previousValue

            for i in 2 .. numSamples do
                let r = float i * dr
                let value = evaluate n l r
                let currentSign = sign value

                if currentSign <> previousSign && abs value > 1e-10 then
                    // Found a node, refine using bisection
                    let r1 = float (i - 1) * dr
                    let r2 = r
                    // Simple linear interpolation for node position
                    let nodeR = (r1 + r2) / 2.0
                    nodes.Add(nodeR)
                    previousSign <- currentSign

                previousValue <- value

            nodes |> List.ofSeq

        /// Get maximum value of radial function (useful for normalization in plots)
        let getMaxValue (n: int) (l: int) (maxR: float<Units.bohr>) (numSamples: int) : float =
            let dr = maxR / float numSamples
            let mutable maxVal = 0.0

            for i in 1 .. numSamples do
                let r = float i * dr
                let rnl = evaluate n l r
                if abs rnl > maxVal then
                    maxVal <- abs rnl

            maxVal
