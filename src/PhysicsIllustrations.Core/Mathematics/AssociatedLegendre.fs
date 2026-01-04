namespace PhysicsIllustrations.Core.Mathematics

open System
open MathHelpers

/// Associated Legendre Polynomials P_l^m(x)
/// Used in spherical harmonics for quantum mechanics
module AssociatedLegendre =

    /// Compute associated Legendre polynomial P_l^m(x) using recurrence relations
    /// Parameters:
    ///   l - degree (l >=0)
    ///   m - order (0 <= |m| <= l)
    ///   x - argument (-1 <= x <= 1, typically cos(theta))
    /// Returns: Value of P_l^m(x)
    let rec evaluate (l: int) (m: int) (x: float) : float =
        // Ensure m is non-negative (we handle sign separately if needed)
        let m = System.Math.Abs(m)

        // Validate inputs
        if l < 0 then
            invalidArg "l" "Degree l must be non-negative"
        if m > l then
            0.0  // P_l^m = 0 when m > l
        else
            match l, m with
            // Base cases
            | 0, 0 -> 1.0  // P_0^0(x) = 1

            | 1, 0 -> x    // P_1^0(x) = x
            | 1, 1 -> -sqrt (1.0 - x*x)  // P_1^1(x) = -(1-x²)^(1/2)

            // Diagonal elements: P_m^m(x)
            | _, _ when m = l ->
                // P_m^m(x) = (-1)^m * (2m-1)!! * (1-x²)^(m/2)
                let doubleFact = doubleFactorial (2 * m - 1)
                let sign = if m % 2 = 0 then 1.0 else -1.0
                sign * doubleFact * Math.Pow(1.0 - x*x, float m / 2.0)

            // Off-diagonal elements: P_l^(l-1)(x)
            | _, _ when m = l - 1 ->
                // P_l^(l-1)(x) = x * (2l-1) * P_(l-1)^(l-1)(x)
                x * float (2 * l - 1) * evaluate (l - 1) (l - 1) x

            // General recurrence relation for P_l^m(x)
            | _, _ ->
                // P_l^m(x) = [(2l-1) * x * P_(l-1)^m(x) - (l+m-1) * P_(l-2)^m(x)] / (l-m)
                let numerator =
                    float (2 * l - 1) * x * evaluate (l - 1) m x -
                    float (l + m - 1) * evaluate (l - 2) m x
                numerator / float (l - m)

    /// Compute associated Legendre polynomial with proper normalization
    /// This includes the Condon-Shortley phase (-1)^m
    let evaluateNormalized (l: int) (m: int) (x: float) : float =
        let absM = System.Math.Abs(m)
        if absM > l then
            0.0
        else
            // Condon-Shortley phase
            let phase = if m >= 0 && m % 2 = 1 then -1.0 else 1.0
            phase * evaluate l absM x

    /// Compute derivative of associated Legendre polynomial
    /// d/dx P_l^m(x)
    let derivative (l: int) (m: int) (x: float) : float =
        let absM = System.Math.Abs(m)
        if absM > l then
            0.0
        elif absM = l then
            // For P_l^l, use direct formula
            float l * x * evaluate l absM x / (x*x - 1.0)
        else
            // Use recurrence relation:
            // (x² - 1) dP_l^m/dx = l*x*P_l^m - (l+m)*P_(l-1)^m
            let plm = evaluate l absM x
            let plm1 = evaluate (l - 1) absM x
            (float l * x * plm - float (l + absM) * plm1) / (x*x - 1.0)

    /// Create a memoized version of the evaluate function for better performance
    let memoizedEvaluate =
        let cache = System.Collections.Generic.Dictionary<int * int * float, float>()
        fun l m x ->
            let key = (l, m, x)
            match cache.TryGetValue(key) with
            | true, value -> value
            | false, _ ->
                let value = evaluate l m x
                cache.[key] <- value
                value

    /// Test function to verify correctness against known values
    module Tests =

        /// Test P_l^m at x=0 for specific l,m values
        let testAtZero() =
            [
                (0, 0, 1.0)      // P_0^0(0) = 1
                (1, 0, 0.0)      // P_1^0(0) = 0
                (1, 1, -1.0)     // P_1^1(0) = -1
                (2, 0, -0.5)     // P_2^0(0) = -1/2
                (2, 1, 0.0)      // P_2^1(0) = 0
            ]
            |> List.map (fun (l, m, expected) ->
                let actual = evaluate l m 0.0
                let diff = abs (actual - expected)
                (l, m, expected, actual, diff < 1e-10))

        /// Test P_l^m at x=1 (should be specific values)
        let testAtOne() =
            [
                (0, 0, 1.0)      // P_l^0(1) = 1 for all l
                (1, 0, 1.0)
                (2, 0, 1.0)
                (3, 0, 1.0)
                (1, 1, 0.0)      // P_l^m(1) = 0 for m > 0
                (2, 1, 0.0)
                (3, 2, 0.0)
            ]
            |> List.map (fun (l, m, expected) ->
                let actual = evaluate l m 1.0
                let diff = abs (actual - expected)
                (l, m, expected, actual, diff < 1e-10))
