namespace PhysicsIllustrations.Core.Mathematics

open System
open MathHelpers

/// Laguerre Polynomials and Associated Laguerre Polynomials
/// Used in radial wave functions for hydrogen-like atoms
module LaguerrePolynomials =

    /// Compute standard Laguerre polynomial L_n(x) using recurrence relation
    /// Parameters:
    ///   n - degree (n >= 0)
    ///   x - argument (typically x >= 0)
    /// Returns: Value of L_n(x)
    let rec evaluate (n: int) (x: float) : float =
        if n < 0 then
            invalidArg "n" "Degree n must be non-negative"

        match n with
        | 0 -> 1.0                                    // L_0(x) = 1
        | 1 -> 1.0 - x                                // L_1(x) = 1 - x
        | _ ->
            // Recurrence: (n+1)*L_(n+1)(x) = (2n+1-x)*L_n(x) - n*L_(n-1)(x)
            let ln = evaluate (n - 1) x
            let ln1 = evaluate (n - 2) x
            ((float (2*n - 1) - x) * ln - float (n - 1) * ln1) / float n

    /// Compute associated Laguerre polynomial L_n^k(x)
    /// This is used in quantum mechanics for radial wave functions
    /// Parameters:
    ///   n - degree (n >= 0)
    ///   k - order (k >= 0)
    ///   x - argument (typically x >= 0)
    /// Returns: Value of L_n^k(x)
    let rec associated (n: int) (k: int) (x: float) : float =
        if n < 0 then
            invalidArg "n" "Degree n must be non-negative"
        if k < 0 then
            invalidArg "k" "Order k must be non-negative"

        match n, k with
        | 0, _ -> 1.0  // L_0^k(x) = 1 for all k

        | _, 0 ->
            // L_n^0(x) = L_n(x) (standard Laguerre)
            evaluate n x

        | _, _ ->
            // Recurrence relation for associated Laguerre polynomials:
            // (n+1)*L_(n+1)^k(x) = (2n+k+1-x)*L_n^k(x) - (n+k)*L_(n-1)^k(x)
            match n with
            | 0 -> 1.0
            | 1 -> float (1 + k) - x
            | _ ->
                let ln = associated (n - 1) k x
                let ln1 = associated (n - 2) k x
                let numerator =
                    (float (2*n + k - 1) - x) * ln -
                    float (n + k - 1) * ln1
                numerator / float n

    /// Alternative computation using the explicit formula
    /// L_n^k(x) = sum_{m=0}^{n} (-1)^m * C(n+k, n-m) * x^m / m!
    /// This is less efficient but useful for verification
    let associatedExplicit (n: int) (k: int) (x: float) : float =
        if n < 0 || k < 0 then
            invalidArg "n or k" "Both n and k must be non-negative"

        let mutable sum = 0.0
        for m = 0 to n do
            let coeff = binomialCoefficient (n + k) (n - m)
            let term = coeff * pown x m / factorial m
            let sign = if m % 2 = 0 then 1.0 else -1.0
            sum <- sum + sign * term
        sum

    /// Compute derivative of Laguerre polynomial d/dx L_n(x)
    let derivative (n: int) (x: float) : float =
        if n <= 0 then
            0.0  // L_0'(x) = 0
        else
            // d/dx L_n(x) = -L_(n-1)^1(x)
            -associated (n - 1) 1 x

    /// Compute derivative of associated Laguerre polynomial d/dx L_n^k(x)
    let associatedDerivative (n: int) (k: int) (x: float) : float =
        if n <= 0 then
            0.0
        else
            // d/dx L_n^k(x) = -L_(n-1)^(k+1)(x)
            -associated (n - 1) (k + 1) x

    /// Create memoized version for performance
    let memoizedAssociated =
        let cache = System.Collections.Generic.Dictionary<int * int * float, float>()
        fun n k x ->
            let key = (n, k, x)
            match cache.TryGetValue(key) with
            | true, value -> value
            | false, _ ->
                let value = associated n k x
                cache.[key] <- value
                value

    /// Compute the radial function normalization factor
    /// This combines with the Laguerre polynomial for quantum wave functions
    let radialNormalization (n: int) (l: int) : float =
        if l >= n then
            invalidArg "l" "Angular momentum l must be less than n"

        // N_nl = sqrt[(n-l-1)! / (2n * ((n+l)!)^3)]
        let numerator = factorial (n - l - 1)
        let denominator = 2.0 * float n * pown (factorial (n + l)) 3
        sqrt (numerator / denominator)

    /// Test module for verification
    module Tests =

        /// Test standard Laguerre polynomials at x=0
        let testLaguerreAtZero() =
            [
                (0, 1.0)    // L_0(0) = 1
                (1, 1.0)    // L_1(0) = 1
                (2, 1.0)    // L_2(0) = 1
                (3, 1.0)    // L_3(0) = 1
            ]
            |> List.map (fun (n, expected) ->
                let actual = evaluate n 0.0
                let diff = abs (actual - expected)
                (n, expected, actual, diff < 1e-10))

        /// Test associated Laguerre polynomials at x=0
        let testAssociatedAtZero() =
            [
                (0, 0, 1.0)      // L_0^0(0) = 1
                (1, 0, 1.0)      // L_1^0(0) = 1
                (0, 1, 1.0)      // L_0^1(0) = 1
                (1, 1, 2.0)      // L_1^1(0) = 2
                (2, 1, 3.0)      // L_2^1(0) = 3
            ]
            |> List.map (fun (n, k, expected) ->
                let actual = associated n k 0.0
                let diff = abs (actual - expected)
                (n, k, expected, actual, diff < 1e-10))

        /// Compare recurrence and explicit methods
        let compareMethods n k x =
            let recurrence = associated n k x
            let explicit = associatedExplicit n k x
            let diff = abs (recurrence - explicit)
            (recurrence, explicit, diff < 1e-8)
