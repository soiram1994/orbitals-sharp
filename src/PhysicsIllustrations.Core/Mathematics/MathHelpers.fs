namespace PhysicsIllustrations.Core.Mathematics

open System

/// Basic mathematical helper functions
module MathHelpers =

    /// Compute factorial: n! = n × (n-1) × ... × 2 × 1
    /// Uses memoization for performance
    let factorial (n: int) =
        if n < 0 then
            invalidArg "n" "Factorial is not defined for negative numbers"

        let rec factorialRec n acc =
            match n with
            | 0 | 1 -> acc
            | _ -> factorialRec (n - 1) (acc * float n)

        factorialRec n 1.0

    /// Compute double factorial: n!! = n × (n-2) × (n-4) × ...
    /// For even n: n!! = n × (n-2) × ... × 4 × 2
    /// For odd n: n!! = n × (n-2) × ... × 3 × 1
    let doubleFactorial (n: int) =
        if n < -1 then
            invalidArg "n" "Double factorial is not defined for n < -1"

        match n with
        | -1 | 0 -> 1.0
        | 1 -> 1.0
        | _ ->
            let rec doubleFact n acc =
                match n with
                | 0 | 1 -> acc
                | _ -> doubleFact (n - 2) (acc * float n)
            doubleFact n 1.0

    /// Compute binomial coefficient: C(n, k) = n! / (k! × (n-k)!)
    let binomialCoefficient (n: int) (k: int) =
        if k < 0 || k > n then
            0.0
        elif k = 0 || k = n then
            1.0
        else
            // Use the more efficient formula to avoid overflow
            let k = min k (n - k)
            let rec binom n k acc i =
                if i > k then acc
                else binom n k (acc * float (n - i + 1) / float i) (i + 1)
            binom n k 1.0 1

    /// Compute power with integer exponent: x^n
    let inline pown (x: 'a) (n: int) = Math.Pow(float x, float n)

    /// Compute square root
    let inline sqrt (x: float) = Math.Sqrt(x)

    /// Compute exponential: e^x
    let inline exp (x: float) = Math.Exp(x)

    /// Compute sine
    let inline sin (x: float) = Math.Sin(x)

    /// Compute cosine
    let inline cos (x: float) = Math.Cos(x)

    /// Compute absolute value
    let inline abs (x: float) = Math.Abs(x)

    /// Value of π
    let pi = Math.PI

    /// Value of e (Euler's number)
    let e = Math.E

    /// Compute the sign of a number (-1, 0, or 1)
    let sign (x: float) =
        if x > 0.0 then 1.0
        elif x < 0.0 then -1.0
        else 0.0

    /// Check if two floating point numbers are approximately equal
    let approxEqual (epsilon: float) (a: float) (b: float) =
        abs (a - b) < epsilon

    /// Check if a number is approximately zero
    let approxZero (epsilon: float) (x: float) =
        abs x < epsilon

    /// Clamp a value between min and max
    let inline clamp (minVal: 'a) (maxVal: 'a) (value: 'a) =
        max minVal (min maxVal value)

    /// Linear interpolation between two values
    let inline lerp (a: float) (b: float) (t: float) =
        a + (b - a) * t

    /// Compute the greatest common divisor using Euclid's algorithm
    let rec gcd (a: int) (b: int) =
        if b = 0 then System.Math.Abs(a)
        else gcd b (a % b)

    /// Compute the least common multiple
    let lcm (a: int) (b: int) =
        if a = 0 || b = 0 then 0
        else System.Math.Abs(a * b) / gcd a b

    /// Memoization helper for expensive computations
    let memoize (f: 'a -> 'b) =
        let cache = System.Collections.Generic.Dictionary<'a, 'b>()
        fun x ->
            match cache.TryGetValue(x) with
            | true, value -> value
            | false, _ ->
                let value = f x
                cache.[x] <- value
                value
