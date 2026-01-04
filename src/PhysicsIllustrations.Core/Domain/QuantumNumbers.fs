namespace PhysicsIllustrations.Core.Domain

/// Quantum numbers for atomic orbitals
module QuantumNumbers =

    /// Principal quantum number (n ≥ 1)
    /// Determines the energy level and size of the orbital
    type PrincipalQuantumNumber = int

    /// Angular momentum quantum number (l = 0, 1, 2, 3, ... for s, p, d, f, ...)
    /// Determines the shape of the orbital (0 ≤ l < n)
    type AngularQuantumNumber = int

    /// Magnetic quantum number (m = -l, -l+1, ..., -1, 0, 1, ..., l-1, l)
    /// Determines the orientation of the orbital (|m| ≤ l)
    type MagneticQuantumNumber = int

    /// Complete set of quantum numbers for an atomic orbital
    type QuantumNumbers = {
        /// Principal quantum number (n ≥ 1)
        N: PrincipalQuantumNumber
        /// Angular momentum quantum number (0 ≤ l < n)
        L: AngularQuantumNumber
        /// Magnetic quantum number (|m| ≤ l)
        M: MagneticQuantumNumber
    }
        with
        /// Validates that quantum numbers satisfy physical constraints:
        /// n ≥ 1, 0 ≤ l < n, |m| ≤ l
        member this.IsValid() =
            this.N >= 1 &&
            this.L >= 0 && this.L < this.N &&
            abs this.M <= this.L

        /// Returns a human-readable string representation (e.g., "n=2, l=1, m=0")
        override this.ToString() =
            sprintf "n=%d, l=%d, m=%d" this.N this.L this.M

    /// Orbital type based on angular momentum quantum number
    type OrbitalType =
        | S  // l = 0
        | P  // l = 1
        | D  // l = 2
        | F  // l = 3
        | G  // l = 4
        | H  // l = 5
        with
        /// Convert orbital type to angular momentum quantum number
        member this.ToAngularNumber() =
            match this with
            | S -> 0
            | P -> 1
            | D -> 2
            | F -> 3
            | G -> 4
            | H -> 5

        /// Convert orbital type to string (lowercase)
        override this.ToString() =
            match this with
            | S -> "s"
            | P -> "p"
            | D -> "d"
            | F -> "f"
            | G -> "g"
            | H -> "h"

        /// Get orbital type name (uppercase)
        member this.ToName() =
            match this with
            | S -> "S"
            | P -> "P"
            | D -> "D"
            | F -> "F"
            | G -> "G"
            | H -> "H"

    /// Helper functions for working with quantum numbers
    module Helpers =

        /// Convert angular momentum quantum number to orbital type
        let orbitalTypeFromL (l: AngularQuantumNumber) =
            match l with
            | 0 -> S
            | 1 -> P
            | 2 -> D
            | 3 -> F
            | 4 -> G
            | 5 -> H
            | _ -> failwithf "Unsupported angular momentum quantum number: %d" l

        /// Get orbital type name from angular momentum quantum number
        let orbitalNameFromL (l: AngularQuantumNumber) =
            orbitalTypeFromL l |> string

        /// Create quantum numbers with validation
        let create (n: int) (l: int) (m: int) =
            let qn = { N = n; L = l; M = m }
            if not (qn.IsValid()) then
                failwithf "Invalid quantum numbers: n=%d, l=%d, m=%d. Must satisfy: n >= 1, 0 <= l < n, |m| <= l" n l m
            qn

        /// Create quantum numbers without validation (use with caution)
        let createUnsafe (n: int) (l: int) (m: int) =
            { N = n; L = l; M = m }

        /// Get all valid magnetic quantum numbers for a given l
        let validMValues (l: AngularQuantumNumber) =
            [ -l .. l ]

        /// Get maximum number of electrons for a given l (2 * (2l + 1))
        let maxElectrons (l: AngularQuantumNumber) =
            2 * (2 * l + 1)

        /// Get the orbital name (e.g., "1s", "2p", "3d")
        let getOrbitalName (n: int) (l: int) =
            sprintf "%d%s" n (orbitalNameFromL l)

        /// Get all valid quantum number combinations for a given n
        let allValidCombinations (n: PrincipalQuantumNumber) =
            [ for l in 0 .. (n - 1) do
                for m in -l .. l do
                    yield create n l m ]
