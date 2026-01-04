namespace PhysicsIllustrations.Core.Domain

open QuantumNumbers

/// Atomic orbitals defined by quantum numbers
module Orbitals =

    /// Represents an atomic orbital with its quantum numbers and properties
    type Orbital = {
        /// Quantum numbers (n, l, m)
        QuantumNumbers: QuantumNumbers
        /// Human-readable name (e.g., "1s", "2p_x", "3d_xy")
        Name: string
        /// Maximum number of electrons this orbital can hold (always 2 for a single orbital)
        MaxElectrons: int
    }
        with
        /// Get the principal quantum number
        member this.N = this.QuantumNumbers.N

        /// Get the angular momentum quantum number
        member this.L = this.QuantumNumbers.L

        /// Get the magnetic quantum number
        member this.M = this.QuantumNumbers.M

        /// Get the orbital type (S, P, D, F, etc.)
        member this.OrbitalType =
            Helpers.orbitalTypeFromL this.L

        /// String representation
        override this.ToString() =
            sprintf "%s (%s)" this.Name (this.QuantumNumbers.ToString())

    /// Helper functions for creating and working with orbitals
    module Helpers =

        /// Get a descriptive name for p orbitals based on m value
        let pOrbitalName (m: int) =
            match m with
            | -1 -> "p_y"   // Real combination: (p₁ - p₋₁) / sqrt(2)
            | 0  -> "p_z"   // p₀
            | 1  -> "p_x"   // Real combination: (p₁ + p₋₁) / sqrt(2)
            | _  -> sprintf "p_m%d" m

        /// Get a descriptive name for d orbitals based on m value
        let dOrbitalName (m: int) =
            match m with
            | -2 -> "d_xy"      // Real combination
            | -1 -> "d_yz"      // Real combination
            | 0  -> "d_z2"      // d₀ (3z² - r²)
            | 1  -> "d_xz"      // Real combination
            | 2  -> "d_x2-y2"   // Real combination: (d₂ + d₋₂) / sqrt(2)
            | _  -> sprintf "d_m%d" m

        /// Get a descriptive name for f orbitals based on m value
        let fOrbitalName (m: int) =
            match m with
            | -3 -> "f_y(3x2-y2)"
            | -2 -> "f_xyz"
            | -1 -> "f_yz2"
            | 0  -> "f_z3"
            | 1  -> "f_xz2"
            | 2  -> "f_z(x2-y2)"
            | 3  -> "f_x(x2-3y2)"
            | _  -> sprintf "f_m%d" m

        /// Get orbital subname based on l and m
        let getOrbitalSubname (l: int) (m: int) =
            match l with
            | 0 -> ""  // s orbital
            | 1 -> pOrbitalName m
            | 2 -> dOrbitalName m
            | 3 -> fOrbitalName m
            | _ -> sprintf "l%d_m%d" l m

        /// Create an orbital with proper naming
        let create (n: int) (l: int) (m: int) =
            let qn = QuantumNumbers.Helpers.create n l m
            let baseName = QuantumNumbers.Helpers.getOrbitalName n l
            let subname = getOrbitalSubname l m

            let fullName =
                if System.String.IsNullOrEmpty(subname) then
                    baseName
                else
                    sprintf "%d%s" n subname

            {
                QuantumNumbers = qn
                Name = fullName
                MaxElectrons = 2  // Each orbital holds max 2 electrons (Pauli exclusion)
            }

        /// Create all orbitals for a given n and l
        let createForNL (n: int) (l: int) =
            QuantumNumbers.Helpers.validMValues l
            |> List.map (fun m -> create n l m)

    /// Predefined common orbitals for easy access
    module CommonOrbitals =

        // 1s orbital
        let orbital1s = Helpers.create 1 0 0

        // 2s orbital
        let orbital2s = Helpers.create 2 0 0

        // 2p orbitals
        let orbital2px = Helpers.create 2 1 1   // m = 1
        let orbital2py = Helpers.create 2 1 (-1) // m = -1
        let orbital2pz = Helpers.create 2 1 0   // m = 0

        // 3s orbital
        let orbital3s = Helpers.create 3 0 0

        // 3p orbitals
        let orbital3px = Helpers.create 3 1 1
        let orbital3py = Helpers.create 3 1 (-1)
        let orbital3pz = Helpers.create 3 1 0

        // 3d orbitals
        let orbital3dxy = Helpers.create 3 2 (-2)
        let orbital3dyz = Helpers.create 3 2 (-1)
        let orbital3dz2 = Helpers.create 3 2 0
        let orbital3dxz = Helpers.create 3 2 1
        let orbital3dx2y2 = Helpers.create 3 2 2

        // 4s orbital
        let orbital4s = Helpers.create 4 0 0

        /// Get a list of all predefined common orbitals
        let allCommon = [
            orbital1s
            orbital2s; orbital2px; orbital2py; orbital2pz
            orbital3s; orbital3px; orbital3py; orbital3pz
            orbital3dxy; orbital3dyz; orbital3dz2; orbital3dxz; orbital3dx2y2
            orbital4s
        ]

        /// Get orbitals by name (case-insensitive)
        let findByName (name: string) =
            allCommon
            |> List.tryFind (fun o -> o.Name.ToLowerInvariant() = name.ToLowerInvariant())
