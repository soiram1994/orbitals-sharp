namespace PhysicsIllustrations.Core.Domain

open Orbitals

/// Atomic elements and their properties
module Atoms =

    /// Chemical elements
    type Element =
        | Hydrogen
        | Helium
        | Lithium
        | Beryllium
        | Boron
        | Carbon
        | Nitrogen
        | Oxygen
        | Fluorine
        | Neon
        with
        /// Get atomic number (number of protons)
        member this.AtomicNumber =
            match this with
            | Hydrogen -> 1
            | Helium -> 2
            | Lithium -> 3
            | Beryllium -> 4
            | Boron -> 5
            | Carbon -> 6
            | Nitrogen -> 7
            | Oxygen -> 8
            | Fluorine -> 9
            | Neon -> 10

        /// Get element symbol
        member this.Symbol =
            match this with
            | Hydrogen -> "H"
            | Helium -> "He"
            | Lithium -> "Li"
            | Beryllium -> "Be"
            | Boron -> "B"
            | Carbon -> "C"
            | Nitrogen -> "N"
            | Oxygen -> "O"
            | Fluorine -> "F"
            | Neon -> "Ne"

        /// Get element name
        override this.ToString() = this.Symbol

    /// Represents an atom with its element and occupied orbitals
    type Atom = {
        /// Chemical element
        Element: Element
        /// Atomic number (number of protons/electrons)
        AtomicNumber: int
        /// List of orbitals (for visualization, we might only show specific orbitals)
        Orbitals: Orbital list
    }
        with
        /// String representation
        override this.ToString() =
            sprintf "%s (Z=%d)" (this.Element.ToString()) this.AtomicNumber

    /// Helper functions for creating atoms
    module Helpers =

        /// Create a simple hydrogen atom (1s¹)
        let createHydrogen() = {
            Element = Hydrogen
            AtomicNumber = 1
            Orbitals = [ CommonOrbitals.orbital1s ]
        }

        /// Create a helium atom (1s²)
        let createHelium() = {
            Element = Helium
            AtomicNumber = 2
            Orbitals = [ CommonOrbitals.orbital1s ]
        }

        /// Create a lithium atom (1s² 2s¹)
        let createLithium() = {
            Element = Lithium
            AtomicNumber = 3
            Orbitals = [
                CommonOrbitals.orbital1s
                CommonOrbitals.orbital2s
            ]
        }

        /// Create a carbon atom (1s² 2s² 2p²)
        let createCarbon() = {
            Element = Carbon
            AtomicNumber = 6
            Orbitals = [
                CommonOrbitals.orbital1s
                CommonOrbitals.orbital2s
                CommonOrbitals.orbital2px
                CommonOrbitals.orbital2py
                CommonOrbitals.orbital2pz
            ]
        }

        /// Create a generic atom from an element
        let createFromElement (element: Element) =
            match element with
            | Hydrogen -> createHydrogen()
            | Helium -> createHelium()
            | Lithium -> createLithium()
            | Carbon -> createCarbon()
            | _ -> {
                Element = element
                AtomicNumber = element.AtomicNumber
                Orbitals = []  // Can be populated as needed
            }

        /// Create an atom for visualizing a specific orbital
        let createForOrbital (element: Element) (orbital: Orbital) = {
            Element = element
            AtomicNumber = element.AtomicNumber
            Orbitals = [ orbital ]
        }

    /// Predefined atoms
    module CommonAtoms =

        let hydrogen = Helpers.createHydrogen()
        let helium = Helpers.createHelium()
        let lithium = Helpers.createLithium()
        let carbon = Helpers.createCarbon()
