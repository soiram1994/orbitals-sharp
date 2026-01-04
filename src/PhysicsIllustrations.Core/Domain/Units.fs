namespace PhysicsIllustrations.Core.Domain

/// F# Units of Measure for physical quantities
module Units =

    /// Length units
    [<Measure>] type nm        // nanometer
    [<Measure>] type bohr      // Bohr radius (a₀)
    [<Measure>] type m         // meter

    /// Energy units
    [<Measure>] type eV        // electron volt
    [<Measure>] type J         // joule

    /// Angle units
    [<Measure>] type rad       // radian
    [<Measure>] type deg       // degree

    /// Time units
    [<Measure>] type s         // second

    /// Physical constants with units
    module PhysicalConstants =

        /// Bohr radius in nanometers
        let bohrRadius = 0.529<nm/bohr>

        /// Planck constant in eV·s
        let planckConstant = 4.135667696e-15<eV s>

        /// Speed of light in m/s
        let speedOfLight = 299792458.0<m/s>

        /// Elementary charge in coulombs (C)
        [<Measure>] type C
        let elementaryCharge = 1.602176634e-19<C>

    /// Conversion functions
    module Conversions =

        /// Convert Bohr radii to nanometers
        let bohrToNm (r: float<bohr>) = r * PhysicalConstants.bohrRadius

        /// Convert nanometers to Bohr radii
        let nmToBohr (r: float<nm>) = r / PhysicalConstants.bohrRadius

        /// Convert radians to degrees
        let radToDeg (angle: float<rad>) = angle * (180.0<deg/rad>)

        /// Convert degrees to radians
        let degToRad (angle: float<deg>) = angle * (System.Math.PI/180.0) * 1.0<rad/deg>
