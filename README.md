# Orbitals Sharp 🔬

An interactive 3D visualization of atomic orbitals built with F# and Avalonia UI, featuring real-time quantum mechanical calculations and Monte Carlo point cloud rendering.

![Platform](https://img.shields.io/badge/platform-Windows%20%7C%20macOS%20%7C%20Linux-lightgrey)
![.NET](https://img.shields.io/badge/.NET-10.0-512BD4)
![F#](https://img.shields.io/badge/F%23-7.0-378BBA)
![License](https://img.shields.io/badge/license-MIT-green)

## ✨ Features

- **Accurate Quantum Mechanics**: Real spherical harmonics and radial wave functions for hydrogen-like atoms
- **Interactive 3D Visualization**: 50,000-point Monte Carlo-sampled probability density clouds
- **Real-time Controls**:
  - Drag to rotate the orbital in 3D space
  - Scroll/pinch to zoom in and out
  - Adjust quantum numbers (n, l, m) with live updates
  - Multiple preset orbitals (1s, 2s, 2p, 3s, 3p, 3d, etc.)
- **Smooth Animation**: Auto-rotation at 60 FPS with adjustable speed
- **Educational Display**: Shows quantum numbers, orbital notation, and descriptive information
- **Type-Safe Physics**: F# units of measure prevent dimensional errors in calculations

## 🎯 Quick Start

### Prerequisites

- [.NET 10.0 SDK](https://dotnet.microsoft.com/download/dotnet/10.0) or later
- Any OS: Windows, macOS, or Linux

### Building and Running

```bash
# Clone the repository
git clone https://github.com/soiram1994/orbitals-sharp.git
cd orbitals-sharp

# Build the solution
dotnet build

# Run the application
cd src/PhysicsIllustrations.App
dotnet run
```

## 🎮 How to Use

### Controls

- **Mouse/Touchpad**:
  - Click and drag to rotate the orbital
  - Scroll wheel or two-finger scroll to zoom in/out

- **UI Controls**:
  - **Preset Orbitals**: Quick selection of common orbitals (1s, 2p_x, 3d_xy, etc.)
  - **Quantum Numbers**: Sliders to adjust n (1-5), l (0-4), and m (-4 to 4)
  - **Animation**: Toggle auto-rotation and adjust speed
  - **Rendering**: Adjust point size and toggle coordinate axes
  - **Zoom Buttons**: Manual zoom in/out controls
  - **Reset Camera**: Return to default view

### Quantum Numbers

The three quantum numbers define each orbital:

- **n (Principal)**: Energy level and size (1-5)
- **l (Angular)**: Shape (0=s, 1=p, 2=d, 3=f, 4=g)
- **m (Magnetic)**: Orientation in space (-l to +l)

The application validates quantum numbers automatically: n ≥ 1, 0 ≤ l < n, |m| ≤ l

## 🏗️ Architecture

### Project Structure

```
PhysicsIllustrations/
├── src/
│   ├── PhysicsIllustrations.Core/           # Physics engine
│   │   ├── Domain/                          # Quantum numbers, orbitals, atoms
│   │   ├── Mathematics/                     # Legendre & Laguerre polynomials
│   │   └── Physics/                         # Wave functions, probability density
│   │
│   ├── PhysicsIllustrations.Rendering/      # 3D visualization
│   │   ├── Camera/                          # 3D transformations
│   │   ├── PointCloud/                      # Monte Carlo sampling
│   │   └── Rendering/                       # SkiaSharp renderer
│   │
│   └── PhysicsIllustrations.App/            # Avalonia UI
│       ├── Controls/                        # Custom canvas control
│       ├── ViewModels/                      # MVVM pattern
│       └── Views/                           # XAML layouts
│
└── tests/
    └── PhysicsIllustrations.Core.Tests/     # Unit tests
```

### Technology Stack

- **Language**: F# 7.0 with units of measure for type-safe physics
- **UI Framework**: [Avalonia UI 11.x](https://avaloniaui.net/) (cross-platform XAML)
- **Graphics**: [SkiaSharp 3.x](https://github.com/mono/SkiaSharp) for 2D/3D rendering
- **MVVM**: CommunityToolkit.Mvvm for reactive bindings
- **Testing**: xUnit + FsUnit

## 🔬 Physics Implementation

### Wave Functions

The application calculates hydrogen-like atomic orbitals using:

**Spherical Harmonics** (angular part):
```
Y_l^m(θ,φ) = N_lm · P_l^|m|(cos θ) · e^(imφ)
```

**Radial Functions** (radial part):
```
R_nl(r) = normalization · e^(-ρ/2) · ρ^l · L_{n-l-1}^{2l+1}(ρ)
where ρ = 2r/n (in Bohr radii)
```

**Complete Wave Function**:
```
ψ(r,θ,φ) = R_nl(r) · Y_l^m(θ,φ)
```

**Probability Density**:
```
|ψ|² represents the probability per unit volume
```

### Rendering Strategy

1. **Monte Carlo Sampling**: Generate 50,000 random points with probability |ψ|²/max(|ψ|²)
2. **3D Transformation**: Apply camera rotation and projection matrices
3. **Depth Sorting**: Sort points back-to-front for proper overlapping
4. **Color Mapping**: Blue (low density) → Red (high density) gradient
5. **SkiaSharp Drawing**: Render each point as a colored circle

## 📊 Key Features Detail

### F# Units of Measure

Type-safe dimensional analysis prevents physics errors:

```fsharp
[<Measure>] type nm        // nanometer
[<Measure>] type bohr      // Bohr radius
[<Measure>] type eV        // electron volt
[<Measure>] type rad       // radian

let bohrRadius = 0.529<nm/bohr>
let distance = 5.0<bohr>  // Type-checked!
```

### Performance

- **50,000 points** rendered at **60 FPS** smooth animation
- Efficient depth sorting and culling
- Real-time wave function recalculation when quantum numbers change
- Optimized Monte Carlo rejection sampling

## 🤝 Contributing

Contributions are welcome! Areas for improvement:

- [ ] Add more color schemes (heat map, rainbow, etc.)
- [ ] Implement isosurface rendering (marching cubes)
- [ ] Support multi-electron atoms (Hartree-Fock)
- [ ] Add molecular orbitals (LCAO)
- [ ] Export to 3D formats (OBJ, STL)
- [ ] Add wave function equation display
- [ ] Implement time evolution animations

## 📝 License

MIT License - feel free to use this project for educational or research purposes.

## 🙏 Acknowledgments

- Built with [Claude Code](https://claude.com/claude-code)
- Quantum mechanics formulas from Griffiths' *Introduction to Quantum Mechanics*
- Avalonia UI for excellent cross-platform framework
- SkiaSharp for powerful 2D graphics

## 📚 Educational Resources

To learn more about atomic orbitals:

- [Quantum Numbers Explained](https://en.wikipedia.org/wiki/Quantum_number)
- [Spherical Harmonics](https://en.wikipedia.org/wiki/Spherical_harmonics)
- [Hydrogen Atom](https://en.wikipedia.org/wiki/Hydrogen_atom)

---

**Made with ❤️ and F# for physics education and visualization**
