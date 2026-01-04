namespace PhysicsIllustrations.App.ViewModels

type MainWindowViewModel() as this =
    inherit ViewModelBase()

    let orbitalViewModel = OrbitalViewModel()

    member this.Title = "Physics Illustrations - Atomic Orbitals"
    member this.OrbitalViewModel = orbitalViewModel

    member this.Initialize() =
        orbitalViewModel.Initialize()
