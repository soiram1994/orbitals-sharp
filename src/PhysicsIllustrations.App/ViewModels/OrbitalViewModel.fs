namespace PhysicsIllustrations.App.ViewModels

open System
open System.Collections.ObjectModel
open System.ComponentModel
open System.Runtime.CompilerServices
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.App.Controls

type OrbitalViewModel() as this =
    inherit ViewModelBase()

    // Backing fields for properties
    let mutable nValue = 1
    let mutable lValue = 0
    let mutable mValue = 0
    let mutable isAnimatingValue = false
    let mutable rotationSpeedValue = 0.02
    let mutable pointSizeValue = 2.0f
    let mutable showAxesValue = true
    let mutable selectedPresetValue = "1s"
    let mutable orbitalNameValue = "1s"
    let mutable statusTextValue = "Ready"

    // Reference to the canvas (will be set from view)
    let mutable canvas: OrbitalCanvas option = None

    // Predefined orbital presets
    let presets = [
        ("1s", 1, 0, 0)
        ("2s", 2, 0, 0)
        ("2p_x", 2, 1, 1)
        ("2p_y", 2, 1, -1)
        ("2p_z", 2, 1, 0)
        ("3s", 3, 0, 0)
        ("3p_x", 3, 1, 1)
        ("3p_y", 3, 1, -1)
        ("3p_z", 3, 1, 0)
        ("3d_z2", 3, 2, 0)
        ("3d_xz", 3, 2, 1)
        ("3d_yz", 3, 2, -1)
        ("3d_x2-y2", 3, 2, 2)
        ("3d_xy", 3, 2, -2)
    ]

    let presetNames = presets |> List.map (fun (name, _, _, _) -> name) |> Array.ofList

    // Helper to raise property changed
    member private this.RaisePropertyChanged([<CallerMemberName>] ?propertyName: string) =
        match propertyName with
        | Some name -> this.OnPropertyChanged(name)
        | None -> ()

    // Properties with INotifyPropertyChanged
    member this.N_Value
        with get() = nValue
        and set(value) =
            if nValue <> value then
                nValue <- value
                this.RaisePropertyChanged()

    member this.L_Value
        with get() = lValue
        and set(value) =
            if lValue <> value then
                lValue <- value
                this.RaisePropertyChanged()

    member this.M_Value
        with get() = mValue
        and set(value) =
            if mValue <> value then
                mValue <- value
                this.RaisePropertyChanged()

    member this.IsAnimating_Value
        with get() = isAnimatingValue
        and set(value) =
            if isAnimatingValue <> value then
                isAnimatingValue <- value
                this.RaisePropertyChanged()

    member this.RotationSpeed_Value
        with get() = rotationSpeedValue
        and set(value) =
            if rotationSpeedValue <> value then
                rotationSpeedValue <- value
                this.RaisePropertyChanged()

    member this.PointSize_Value
        with get() = pointSizeValue
        and set(value) =
            if pointSizeValue <> value then
                pointSizeValue <- value
                this.RaisePropertyChanged()

    member this.ShowAxes_Value
        with get() = showAxesValue
        and set(value) =
            if showAxesValue <> value then
                showAxesValue <- value
                this.RaisePropertyChanged()

    member this.SelectedPreset_Value
        with get() = selectedPresetValue
        and set(value) =
            if selectedPresetValue <> value then
                selectedPresetValue <- value
                this.RaisePropertyChanged()

    member this.OrbitalName
        with get() = orbitalNameValue
        and set(value) =
            if orbitalNameValue <> value then
                orbitalNameValue <- value
                this.RaisePropertyChanged()

    member this.StatusText
        with get() = statusTextValue
        and set(value) =
            if statusTextValue <> value then
                statusTextValue <- value
                this.RaisePropertyChanged()

    member this.PresetNames = presetNames

    member this.SetCanvas(c: OrbitalCanvas) =
        canvas <- Some c

    member private this.UpdateOrbital() =
        try
            // Validate quantum numbers
            if this.N_Value < 1 then
                this.StatusText <- "Error: n must be >= 1"
            elif this.L_Value < 0 || this.L_Value >= this.N_Value then
                this.StatusText <- sprintf "Error: l must be between 0 and %d" (this.N_Value - 1)
            elif abs this.M_Value > this.L_Value then
                this.StatusText <- sprintf "Error: m must be between %d and %d" (-this.L_Value) this.L_Value
            else
                // Create and set the orbital
                let orbital = Orbitals.Helpers.create this.N_Value this.L_Value this.M_Value
                this.OrbitalName <- orbital.Name

                match canvas with
                | Some c ->
                    c.SetOrbital(orbital)
                    this.StatusText <- sprintf "Displaying %s orbital" orbital.Name
                | None ->
                    this.StatusText <- "Canvas not initialized"
        with ex ->
            this.StatusText <- sprintf "Error: %s" ex.Message

    // Commands
    member this.ToggleAnimationCommand =
        RelayCommand(fun () -> this.ToggleAnimation())

    member this.ResetCameraCommand =
        RelayCommand(fun () -> this.ResetCamera())

    member this.ApplyPresetCommand =
        RelayCommand(fun () -> this.ApplyPreset())

    member this.ZoomInCommand =
        RelayCommand(fun () -> this.ZoomIn())

    member this.ZoomOutCommand =
        RelayCommand(fun () -> this.ZoomOut())

    member this.ToggleAnimation() =
        this.IsAnimating_Value <- not this.IsAnimating_Value
        match canvas with
        | Some c ->
            if this.IsAnimating_Value then
                c.SetRotationSpeed(this.RotationSpeed_Value)
                c.StartAnimation()
                this.StatusText <- "Animation started"
            else
                c.StopAnimation()
                this.StatusText <- "Animation stopped"
        | None -> ()

    member this.ResetCamera() =
        match canvas with
        | Some c ->
            c.ResetCamera()
            this.StatusText <- "Camera reset"
        | None -> ()

    member this.ZoomIn() =
        match canvas with
        | Some c ->
            c.ZoomCamera(10.0)  // Zoom in by 10 units
            this.StatusText <- "Zoomed in"
        | None -> ()

    member this.ZoomOut() =
        match canvas with
        | Some c ->
            c.ZoomCamera(-10.0)  // Zoom out by 10 units
            this.StatusText <- "Zoomed out"
        | None -> ()

    member this.ApplyPreset() =
        match presets |> List.tryFind (fun (name, _, _, _) -> name = this.SelectedPreset_Value) with
        | Some (_, n, l, m) ->
            this.N_Value <- n
            this.L_Value <- l
            this.M_Value <- m
            this.UpdateOrbital()
        | None -> ()

    member this.OnNChanged() =
        // Adjust l if it's now invalid
        if this.L_Value >= this.N_Value then
            this.L_Value <- this.N_Value - 1
        this.OnLChanged()

    member this.OnLChanged() =
        // Adjust m if it's now invalid
        if abs this.M_Value > this.L_Value then
            this.M_Value <- 0
        this.UpdateOrbital()

    member this.OnMChanged() =
        this.UpdateOrbital()

    member this.OnRotationSpeedChanged() =
        match canvas with
        | Some c -> c.SetRotationSpeed(this.RotationSpeed_Value)
        | None -> ()

    member this.OnPointSizeChanged() =
        match canvas with
        | Some c ->
            let settings = {
                PhysicsIllustrations.Rendering.Rendering.PointCloudRenderer.RenderSettings.Default with
                    PointSize = this.PointSize_Value
                    ShowAxes = this.ShowAxes_Value
            }
            c.SetRenderSettings(settings)
        | None -> ()

    member this.OnShowAxesChanged() =
        this.OnPointSizeChanged()  // Reuse the same update logic

    // Initialize with default orbital
    member this.Initialize() =
        this.UpdateOrbital()


// Helper for creating relay commands
and RelayCommand(execute: unit -> unit) =
    let canExecuteChanged = Event<EventHandler, EventArgs>()

    interface System.Windows.Input.ICommand with
        member _.CanExecute(_) = true
        member _.Execute(_) = execute()

        [<CLIEvent>]
        member _.CanExecuteChanged = canExecuteChanged.Publish
