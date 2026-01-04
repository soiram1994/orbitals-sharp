namespace PhysicsIllustrations.App.Views

open Avalonia
open Avalonia.Controls
open Avalonia.Markup.Xaml
open Avalonia.Interactivity
open PhysicsIllustrations.App.ViewModels
open PhysicsIllustrations.App.Controls

type MainWindow () as this =
    inherit Window ()

    do this.InitializeComponent()

    member private this.InitializeComponent() =
#if DEBUG
        this.AttachDevTools()
#endif
        AvaloniaXamlLoader.Load(this)

        // Wire up the canvas and event handlers after XAML is loaded
        this.Loaded.Add(fun _ -> this.OnLoaded())

    member private this.OnLoaded() =
        // Get references to controls
        let canvas = this.FindControl<OrbitalCanvas>("OrbitalCanvas")
        let nSlider = this.FindControl<Slider>("NSlider")
        let lSlider = this.FindControl<Slider>("LSlider")
        let mSlider = this.FindControl<Slider>("MSlider")

        // Give focus to canvas so it can receive pointer events immediately
        canvas.Focus() |> ignore

        // Get the ViewModel
        match this.DataContext with
        | :? MainWindowViewModel as vm ->
            // Wire up the canvas to the ViewModel
            vm.OrbitalViewModel.SetCanvas(canvas)

            // Set up event handlers for quantum number changes
            nSlider.PropertyChanged.Add(fun args ->
                if args.Property.Name = "Value" then
                    vm.OrbitalViewModel.OnNChanged())

            lSlider.PropertyChanged.Add(fun args ->
                if args.Property.Name = "Value" then
                    vm.OrbitalViewModel.OnLChanged())

            mSlider.PropertyChanged.Add(fun args ->
                if args.Property.Name = "Value" then
                    vm.OrbitalViewModel.OnMChanged())

            // Set up event handlers for rendering settings
            vm.OrbitalViewModel.PropertyChanged.Add(fun args ->
                match args.PropertyName with
                | "RotationSpeed_Value" -> vm.OrbitalViewModel.OnRotationSpeedChanged()
                | "PointSize_Value" -> vm.OrbitalViewModel.OnPointSizeChanged()
                | "ShowAxes_Value" -> vm.OrbitalViewModel.OnShowAxesChanged()
                | _ -> ())

            // Initialize the ViewModel (this will generate the first orbital)
            vm.Initialize()
        | _ -> ()
