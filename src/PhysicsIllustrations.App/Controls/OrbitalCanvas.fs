namespace PhysicsIllustrations.App.Controls

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Media
open Avalonia.Platform
open Avalonia.Rendering.SceneGraph
open Avalonia.Skia
open Avalonia.Threading
open SkiaSharp
open PhysicsIllustrations.Core.Domain
open PhysicsIllustrations.Rendering.PointCloud
open PhysicsIllustrations.Rendering.Camera
open PhysicsIllustrations.Rendering.Rendering

/// Custom draw operation for SkiaSharp rendering
type SkiaDrawOperation(pointCloud: PointCloudGenerator.ColoredPoint array,
                       camera: Camera3D.Camera,
                       settings: PointCloudRenderer.RenderSettings,
                       bounds: Rect) =
    interface ICustomDrawOperation with
        member this.Bounds = bounds

        member this.HitTest(_) = false

        member this.Render(context: ImmediateDrawingContext) =
            let leaseFeature = context.TryGetFeature<ISkiaSharpApiLeaseFeature>()
            if leaseFeature <> null then
                use lease = leaseFeature.Lease()
                let canvas = lease.SkCanvas

                // Render the point cloud
                PointCloudRenderer.render
                    canvas
                    pointCloud
                    camera
                    settings
                    (float32 bounds.Width)
                    (float32 bounds.Height)

        member this.Dispose() = ()

        member this.Equals(other: ICustomDrawOperation) = Object.ReferenceEquals(this, other)

/// Custom Avalonia control for rendering orbital visualizations
type OrbitalCanvas() as this =
    inherit Control()

    // Mutable state
    let mutable pointCloud: PointCloudGenerator.ColoredPoint array = [||]
    let mutable camera = {
        Camera3D.Camera.Default with
            Position = { X = 0.0; Y = 0.0; Z = 5.0 }
            Zoom = 50.0  // Much larger zoom for better visibility
    }
    let mutable renderSettings = PointCloudRenderer.RenderSettings.Default
    let mutable isAnimating = false
    let mutable rotationSpeed = 0.02
    let mutable currentOrbital: Orbitals.Orbital option = None

    // Mouse interaction state
    let mutable isDragging = false
    let mutable lastMousePos: Point option = None

    // Animation timer
    let timer = DispatcherTimer()

    do
        timer.Interval <- TimeSpan.FromMilliseconds(16.0)  // ~60 FPS
        timer.Tick.Add(fun _ -> this.OnAnimationTick())
        this.ClipToBounds <- true
        this.Focusable <- true  // Make control focusable to receive input
        this.IsHitTestVisible <- true  // CRITICAL: Allow hit testing!
        this.Cursor <- Input.Cursor(Input.StandardCursorType.Cross)  // Also helps with hit testing

    override this.Render(context: DrawingContext) =
        // Draw a transparent rectangle first to ensure hit testing works
        context.FillRectangle(Media.Brushes.Transparent, this.Bounds)

        let bounds = this.Bounds
        if bounds.Width > 0.0 && bounds.Height > 0.0 then
            let op = new SkiaDrawOperation(pointCloud, camera, renderSettings, bounds)
            context.Custom(op)

    // Public methods
    member this.SetOrbital(orbital: Orbitals.Orbital) =
        currentOrbital <- Some orbital

        // Generate point cloud for this orbital
        let config = {
            PointCloudGenerator.GenerationConfig.Default with
                NumPoints = 50000
                MaxRadius = float (orbital.N * orbital.N) * 3.0
        }

        pointCloud <- PointCloudGenerator.generate orbital config

        // Normalize densities for better visualization
        pointCloud <- PointCloudGenerator.normalizeDensities pointCloud

        this.InvalidateVisual()

    member this.SetCamera(newCamera: Camera3D.Camera) =
        camera <- newCamera
        this.InvalidateVisual()

    member this.SetRenderSettings(settings: PointCloudRenderer.RenderSettings) =
        renderSettings <- settings
        this.InvalidateVisual()

    member this.StartAnimation() =
        if not isAnimating then
            isAnimating <- true
            timer.Start()

    member this.StopAnimation() =
        isAnimating <- false
        timer.Stop()

    member this.SetRotationSpeed(speed: float) =
        rotationSpeed <- speed

    member this.RotateCamera(deltaYaw: float, deltaPitch: float) =
        camera <- camera |> Camera3D.rotateY deltaYaw |> Camera3D.rotateX deltaPitch
        this.InvalidateVisual()

    member this.ZoomCamera(deltaZoom: float) =
        camera <- Camera3D.zoom deltaZoom camera
        this.InvalidateVisual()

    member this.ResetCamera() =
        camera <- {
            Camera3D.Camera.Default with
                Position = { X = 0.0; Y = 0.0; Z = 5.0 }
                Zoom = 50.0
        }
        this.InvalidateVisual()

    member private this.OnAnimationTick() =
        if isAnimating then
            // Auto-rotate around Y axis
            camera <- Camera3D.rotateY rotationSpeed camera
            this.InvalidateVisual()

    member this.SaveImage(filename: string, width: int, height: int) =
        PointCloudRenderer.saveToFile pointCloud camera renderSettings width height filename

    // Override pointer event methods (this is the correct way for Control)
    override this.OnPointerWheelChanged(e: PointerWheelEventArgs) =
        printfn "PointerWheelChanged: Delta.Y = %f" e.Delta.Y
        let delta = e.Delta.Y
        // Zoom in/out based on wheel/scroll direction
        let zoomFactor = delta * 5.0
        printfn "Zooming by %f" zoomFactor
        this.ZoomCamera(zoomFactor)
        e.Handled <- true
        base.OnPointerWheelChanged(e)

    override this.OnPointerPressed(e: PointerPressedEventArgs) =
        printfn "OnPointerPressed event fired"
        let point = e.GetCurrentPoint(this)
        printfn "IsLeftButtonPressed: %b, PointerType: %A" point.Properties.IsLeftButtonPressed point.Pointer.Type

        // Support both left button (mouse) and primary touch (touchpad)
        if point.Properties.IsLeftButtonPressed then
            isDragging <- true
            lastMousePos <- Some (point.Position)
            printfn "Started dragging at (%f, %f)" point.Position.X point.Position.Y
            this.Focus() |> ignore  // Ensure control has focus
            e.Handled <- true

        base.OnPointerPressed(e)

    override this.OnPointerMoved(e: PointerEventArgs) =
        if isDragging then
            let point = e.GetCurrentPoint(this)
            match lastMousePos with
            | Some lastPos ->
                let dx = point.Position.X - lastPos.X
                let dy = point.Position.Y - lastPos.Y

                printfn "Drag delta: dx=%f, dy=%f" dx dy

                // Rotate camera based on pointer movement (inverted)
                let sensitivity = 0.015
                this.RotateCamera(-dx * sensitivity, -dy * sensitivity)

                lastMousePos <- Some (point.Position)
                e.Handled <- true
            | None -> ()

        base.OnPointerMoved(e)

    override this.OnPointerReleased(e: PointerReleasedEventArgs) =
        printfn "OnPointerReleased event fired"
        isDragging <- false
        lastMousePos <- None
        e.Handled <- true
        base.OnPointerReleased(e)

    // Properties
    member this.IsAnimating = isAnimating
    member this.CurrentOrbital = currentOrbital
