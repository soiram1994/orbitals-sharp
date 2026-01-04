namespace PhysicsIllustrations.Rendering.Rendering

open System
open SkiaSharp
open PhysicsIllustrations.Rendering.PointCloud
open PhysicsIllustrations.Rendering.Camera

/// SkiaSharp-based renderer for point clouds
module PointCloudRenderer =

    /// Color scheme for rendering
    type ColorScheme =
        | Monochrome of SKColor
        | DensityGradient of Low: SKColor * High: SKColor
        | Rainbow
        | BlueRed  // Blue (low) to Red (high)
        | Custom of (float -> SKColor)

    /// Rendering settings
    type RenderSettings = {
        /// Size of each point in pixels
        PointSize: float32
        /// Color scheme to use
        ColorScheme: ColorScheme
        /// Alpha/opacity multiplier (0.0 to 1.0)
        AlphaMultiplier: float32
        /// Whether to draw coordinate axes
        ShowAxes: bool
        /// Background color
        BackgroundColor: SKColor
        /// Use anti-aliasing
        UseAntiAlias: bool
        /// Draw points sorted by depth (back to front)
        SortByDepth: bool
    }
        with
        static member Default = {
            PointSize = 2.0f
            ColorScheme = BlueRed
            AlphaMultiplier = 0.8f
            ShowAxes = true
            BackgroundColor = SKColors.Black
            UseAntiAlias = true
            SortByDepth = true
        }

    /// Convert density value [0,1] to color based on scheme
    let densityToColor (scheme: ColorScheme) (density: float) : SKColor =
        let clampedDensity = max 0.0 (min 1.0 density)

        match scheme with
        | Monochrome color -> color

        | DensityGradient (low, high) ->
            let r = byte (float low.Red + clampedDensity * float (high.Red - low.Red))
            let g = byte (float low.Green + clampedDensity * float (high.Green - low.Green))
            let b = byte (float low.Blue + clampedDensity * float (high.Blue - low.Blue))
            SKColor(r, g, b)

        | Rainbow ->
            // Map density to hue (0-360)
            let hue = float32 (clampedDensity * 270.0)  // Blue to Red
            let color = SKColor.FromHsl(hue, 100.0f, 50.0f)
            color

        | BlueRed ->
            // Blue for low density, red for high density
            let r = byte (clampedDensity * 255.0)
            let b = byte ((1.0 - clampedDensity) * 255.0)
            SKColor(r, 0uy, b)

        | Custom fn -> fn clampedDensity

    /// Project point cloud to 2D screen coordinates with depth
    type ProjectedPoint = {
        X: float32
        Y: float32
        Z: float  // Depth for sorting
        Density: float
    }

    /// Project 3D point cloud to 2D screen space
    let projectPoints (camera: Camera3D.Camera) (points: PointCloudGenerator.ColoredPoint array)
                     (width: float32) (height: float32) : ProjectedPoint array =
        points
        |> Array.map (fun p ->
            let worldPos : Camera3D.Vector3 = { X = p.X; Y = p.Y; Z = p.Z }
            let (screenX, screenY, depth) = Camera3D.worldToScreen camera worldPos false

            // Convert to screen coordinates (center at middle of canvas)
            let x = float32 screenX + width / 2.0f
            let y = float32 screenY + height / 2.0f

            { X = x; Y = y; Z = depth; Density = p.Density })

    /// Draw coordinate axes
    let drawAxes (canvas: SKCanvas) (camera: Camera3D.Camera) (width: float32) (height: float32) =
        use paint = new SKPaint()
        paint.IsAntialias <- true
        paint.StrokeWidth <- 2.0f
        paint.Style <- SKPaintStyle.Stroke

        let axisLength = 5.0

        // X axis (red)
        let xStart = Camera3D.Vector3.Zero
        let xEnd : Camera3D.Vector3 = { X = axisLength; Y = 0.0; Z = 0.0 }
        let (x1, y1, _) = Camera3D.worldToScreen camera xStart false
        let (x2, y2, _) = Camera3D.worldToScreen camera xEnd false

        paint.Color <- SKColors.Red
        canvas.DrawLine(
            float32 x1 + width / 2.0f, float32 y1 + height / 2.0f,
            float32 x2 + width / 2.0f, float32 y2 + height / 2.0f,
            paint)

        // Y axis (green)
        let yEnd : Camera3D.Vector3 = { X = 0.0; Y = axisLength; Z = 0.0 }
        let (x2, y2, _) = Camera3D.worldToScreen camera yEnd false

        paint.Color <- SKColors.Green
        canvas.DrawLine(
            float32 x1 + width / 2.0f, float32 y1 + height / 2.0f,
            float32 x2 + width / 2.0f, float32 y2 + height / 2.0f,
            paint)

        // Z axis (blue)
        let zEnd : Camera3D.Vector3 = { X = 0.0; Y = 0.0; Z = axisLength }
        let (x2, y2, _) = Camera3D.worldToScreen camera zEnd false

        paint.Color <- SKColors.Blue
        canvas.DrawLine(
            float32 x1 + width / 2.0f, float32 y1 + height / 2.0f,
            float32 x2 + width / 2.0f, float32 y2 + height / 2.0f,
            paint)

    /// Render the point cloud to a SkiaSharp canvas
    let render (canvas: SKCanvas) (points: PointCloudGenerator.ColoredPoint array)
               (camera: Camera3D.Camera) (settings: RenderSettings)
               (width: float32) (height: float32) =

        // Clear background
        canvas.Clear(settings.BackgroundColor)

        if points.Length = 0 then
            ()
        else
            // Project points to screen space
            let projected = projectPoints camera points width height

            // Sort by depth if requested (back to front for proper alpha blending)
            let sortedPoints =
                if settings.SortByDepth then
                    projected |> Array.sortBy (fun p -> -p.Z)  // Furthest first
                else
                    projected

            // Normalize densities for coloring
            let maxDensity =
                if projected.Length > 0 then
                    projected |> Array.maxBy (fun p -> p.Density) |> fun p -> p.Density
                else
                    1.0

            // Create paint for drawing points
            use paint = new SKPaint()
            paint.IsAntialias <- settings.UseAntiAlias
            paint.Style <- SKPaintStyle.Fill

            // Draw each point
            for p in sortedPoints do
                // Skip points outside the canvas
                if p.X >= 0.0f && p.X < width && p.Y >= 0.0f && p.Y < height then
                    let normalizedDensity = if maxDensity > 0.0 then p.Density / maxDensity else 0.0
                    let baseColor = densityToColor settings.ColorScheme normalizedDensity

                    // Apply alpha multiplier
                    let alpha = byte (float baseColor.Alpha * float settings.AlphaMultiplier)
                    let color = baseColor.WithAlpha(alpha)

                    paint.Color <- color
                    canvas.DrawCircle(p.X, p.Y, settings.PointSize, paint)

            // Draw axes if requested
            if settings.ShowAxes then
                drawAxes canvas camera width height

    /// Render to an offscreen surface (for saving images)
    let renderToSurface (points: PointCloudGenerator.ColoredPoint array)
                       (camera: Camera3D.Camera) (settings: RenderSettings)
                       (width: int) (height: int) : SKSurface =
        let info = SKImageInfo(width, height, SKColorType.Rgba8888, SKAlphaType.Premul)
        let surface = SKSurface.Create(info)
        let canvas = surface.Canvas
        render canvas points camera settings (float32 width) (float32 height)
        surface

    /// Save rendered image to file
    let saveToFile (points: PointCloudGenerator.ColoredPoint array)
                  (camera: Camera3D.Camera) (settings: RenderSettings)
                  (width: int) (height: int) (filename: string) =
        use surface = renderToSurface points camera settings width height
        use image = surface.Snapshot()
        use data = image.Encode(SKEncodedImageFormat.Png, 100)
        use stream = System.IO.File.OpenWrite(filename)
        data.SaveTo(stream)

    /// Helper to create common color schemes
    module ColorSchemes =

        let monochrome color = Monochrome color

        let grayscale = DensityGradient (SKColors.Black, SKColors.White)

        let blueToRed = BlueRed

        let blueToYellow = DensityGradient (SKColors.Blue, SKColors.Yellow)

        let cyanToMagenta = DensityGradient (SKColors.Cyan, SKColors.Magenta)

        let rainbow = Rainbow

        /// Create a custom scheme from a function
        let custom fn = Custom fn

        /// Heat map (black -> red -> yellow -> white)
        let heatMap =
            Custom (fun density ->
                if density < 0.33 then
                    let t = density / 0.33
                    let r = byte (t * 255.0)
                    SKColor(r, 0uy, 0uy)
                elif density < 0.66 then
                    let t = (density - 0.33) / 0.33
                    let g = byte (t * 255.0)
                    SKColor(255uy, g, 0uy)
                else
                    let t = (density - 0.66) / 0.34
                    let b = byte (t * 255.0)
                    SKColor(255uy, 255uy, b))
