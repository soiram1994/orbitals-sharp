namespace PhysicsIllustrations.Rendering.Camera

open System

/// 3D Camera for viewing orbital visualizations
module Camera3D =

    /// 3D Vector
    type Vector3 = {
        X: float
        Y: float
        Z: float
    }
        with
        static member Zero = { X = 0.0; Y = 0.0; Z = 0.0 }
        static member UnitX = { X = 1.0; Y = 0.0; Z = 0.0 }
        static member UnitY = { X = 0.0; Y = 1.0; Z = 0.0 }
        static member UnitZ = { X = 0.0; Y = 0.0; Z = 1.0 }

        member this.Length = sqrt (this.X * this.X + this.Y * this.Y + this.Z * this.Z)

        static member (+) (a: Vector3, b: Vector3) =
            { X = a.X + b.X; Y = a.Y + b.Y; Z = a.Z + b.Z }

        static member (-) (a: Vector3, b: Vector3) =
            { X = a.X - b.X; Y = a.Y - b.Y; Z = a.Z - b.Z }

        static member (*) (scalar: float, v: Vector3) =
            { X = scalar * v.X; Y = scalar * v.Y; Z = scalar * v.Z }

        member this.Normalize() =
            let len = this.Length
            if len = 0.0 then this
            else { X = this.X / len; Y = this.Y / len; Z = this.Z / len }

    /// Dot product
    let dot (a: Vector3) (b: Vector3) =
        a.X * b.X + a.Y * b.Y + a.Z * b.Z

    /// Cross product
    let cross (a: Vector3) (b: Vector3) =
        {
            X = a.Y * b.Z - a.Z * b.Y
            Y = a.Z * b.X - a.X * b.Z
            Z = a.X * b.Y - a.Y * b.X
        }

    /// Euler angles for rotation (in radians)
    type EulerAngles = {
        Pitch: float  // Rotation around X axis
        Yaw: float    // Rotation around Y axis
        Roll: float   // Rotation around Z axis
    }
        with
        static member Zero = { Pitch = 0.0; Yaw = 0.0; Roll = 0.0 }

    /// Camera configuration
    type Camera = {
        /// Camera position in 3D space
        Position: Vector3
        /// Camera rotation (Euler angles)
        Rotation: EulerAngles
        /// Zoom level (affects field of view or scale)
        Zoom: float
        /// Target point the camera looks at (alternative to rotation)
        Target: Vector3 option
    }
        with
        static member Default = {
            Position = { X = 0.0; Y = 0.0; Z = 20.0 }
            Rotation = EulerAngles.Zero
            Zoom = 1.0
            Target = Some Vector3.Zero
        }

    /// Create a camera looking at a specific point
    let lookAt (position: Vector3) (target: Vector3) (zoom: float) : Camera =
        {
            Position = position
            Rotation = EulerAngles.Zero  // Will be calculated from target
            Zoom = zoom
            Target = Some target
        }

    /// Rotate camera around Y axis (spin around)
    let rotateY (deltaAngle: float) (camera: Camera) : Camera =
        { camera with Rotation = { camera.Rotation with Yaw = camera.Rotation.Yaw + deltaAngle } }

    /// Rotate camera around X axis (pitch up/down)
    let rotateX (deltaAngle: float) (camera: Camera) : Camera =
        { camera with Rotation = { camera.Rotation with Pitch = camera.Rotation.Pitch + deltaAngle } }

    /// Rotate camera around Z axis (roll)
    let rotateZ (deltaAngle: float) (camera: Camera) : Camera =
        { camera with Rotation = { camera.Rotation with Roll = camera.Rotation.Roll + deltaAngle } }

    /// Zoom in/out
    let zoom (deltaZoom: float) (camera: Camera) : Camera =
        let newZoom = max 0.1 (camera.Zoom + deltaZoom)
        { camera with Zoom = newZoom }

    /// Move camera position
    let move (delta: Vector3) (camera: Camera) : Camera =
        { camera with Position = camera.Position + delta }

    /// 4x4 Matrix for transformations
    type Matrix4x4 = float[,]

    /// Create identity matrix
    let identity() : Matrix4x4 =
        Array2D.init 4 4 (fun i j -> if i = j then 1.0 else 0.0)

    /// Matrix multiplication
    let multiplyMatrix (a: Matrix4x4) (b: Matrix4x4) : Matrix4x4 =
        let result = Array2D.zeroCreate 4 4
        for i in 0..3 do
            for j in 0..3 do
                let mutable sum = 0.0
                for k in 0..3 do
                    sum <- sum + a.[i,k] * b.[k,j]
                result.[i,j] <- sum
        result

    /// Create rotation matrix around X axis
    let rotationMatrixX (angle: float) : Matrix4x4 =
        let c = cos angle
        let s = sin angle
        let m = identity()
        m.[1,1] <- c
        m.[1,2] <- -s
        m.[2,1] <- s
        m.[2,2] <- c
        m

    /// Create rotation matrix around Y axis
    let rotationMatrixY (angle: float) : Matrix4x4 =
        let c = cos angle
        let s = sin angle
        let m = identity()
        m.[0,0] <- c
        m.[0,2] <- s
        m.[2,0] <- -s
        m.[2,2] <- c
        m

    /// Create rotation matrix around Z axis
    let rotationMatrixZ (angle: float) : Matrix4x4 =
        let c = cos angle
        let s = sin angle
        let m = identity()
        m.[0,0] <- c
        m.[0,1] <- -s
        m.[1,0] <- s
        m.[1,1] <- c
        m

    /// Create translation matrix
    let translationMatrix (v: Vector3) : Matrix4x4 =
        let m = identity()
        m.[0,3] <- v.X
        m.[1,3] <- v.Y
        m.[2,3] <- v.Z
        m

    /// Create scale matrix
    let scaleMatrix (scale: float) : Matrix4x4 =
        let m = identity()
        m.[0,0] <- scale
        m.[1,1] <- scale
        m.[2,2] <- scale
        m

    /// Get view matrix from camera
    /// Transforms world coordinates to camera space
    let getViewMatrix (camera: Camera) : Matrix4x4 =
        // Rotation matrices (in reverse order: Z, X, Y)
        let rotZ = rotationMatrixZ camera.Rotation.Roll
        let rotX = rotationMatrixX camera.Rotation.Pitch
        let rotY = rotationMatrixY camera.Rotation.Yaw

        // Translation matrix
        let negPos = { X = -camera.Position.X; Y = -camera.Position.Y; Z = -camera.Position.Z }
        let trans = translationMatrix negPos

        // Combine: rotate then translate
        let rotation = multiplyMatrix rotY (multiplyMatrix rotX rotZ)
        multiplyMatrix rotation trans

    /// Transform a 3D point using a matrix
    let transformPoint (matrix: Matrix4x4) (point: Vector3) : Vector3 =
        let x = matrix.[0,0] * point.X + matrix.[0,1] * point.Y + matrix.[0,2] * point.Z + matrix.[0,3]
        let y = matrix.[1,0] * point.X + matrix.[1,1] * point.Y + matrix.[1,2] * point.Z + matrix.[1,3]
        let z = matrix.[2,0] * point.X + matrix.[2,1] * point.Y + matrix.[2,2] * point.Z + matrix.[2,3]
        let w = matrix.[3,0] * point.X + matrix.[3,1] * point.Y + matrix.[3,2] * point.Z + matrix.[3,3]

        if w <> 0.0 && w <> 1.0 then
            { X = x / w; Y = y / w; Z = z / w }
        else
            { X = x; Y = y; Z = z }

    /// Transform a point from world space to camera space
    let worldToCamera (camera: Camera) (point: Vector3) : Vector3 =
        let viewMatrix = getViewMatrix camera
        transformPoint viewMatrix point

    /// Simple orthographic projection
    /// Projects 3D camera-space point to 2D screen coordinates
    let projectOrthographic (camera: Camera) (point: Vector3) : float * float * float =
        let scale = camera.Zoom
        (point.X * scale, point.Y * scale, point.Z)

    /// Perspective projection
    let projectPerspective (camera: Camera) (fov: float) (point: Vector3) : float * float * float =
        let scale = camera.Zoom
        let d = 10.0  // Distance to projection plane

        if point.Z <= 0.0 then
            // Point is behind camera
            (0.0, 0.0, point.Z)
        else
            let factor = d / (d + point.Z)
            (point.X * factor * scale, point.Y * factor * scale, point.Z)

    /// Full transformation pipeline: world -> camera -> screen
    let worldToScreen (camera: Camera) (point: Vector3) (usePerspective: bool) : float * float * float =
        let cameraSpace = worldToCamera camera point
        if usePerspective then
            projectPerspective camera 60.0 cameraSpace
        else
            projectOrthographic camera cameraSpace
