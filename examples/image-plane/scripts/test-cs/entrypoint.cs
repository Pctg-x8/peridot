using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using WorldStdengineWorld;
using WorldStdengineWorld.wit.Imports.peridot.peridot;

public sealed class WorldStdengineWorldExportsImpl : IWorldStdengineWorldExports
{
    static Peridot.StdEngine.Entity planeEntity;

    public static async Task Setup()
    {
        Peridot.Debug.Log("script-cs main");

        var mainCamera = new Peridot.StdEngine.Entity();
        mainCamera.SetCamera(new IStdengineImports.EntityCameraData(
            projectionMethod: IStdengineImports.EntityCameraProjectionMethod.Physical(
                new IStdengineImports.EntityCameraProjectionMethodPhysical(
                    focalLength: 30.0f,
                    sensorSize: (35.0f, 24.0f),
                    screenFitting: IStdengineImports.EntityCameraScreenFitting.SHRINK,
                    lensShift: (0.0f, 0.0f)
                )
            ),
            minDepth: 0.1f,
            maxDepth: 100.0f,
            outputSize: IStdengineImports.EntityCameraOutputSize.FinalRenderTarget(),
            depthStencil: 0,
            order: 0
        ));
        var pos = new Peridot.Math.Vector3F(-4.0f, -1.0f, -3.0f);
        var rot = pos.LookAt(new Peridot.Math.Vector3F(0.0f, 0.0f, 0.0f), null);
        mainCamera.Transform.SetPosition(pos);
        mainCamera.Transform.SetRotation(rot);

        var plane = new Peridot.StdEngine.Entity();
        plane.SetRenderData(CreateUVCentricPlaneMesh(), Peridot.StdEngine.LoadAsset<Peridot.StdEngine.Material>("plane")!.Value);

        planeEntity = plane;
    }

    public static void Update()
    {
        planeEntity.Transform.SetRotation(planeEntity.Transform.Rotation * Peridot.Math.QuaternionF.FromAngleAxisNormalized(Peridot.Math.ToRadians(90.0f * Peridot.Time.DeltaTime), Peridot.Math.Vector3F.Up));
    }

    static Peridot.StdEngine.Mesh CreateUVCentricPlaneMesh() {
        var planeMeshVtsPos = (stackalloc float[] { -1.0f, -1.0f, 0.0f, 1.0f, -1.0f, 0.0f, -1.0f, 1.0f, 0.0f, 1.0f, 1.0f, 0.0f });
        var planeMeshVtsUv = (stackalloc float[] { 0.0f, 0.0f, 1.0f, 0.0f, 0.0f, 1.0f, 1.0f, 1.0f });

        return Peridot.StdEngine.CreateRuntimeAssetMesh(new IStdengineImports.Mesh(
            index: IStdengineImports.MeshIndex.U16([0, 1, 2, 1, 2, 3]),
            vertexStreams: [
                new(
                    attributes: [
                        new(
                            semantic: IStdengineImports.MeshVertexSemantic.Position(0),
                            format: IStdengineImports.MeshVertexFormat.FLOAT3,
                            offset: 0
                        )
                    ],
                    stride: sizeof(float) * 3,
                    data: MemoryMarshal.AsBytes(planeMeshVtsPos).ToArray()
                ),
                new(
                    attributes: [
                        new(
                            semantic: IStdengineImports.MeshVertexSemantic.Texcoord(0),
                            format: IStdengineImports.MeshVertexFormat.FLOAT2,
                            offset: 0
                        )
                    ],
                    stride: sizeof(float) * 2,
                    data: MemoryMarshal.AsBytes(planeMeshVtsUv).ToArray()
                ),
            ],
            primitiveTopology: IStdengineImports.MeshPrimitiveTopology.TRIANGLE_LIST
        ));
    }
}

namespace Peridot {
    public static class Math
    {
        /// <summary>Convert a degree to a radians</summary>
        public static float ToRadians(float v) => v * MathF.PI / 180.0f;

        public record struct Vector3F(float X, float Y, float Z)
        {
            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            internal static Vector3F FromScriptingTuple((float, float, float) tuple) => new(tuple.Item1, tuple.Item2, tuple.Item3);

            public static readonly Vector3F Up = new(0.0f, 1.0f, 0.0f);
            public static readonly Vector3F Forward = new(0.0f, 0.0f, 1.0f);

            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public static Vector3F operator -(in Vector3F self, in Vector3F other) => new(self.X - other.X, self.Y - other.Y, self.Z - other.Z);

            public readonly float DistanceSq => X * X + Y * Y + Z * Z;
            public readonly float Length => MathF.Sqrt(DistanceSq);
            public readonly Vector3F Normalized
            {
                [MethodImpl(MethodImplOptions.AggressiveInlining)]
                get
                {
                    var length = Length;
                    return new Vector3F(X / length, Y / length, Z / length);
                }
            }

            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public readonly float Dot(in Vector3F other) => X * other.X + Y * other.Y + Z * other.Z;

            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public readonly Vector3F Cross(in Vector3F other) =>
                new(
                    Y * other.Z - Z * other.Y,
                    Z * other.X - X * other.Z,
                    X * other.Y - Y * other.X
                );

            public readonly QuaternionF LookAt(in Vector3F target, in Vector3F? up)
            {
                if (up is not { } up1)
                {
                    // upfree rotation

                    var eyedir = (target - this).Normalized;
                    var basedir = Vector3F.Forward;

                    var axis = basedir.Cross(eyedir);
                    if (axis.DistanceSq == 0.0f)
                    {
                        // same direction as basedir
                        return QuaternionF.One;
                    }

                    return QuaternionF.FromAngleAxisNormalized(-MathF.Acos(basedir.Dot(eyedir)), axis.Normalized);
                }

                // upfixed rotation(traditional)
                var forward = (target - this).Normalized;
                var right = up1.Cross(forward);
                var upFinal = forward.Cross(right);
                var m = Matrix3x3F.FromBasis(right, upFinal, forward);

                // mat -> quat: https://www.euclideanspace.com/maths/geometry/rotations/conversions/matrixToQuaternion/
                var trace = m.M11 + m.M22 + m.M33;
                float s;
                if (trace > 0.0f)
                {
                    s = MathF.Sqrt(trace + 1.0f) * 2.0f;
                    return new QuaternionF((m.M32 - m.M23) / s, (m.M13 - m.M31) / s, (m.M21 - m.M12) / s, s / 4.0f);
                }
                if (m.M11 > m.M22 && m.M11 > m.M33)
                {
                    s = MathF.Sqrt(1.0f + m.M11 - m.M22 - m.M33) * 2.0f;
                    return new QuaternionF(s / 4.0f, (m.M12 + m.M21) / s, (m.M13 + m.M31) / s, (m.M32 - m.M23) / s);
                }
                if (m.M22 > m.M33)
                {
                    s = MathF.Sqrt(1.0f + m.M22 - m.M11 - m.M33) * 2.0f;
                    return new QuaternionF((m.M12 + m.M21) / s, s / 4.0f, (m.M23 + m.M32) / s, (m.M13 - m.M31) / s);
                }
                s = MathF.Sqrt(1.0f + m.M33 - m.M11 - m.M22) * 2.0f;
                return new QuaternionF((m.M13 + m.M31) / s, (m.M23 + m.M32) / s, s / 4.0f, (m.M21 - m.M12) / s);
            }
        }

        public record struct QuaternionF(float X, float Y, float Z, float W)
        {
            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            internal static QuaternionF FromScriptingTuple((float, float, float, float) tuple) => new(tuple.Item1, tuple.Item2, tuple.Item3, tuple.Item4);

            public static readonly QuaternionF One = new(0.0f, 0.0f, 0.0f, 1.0f);

            /// <param name="angle">Angle in radius</param>
            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public static QuaternionF FromAngleAxis(float angle, Vector3F axis) => FromAngleAxisNormalized(angle, axis.Normalized);

            /// <param name="angle">Angle in radius</param>
            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public static QuaternionF FromAngleAxisNormalized(float angle, Vector3F axisNormalized)
            {
                var (s, c) = MathF.SinCos(angle / 2.0f);

                return new(axisNormalized.X * s, axisNormalized.Y * s, axisNormalized.Z * s, c);
            }

            public static QuaternionF operator *(in QuaternionF a, in QuaternionF b) =>
                new(
                    a.W * b.X + a.X * b.W + a.Y * b.Z - a.Z * b.Y,
                    a.W * b.Y - a.X * b.Z + a.Y * b.W + a.Z * b.X,
                    a.W * b.Z + a.X * b.Y - a.Y * b.X + a.Z * b.W,
                    a.W * b.W - a.X * b.X - a.Y * b.Y - a.Z * b.Z
                );
        }

        public record struct Matrix3x3F(float M11, float M12, float M13, float M21, float M22, float M23, float M31, float M32, float M33)
        {
            [MethodImpl(MethodImplOptions.AggressiveInlining)]
            public static Matrix3x3F FromBasis(in Vector3F XVec, in Vector3F YVec, in Vector3F ZVec) =>
                new(XVec.X, XVec.Y, XVec.Z, YVec.X, YVec.Y, YVec.Z, ZVec.X, ZVec.Y, ZVec.Z);
        }
    }

    public static class Debug
    {
        public static void Log(string message)
        {
            IDebugImports.Log(message);
        }
    }

    public static class Time
    {
        public static float DeltaTime => ITimeImports.DeltaTime();
    }

    public static class StdEngine {
        public interface ILoadableAssetType<TSelf>
        {
            public static abstract ulong AssetTypeID { get; }

            public static abstract TSelf FromHandle(ulong handle);
        }

        public readonly struct Shader : ILoadableAssetType<Shader>
        {
            internal readonly ulong Handle;

            internal Shader(ulong handle)
            {
                Handle = handle;
            }

            public static ulong AssetTypeID => 0;

            public static Shader FromHandle(ulong handle) => new(handle);
        }

        public readonly struct Material : ILoadableAssetType<Material> {
            internal readonly ulong Handle;

            internal Material(ulong handle)
            {
                Handle = handle;
            }

            public static ulong AssetTypeID => 1;

            public static Material FromHandle(ulong handle) => new(handle);
        }

        public readonly struct Mesh : ILoadableAssetType<Mesh> {
            internal readonly ulong Handle;

            internal Mesh(ulong handle)
            {
                Handle = handle;
            }

            public static ulong AssetTypeID => 2;

            public static Mesh FromHandle(ulong handle) => new(handle);
        }

        public readonly struct Prefab : ILoadableAssetType<Prefab> {
            internal readonly ulong Handle;

            internal Prefab(ulong handle)
            {
                Handle = handle;
            }

            public static ulong AssetTypeID => 3;

            public static Prefab FromHandle(ulong handle) => new(handle);
        }

        public static TAsset? LoadAsset<TAsset>(string identifier) where TAsset : struct, ILoadableAssetType<TAsset> =>
            IStdengineImports.LoadAsset(identifier, TAsset.AssetTypeID) is { } handle ? TAsset.FromHandle(handle) : null;

        public static Mesh CreateRuntimeAssetMesh(in IStdengineImports.Mesh source) =>
            new(IStdengineImports.CreateRuntimeAssetMesh(source));

        public readonly struct Entity
        {
            readonly ulong Handle;

            public Entity()
            {
                Handle = IStdengineImports.CreateEntity();
            }

            public EntityTransform Transform => new(Handle);

            public void SetCamera(IStdengineImports.EntityCameraData data)
            {
                IStdengineImports.EntitySetCamera(Handle, data);
            }

            public void SetRenderData(Mesh mesh, Material material) {
                IStdengineImports.EntitySetRenderData(Handle, mesh.Handle, material.Handle);
            }
        }

        public readonly struct EntityTransform(ulong EntityHandle) {
            public Math.Vector3F Position
            {
                get => Math.Vector3F.FromScriptingTuple(IStdengineImports.EntityTransformGetPosition(EntityHandle));
            }

            public void SetPosition(in Math.Vector3F v) {
                IStdengineImports.EntityTransformSetPosition(EntityHandle, v.X, v.Y, v.Z);
            }

            public readonly Math.QuaternionF Rotation
            {
                get => Math.QuaternionF.FromScriptingTuple(IStdengineImports.EntityTransformGetRotation(EntityHandle));
            }

            public void SetRotation(in Math.QuaternionF v) {
                IStdengineImports.EntityTransformSetRotation(EntityHandle, v.X, v.Y, v.Z, v.W);
            }

            public readonly Math.Vector3F Scale
            {
                get => Math.Vector3F.FromScriptingTuple(IStdengineImports.EntityTransformGetScale(EntityHandle));
            }

            public void SetScale(in Math.Vector3F v) {
                IStdengineImports.EntityTransformSetScale(EntityHandle, v.X, v.Y, v.Z);
            }
        }
    }
}
