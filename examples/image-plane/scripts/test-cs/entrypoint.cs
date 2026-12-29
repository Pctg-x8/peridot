using System.Runtime.InteropServices;
using Peridot;
using static Peridot.Math;
using static Peridot.StdEngine;
using WorldStdengineImportsWorld.wit.Imports.peridot.peridot;
using WorldStdengineWorld;

public sealed class WorldStdengineWorldExportsImpl : IWorldStdengineWorldExports
{
    static Entity planeEntity;

    public static async Task Setup()
    {
        Debug.Log("script-cs main");

        var mainCamera = new Entity();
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
        var pos = new Vector3F(-4.0f, -1.0f, -3.0f);
        var rot = pos.LookAt(new Vector3F(0.0f, 0.0f, 0.0f), null);
        mainCamera.Transform.SetPosition(pos);
        mainCamera.Transform.SetRotation(rot);

        var plane = new Entity();
        plane.SetRenderData(CreateUVCentricPlaneMesh(), LoadAsset<Material>("plane")!.Value);

        planeEntity = plane;
    }

    public static void Update()
    {
        planeEntity.Transform.SetRotation(planeEntity.Transform.Rotation * QuaternionF.FromAngleAxisNormalized(ToRadians(90.0f * Time.DeltaTime), Vector3F.Up));
    }

    static Mesh CreateUVCentricPlaneMesh() {
        var planeMeshVtsPos = (stackalloc float[] { -1.0f, -1.0f, 0.0f, 1.0f, -1.0f, 0.0f, -1.0f, 1.0f, 0.0f, 1.0f, 1.0f, 0.0f });
        var planeMeshVtsUv = (stackalloc float[] { 0.0f, 0.0f, 1.0f, 0.0f, 0.0f, 1.0f, 1.0f, 1.0f });

        return CreateRuntimeAssetMesh(new IStdengineImports.Mesh(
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
