mod peridot;
mod peridot_helplib;

static PLANE_ENTITY: peridot_helplib::UnsafeSyncCell<peridot::stdengine::Entity> =
    peridot_helplib::UnsafeSyncCell(core::cell::Cell::new(unsafe {
        core::mem::MaybeUninit::zeroed().assume_init()
    }));

struct Script;
peridot::export!(Script);
impl peridot::ScriptImpl for Script {
    async fn setup() {
        peridot::debug::log("script main");

        let main_camera = peridot::stdengine::Entity::new();
        main_camera.set_camera(peridot::stdengine::EntityCameraData {
            projection_method: peridot::stdengine::EntityCameraProjectionMethod::Physical(
                peridot::stdengine::EntityCameraProjectionMethodPhysical {
                    focal_length: 30.0,
                    sensor_size: (35.0, 24.0),
                    screen_fitting: peridot::stdengine::EntityCameraScreenFitting::Shrink,
                    lens_shift: (0.0, 0.0),
                },
            ),
            min_depth: 0.1,
            max_depth: 10.0,
            output_size: peridot::stdengine::EntityCameraOutputSize::FinalRenderTarget,
            depth_stencil: peridot::stdengine::EntityCameraDepthStencilBufferRequirement::empty(),
            order: 0,
        });
        let pos = peridot_math::Vector3(-4.0f32, -1.0f32, -3.0f32);
        let rot = pos.look_at(peridot_math::Vector3(0.0, 0.0, 0.0), None);
        main_camera.transform().set_position(pos);
        main_camera.transform().set_rotation(rot);

        let plane = peridot::stdengine::Entity::new();
        let plane_mat = peridot::stdengine::load_asset::<peridot::stdengine::Material>("plane")
            .expect("invalid asset")
            .expect("missing asset");
        plane.set_render_data(create_uv_centric_plane_mesh(), plane_mat);

        PLANE_ENTITY.0.set(plane);
    }

    fn update() {
        PLANE_ENTITY.0.get().transform().set_rotation(
            PLANE_ENTITY.0.get().transform().rotation()
                * peridot_math::Quaternion::new(
                    (peridot::time::delta_time() * 90.0).to_radians(),
                    peridot_math::Vector3::up(),
                ),
        );
    }
}

fn create_uv_centric_plane_mesh() -> peridot::stdengine::Mesh {
    let plane_mesh_vts_pos: [f32; _] = [
        -1.0, -1.0, 0.0, 1.0, -1.0, 0.0, -1.0, 1.0, 0.0, 1.0, 1.0, 0.0,
    ];
    let plane_mesh_vts_uv: [f32; _] = [0.0, 0.0, 1.0, 0.0, 0.0, 1.0, 1.0, 1.0];

    peridot::stdengine::create_runtime_asset_mesh(&peridot::stdengine::MeshConstruct {
        index: Some(peridot::stdengine::MeshIndex::U16(vec![0, 1, 2, 1, 2, 3])),
        vertex_streams: vec![
            peridot::stdengine::MeshVertexStream {
                attributes: vec![peridot::stdengine::MeshVertexAttribute {
                    semantic: peridot::stdengine::MeshVertexSemantic::Position(0),
                    format: peridot::stdengine::MeshVertexFormat::Float3,
                    offset: 0,
                }],
                stride: (size_of::<f32>() * 3) as _,
                data: Vec::from(unsafe {
                    core::slice::from_raw_parts(
                        plane_mesh_vts_pos.as_ptr().cast::<u8>(),
                        plane_mesh_vts_pos.len() * size_of::<f32>(),
                    )
                }),
            },
            peridot::stdengine::MeshVertexStream {
                attributes: vec![peridot::stdengine::MeshVertexAttribute {
                    semantic: peridot::stdengine::MeshVertexSemantic::Texcoord(0),
                    format: peridot::stdengine::MeshVertexFormat::Float2,
                    offset: 0,
                }],
                stride: (size_of::<f32>() * 2) as _,
                data: Vec::from(unsafe {
                    core::slice::from_raw_parts(
                        plane_mesh_vts_uv.as_ptr().cast::<u8>(),
                        plane_mesh_vts_uv.len() * size_of::<f32>(),
                    )
                }),
            },
        ],
        primitive_topology: peridot::stdengine::MeshPrimitiveTopology::TriangleList,
    })
}
