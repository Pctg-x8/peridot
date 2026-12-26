pub mod peridot {
    pub mod wit {
        wit_bindgen::generate!({ path: "../../wit", inline: "package peridot:combined; world exposure { include peridot:peridot/core; import peridot:peridot/stdengine; }", generate_all });
    }

    pub use self::wit::Guest as ScriptImpl;

    #[macro_export]
    macro_rules! export {
        ($ty_name: ident) => {
            $crate::peridot::wit::export!($ty_name with_types_in $crate::peridot::wit);
        }
    }
    pub use export;

    pub mod debug {
        use super::wit;

        #[inline(always)]
        pub fn log(message: &str) {
            self::wit::peridot::peridot::debug::log(message);
        }
    }

    pub mod time {
        use super::wit;

        #[inline(always)]
        pub fn delta_time() -> f32 {
            self::wit::peridot::peridot::time::delta_time()
        }
    }

    pub mod stdengine {
        use peridot_math::{Quaternion, QuaternionF32, Vector3, Vector3F32};

        use super::wit;

        pub use self::wit::peridot::peridot::stdengine::{
            EntityCameraData, EntityCameraDepthStencilBufferRequirement, EntityCameraOutputSize,
            EntityCameraProjectionMethod, EntityCameraProjectionMethodOrthographic,
            EntityCameraProjectionMethodPerspective, EntityCameraProjectionMethodPhysical,
            EntityCameraProjectionMethodUi, EntityCameraScreenFitting, Mesh as MeshConstruct,
            MeshIndex, MeshPrimitiveTopology, MeshVertexAttribute, MeshVertexFormat,
            MeshVertexSemantic, MeshVertexStream,
        };

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct RuntimeAssetHandle(self::wit::peridot::peridot::stdengine::RuntimeAssetHandle);

        pub trait LoadableAssetType {
            const ASSET_TYPE: u64;

            unsafe fn wrap_untyped_unchecked(h: RuntimeAssetHandle) -> Self;
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct Shader(RuntimeAssetHandle);
        impl LoadableAssetType for Shader {
            const ASSET_TYPE: u64 = 0;

            #[inline(always)]
            unsafe fn wrap_untyped_unchecked(h: RuntimeAssetHandle) -> Self {
                Self(h)
            }
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct Material(RuntimeAssetHandle);
        impl LoadableAssetType for Material {
            const ASSET_TYPE: u64 = 1;

            #[inline(always)]
            unsafe fn wrap_untyped_unchecked(h: RuntimeAssetHandle) -> Self {
                Self(h)
            }
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct Mesh(RuntimeAssetHandle);
        impl LoadableAssetType for Mesh {
            const ASSET_TYPE: u64 = 2;

            #[inline(always)]
            unsafe fn wrap_untyped_unchecked(h: RuntimeAssetHandle) -> Self {
                Self(h)
            }
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct Prefab(RuntimeAssetHandle);
        impl LoadableAssetType for Prefab {
            const ASSET_TYPE: u64 = 3;

            #[inline(always)]
            unsafe fn wrap_untyped_unchecked(h: RuntimeAssetHandle) -> Self {
                Self(h)
            }
        }

        #[inline(always)]
        pub fn load_asset<T: LoadableAssetType>(identifier: &str) -> Result<Option<T>, ()> {
            self::wit::peridot::peridot::stdengine::load_asset(identifier, T::ASSET_TYPE)
                .map(|x| x.map(|x| unsafe { T::wrap_untyped_unchecked(RuntimeAssetHandle(x)) }))
        }

        #[inline(always)]
        pub fn create_runtime_asset_mesh(mesh: &MeshConstruct) -> Mesh {
            Mesh(RuntimeAssetHandle(
                self::wit::peridot::peridot::stdengine::create_runtime_asset_mesh(mesh),
            ))
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct Entity(u64);
        impl Entity {
            #[inline(always)]
            pub fn new() -> Self {
                Self(self::wit::peridot::peridot::stdengine::create_entity())
            }

            #[inline(always)]
            pub fn transform(&self) -> EntityTransform {
                EntityTransform(*self)
            }

            #[inline(always)]
            pub fn set_camera(&self, data: EntityCameraData) {
                self::wit::peridot::peridot::stdengine::entity_set_camera(self.0, data);
            }

            #[inline(always)]
            pub fn set_render_data(&self, mesh: Mesh, material: Material) {
                self::wit::peridot::peridot::stdengine::entity_set_render_data(
                    self.0,
                    mesh.0.0,
                    material.0.0,
                );
            }
        }

        #[repr(transparent)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub struct EntityTransform(Entity);
        impl EntityTransform {
            #[inline(always)]
            pub fn entity(&self) -> Entity {
                self.0
            }

            #[inline(always)]
            pub fn position(&self) -> Vector3F32 {
                let (x, y, z) =
                    self::wit::peridot::peridot::stdengine::entity_transform_get_position(self.0.0);

                Vector3(x, y, z)
            }

            #[inline(always)]
            pub fn set_position(&self, v: Vector3F32) {
                self::wit::peridot::peridot::stdengine::entity_transform_set_position(
                    self.0.0, v.0, v.1, v.2,
                );
            }

            #[inline(always)]
            pub fn rotation(&self) -> QuaternionF32 {
                let (x, y, z, w) =
                    self::wit::peridot::peridot::stdengine::entity_transform_get_rotation(self.0.0);

                Quaternion(x, y, z, w)
            }

            #[inline(always)]
            pub fn set_rotation(&self, v: QuaternionF32) {
                self::wit::peridot::peridot::stdengine::entity_transform_set_rotation(
                    self.0.0, v.0, v.1, v.2, v.3,
                );
            }

            #[inline(always)]
            pub fn scale(&self) -> Vector3F32 {
                let (x, y, z) =
                    self::wit::peridot::peridot::stdengine::entity_transform_get_scale(self.0.0);

                Vector3(x, y, z)
            }

            #[inline(always)]
            pub fn set_scale(&self, v: Vector3F32) {
                self::wit::peridot::peridot::stdengine::entity_transform_set_scale(
                    self.0.0, v.0, v.1, v.2,
                );
            }
        }
    }
}

#[repr(transparent)]
struct UnsafeSyncCell<T>(core::cell::Cell<T>);
unsafe impl<T> Sync for UnsafeSyncCell<T> where T: Sync {}
unsafe impl<T> Send for UnsafeSyncCell<T> where T: Send {}

static PLANE_ENTITY: UnsafeSyncCell<peridot::stdengine::Entity> =
    UnsafeSyncCell(core::cell::Cell::new(unsafe {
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
