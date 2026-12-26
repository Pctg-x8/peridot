pub mod wit {
    wit_bindgen::generate!({ path: "../../wit", world: "world-stdengine" });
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
