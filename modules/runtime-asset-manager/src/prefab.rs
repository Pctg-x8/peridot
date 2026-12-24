use peridot::{Engine, FromAssetBlob, NativeLinker};
use peridot_math::{QuaternionF32, Vector3F32};
use peridot_memory_manager::MemoryManager;
use peridot_prefab_base::{GeneratedPrefabAsset, GeneratedPrefabEntity};

use crate::{
    AssetResource, AssetResourceType, RuntimeMaterial, RuntimeMesh, RuntimeResource,
    TypedAssetResourceHandle,
};

pub struct RuntimePrefab {
    pub root_entity: RuntimePrefabEntity,
}
impl RuntimeResource for RuntimePrefab {
    #[inline(always)]
    fn extract_ref(packed: &crate::AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Prefab(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> crate::AssetResource {
        AssetResource::Prefab(self)
    }
}

impl AssetResourceType for GeneratedPrefabAsset {
    type Error = Box<dyn std::error::Error>;
    type RuntimeResourceType = RuntimePrefab;

    fn load_core(
        id: &peridot::AssetID,
        dep_loader: &mut crate::RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let content = Self::from_asset_blob(engine.open_raw_asset_by_id(id.clone())?)?;

        // println!("prefab content: {:#?}", content.root_entity);

        Ok(AssetResource::Prefab(RuntimePrefab {
            root_entity: convert_recursive(content.root_entity, dep_loader, engine, mm)?,
        }))
    }
}

fn convert_recursive(
    asset: GeneratedPrefabEntity,
    dep_loader: &mut crate::RuntimeAssetManager,
    engine: &mut Engine<impl NativeLinker>,
    mm: &mut MemoryManager,
) -> Result<RuntimePrefabEntity, Box<dyn std::error::Error>> {
    Ok(RuntimePrefabEntity {
        transform: RuntimePrefabEntityTransformData {
            position: asset.transform.position,
            rotation: asset.transform.rotation,
            scale: asset.transform.scale,
            children: asset
                .transform
                .children
                .into_iter()
                .map(|c| convert_recursive(c, dep_loader, engine, mm))
                .collect::<Result<Vec<_>, _>>()?,
        },
        render: match asset.render {
            None => None,
            Some(r) => 'resolve_deps: {
                let Some(mesh) =
                    dep_loader.load_by_id::<peridot_mesh::AssetCore>(&r.mesh, engine, mm)?
                else {
                    tracing::warn!(id = ?r.mesh, "invalid mesh ref");
                    break 'resolve_deps None;
                };
                let Some(material) = dep_loader.load_by_id::<peridot_material::MaterialAsset>(
                    &r.material,
                    engine,
                    mm,
                )?
                else {
                    tracing::warn!(id = ?r.material, "invalid material ref");
                    break 'resolve_deps None;
                };

                Some(RuntimePrefabEntityRenderData { mesh, material })
            }
        },
    })
}

pub struct RuntimePrefabEntity {
    pub transform: RuntimePrefabEntityTransformData,
    pub render: Option<RuntimePrefabEntityRenderData>,
}

pub struct RuntimePrefabEntityTransformData {
    pub position: Vector3F32,
    pub rotation: QuaternionF32,
    pub scale: Vector3F32,
    pub children: Vec<RuntimePrefabEntity>,
}

pub struct RuntimePrefabEntityRenderData {
    pub mesh: TypedAssetResourceHandle<RuntimeMesh>,
    pub material: TypedAssetResourceHandle<RuntimeMaterial>,
}
