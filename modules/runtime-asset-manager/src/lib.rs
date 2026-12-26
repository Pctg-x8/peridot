use std::{collections::HashMap, ffi::CString, num::NonZeroUsize};

use bedrock::{self as br, ImageChild, ShaderModule};
use ktx::Texture;
use peridot::FromAssetBlob;
use peridot_image::StdTexture2DAsset;
use peridot_material::{
    CullingMode, MaterialAsset, MaterialPropertyBlock, MaterialPropertySlot, PrimitiveOrder,
};
use peridot_sprite_atlas::SpriteAsset;

mod prefab;
pub use self::prefab::*;

pub struct RuntimeAssetManager {
    loaded_assets: HashMap<peridot::AssetID, AssetResourceHandle>,
    asset_resources: Vec<AssetResource>,
}
impl RuntimeAssetManager {
    pub fn new() -> Self {
        Self {
            loaded_assets: HashMap::new(),
            asset_resources: Vec::new(),
        }
    }

    pub fn load<T: AssetResourceType + peridot::LogicalAssetData>(
        &mut self,
        identifier: &str,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<Option<TypedAssetResourceHandle<T::RuntimeResourceType>>, T::Error> {
        let Some(asset_id) = engine.resolve_runtime_asset_id::<T>(identifier) else {
            return Ok(None);
        };

        self.load_by_id::<T>(&asset_id, engine, mm)
    }

    pub fn load_by_id<T: AssetResourceType>(
        &mut self,
        id: &peridot::AssetID,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<Option<TypedAssetResourceHandle<T::RuntimeResourceType>>, T::Error> {
        if let Some(&loaded) = self.loaded_assets.get(id) {
            tracing::info!(?id, "Asset has been loaded already");
            return Ok(Some(TypedAssetResourceHandle(
                loaded,
                core::marker::PhantomData,
            )));
        }

        tracing::info!(?id, "Loading Asset");
        let asset = T::load_core(id, self, engine, mm)?;
        self.asset_resources.push(asset);
        let handle = AssetResourceHandle::from_array_index(self.asset_resources.len() - 1);
        self.loaded_assets.insert(id.clone(), handle);

        Ok(Some(TypedAssetResourceHandle(
            handle,
            core::marker::PhantomData,
        )))
    }

    pub fn create<Source: RuntimeResourceSource>(
        &mut self,
        source: Source,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> TypedAssetResourceHandle<Source::Resource> {
        let res = source.build_resource(engine, mm);
        self.asset_resources.push(res.into_packed());
        let handle = AssetResourceHandle::from_array_index(self.asset_resources.len() - 1);

        TypedAssetResourceHandle(handle, core::marker::PhantomData)
    }

    #[inline(always)]
    pub fn get(&self, handle: &AssetResourceHandle) -> Option<&AssetResource> {
        self.asset_resources.get(handle.to_array_index())
    }

    #[inline(always)]
    pub fn get_of<T: RuntimeResource>(
        &self,
        handle: &AssetResourceHandle,
    ) -> Result<&T, GetResourceError> {
        T::extract_ref(self.get(handle).ok_or(GetResourceError::InvalidHandle)?)
            .ok_or(GetResourceError::NotAType)
    }

    #[inline(always)]
    pub fn get_typed<T: RuntimeResource>(
        &self,
        handle: &TypedAssetResourceHandle<T>,
    ) -> Result<&T, GetResourceError> {
        self.get_of::<T>(&handle.0)
    }
}

#[derive(thiserror::Error, Debug)]
pub enum GetResourceError {
    #[error("invalid handle")]
    InvalidHandle,
    #[error("not a type")]
    NotAType,
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AssetResourceHandle(NonZeroUsize);
impl AssetResourceHandle {
    #[inline(always)]
    pub const fn expose_scripting_value(&self) -> u64 {
        self.0.get() as _
    }

    #[inline(always)]
    pub const unsafe fn from_exposed_scripting_value(v: u64) -> Self {
        Self(unsafe { NonZeroUsize::new_unchecked(v as _) })
    }

    #[inline(always)]
    pub const unsafe fn into_typed_unchecked<T: RuntimeResource>(
        self,
    ) -> TypedAssetResourceHandle<T> {
        TypedAssetResourceHandle(self, core::marker::PhantomData)
    }

    const fn to_array_index(self) -> usize {
        self.0.get() - 1
    }

    const fn from_array_index(x: usize) -> Self {
        Self(unsafe { NonZeroUsize::new_unchecked(x + 1) })
    }
}

#[repr(transparent)]
pub struct TypedAssetResourceHandle<T: RuntimeResource>(
    AssetResourceHandle,
    core::marker::PhantomData<T>,
);
impl<T: RuntimeResource> Clone for TypedAssetResourceHandle<T> {
    #[inline(always)]
    fn clone(&self) -> Self {
        *self
    }
}
impl<T: RuntimeResource> Copy for TypedAssetResourceHandle<T> {}
impl<T: RuntimeResource> core::fmt::Debug for TypedAssetResourceHandle<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple(&format!(
            "TypedAssetResourceHandle<{}>",
            core::any::type_name::<T>()
        ))
        .field(&self.0)
        .finish()
    }
}
impl<T: RuntimeResource> core::cmp::PartialEq for TypedAssetResourceHandle<T> {
    #[inline(always)]
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}
impl<T: RuntimeResource> core::cmp::Eq for TypedAssetResourceHandle<T> {}
impl<T: RuntimeResource> core::hash::Hash for TypedAssetResourceHandle<T> {
    #[inline(always)]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.hash(state)
    }
}
impl<T: RuntimeResource> TypedAssetResourceHandle<T> {
    #[inline(always)]
    pub const fn into_untyped(self) -> AssetResourceHandle {
        self.0
    }
}

pub enum AssetResource {
    Texture2D(RuntimeTexture2D),
    Mesh(RuntimeMesh),
    Shader(RuntimeShader),
    Material(RuntimeMaterial),
    Sprite(RuntimeSprite),
    SpriteAtlas(RuntimeSpriteAtlas),
    Prefab(RuntimePrefab),
}

pub trait RuntimeResource {
    fn extract_ref(packed: &AssetResource) -> Option<&Self>;
    fn into_packed(self) -> AssetResource;
}

pub trait RuntimeResourceSource {
    type Resource: RuntimeResource;

    fn build_resource(
        self,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Self::Resource;
}

pub struct RuntimeSprite {
    pub data: peridot_sprite_atlas::SpriteAsset,
    pub dep_atlas: TypedAssetResourceHandle<RuntimeTexture2D>,
}
impl RuntimeResource for RuntimeSprite {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Sprite(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::Sprite(self)
    }
}
impl RuntimeSprite {
    #[inline(always)]
    pub fn uvst(&self, atlas: &RuntimeTexture2D) -> peridot_math::Vector4F32 {
        self.data.uvst(atlas.width, atlas.height)
    }
}

pub struct RuntimeSpriteAtlas {
    pub texture: TypedAssetResourceHandle<RuntimeTexture2D>,
    pub sprites: HashMap<String, TypedAssetResourceHandle<RuntimeSprite>>,
}
impl RuntimeResource for RuntimeSpriteAtlas {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::SpriteAtlas(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::SpriteAtlas(self)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RuntimeTextureSamplerKey {
    /// MSB (addressing_w:3)(addressing_v:3)(addressing_u:3)(mag_filter:2)(min_filter:2) LSB
    pub packed_flags: u32,
}
impl RuntimeTextureSamplerKey {
    fn from_asset_data(data: &peridot_image::StdTextureSamplerConfig) -> Self {
        Self {
            packed_flags: (data.min_filter as u32 & 0x03)
                | ((data.mag_filter as u32 & 0x03) << 2)
                | ((data.addressing_u as u32 & 0x07) << 4)
                | ((data.addressing_v as u32 & 0x07) << 7)
                | ((data.addressing_w as u32 & 0x07) << 10),
        }
    }

    #[inline(always)]
    fn extract_min_filter(&self) -> peridot_image::StdTextureSamplerFilteringMode {
        ((self.packed_flags & 0x03) as u8)
            .try_into()
            .unwrap_or_default()
    }

    #[inline(always)]
    fn extract_mag_filter(&self) -> peridot_image::StdTextureSamplerFilteringMode {
        (((self.packed_flags >> 2) & 0x03) as u8)
            .try_into()
            .unwrap_or_default()
    }

    #[inline(always)]
    fn extract_addressing_u(&self) -> peridot_image::StdTextureSamplerAddressingMode {
        (((self.packed_flags >> 4) & 0x07) as u8)
            .try_into()
            .unwrap_or_default()
    }

    #[inline(always)]
    fn extract_addressing_v(&self) -> peridot_image::StdTextureSamplerAddressingMode {
        (((self.packed_flags >> 7) & 0x07) as u8)
            .try_into()
            .unwrap_or_default()
    }

    #[inline(always)]
    fn extract_addressing_w(&self) -> peridot_image::StdTextureSamplerAddressingMode {
        (((self.packed_flags >> 10) & 0x07) as u8)
            .try_into()
            .unwrap_or_default()
    }

    pub fn make_vk_create_info(&self) -> br::vk::VkSamplerCreateInfo {
        br::vk::VkSamplerCreateInfo {
            sType: <br::vk::VkSamplerCreateInfo as br::TypedVulkanStructure>::TYPE,
            pNext: core::ptr::null(),
            minFilter: match self.extract_min_filter() {
                peridot_image::StdTextureSamplerFilteringMode::Nearest => br::vk::VK_FILTER_NEAREST,
                peridot_image::StdTextureSamplerFilteringMode::Linear => br::vk::VK_FILTER_LINEAR,
            },
            magFilter: match self.extract_mag_filter() {
                peridot_image::StdTextureSamplerFilteringMode::Nearest => br::vk::VK_FILTER_NEAREST,
                peridot_image::StdTextureSamplerFilteringMode::Linear => br::vk::VK_FILTER_LINEAR,
            },
            mipmapMode: br::vk::VK_SAMPLER_MIPMAP_MODE_LINEAR,
            addressModeU: match self.extract_addressing_u() {
                peridot_image::StdTextureSamplerAddressingMode::Wrap => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Mirror => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_MIRRORED_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Clamp => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
                }
            },
            addressModeV: match self.extract_addressing_v() {
                peridot_image::StdTextureSamplerAddressingMode::Wrap => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Mirror => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_MIRRORED_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Clamp => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
                }
            },
            addressModeW: match self.extract_addressing_w() {
                peridot_image::StdTextureSamplerAddressingMode::Wrap => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Mirror => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_MIRRORED_REPEAT
                }
                peridot_image::StdTextureSamplerAddressingMode::Clamp => {
                    br::vk::VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
                }
            },
            anisotropyEnable: br::vk::VK_FALSE,
            maxAnisotropy: 0.0,
            compareEnable: br::vk::VK_FALSE,
            compareOp: 0,
            mipLodBias: 0.0,
            minLod: 0.0,
            maxLod: 0.0,
            borderColor: 0,
            unnormalizedCoordinates: br::vk::VK_FALSE,
            flags: 0,
        }
    }
}

pub struct RuntimeTexture2D {
    pub gfx_resource: br::ImageViewObject<peridot_memory_manager::Image>,
    pub sampler_key: RuntimeTextureSamplerKey,
    pub width: u32,
    pub height: u32,
}
impl RuntimeResource for RuntimeTexture2D {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Texture2D(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::Texture2D(self)
    }
}

pub trait AssetResourceType {
    type Error;
    type RuntimeResourceType: RuntimeResource;

    fn load_core(
        id: &peridot::AssetID,
        dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error>;
}
impl AssetResourceType for peridot_image::StdTexture2DAsset {
    type Error = <Self as peridot::FromAssetBlob>::Error;
    type RuntimeResourceType = RuntimeTexture2D;

    fn load_core(
        id: &peridot::AssetID,
        _dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let mut content = <Self as peridot::FromAssetBlob>::from_asset_blob(
            engine.open_raw_asset_by_id(id.clone())?,
        )?;

        // TODO: proper handle transcoding
        assert!(content.tex.needs_transcoding());
        content
            .tex
            .transcode_basis(ktx::ffi::KTX_TTF_BC7_RGBA, ktx::TranscodeFlags::empty())
            .expect("transcode_basis");
        let width = content.tex.base_width();
        let height = content.tex.base_height();
        let offs = content.tex.image_offset(0, 0, 0).expect("image_offset");

        // TODO: batch gfx resource allocation and uploading
        let gfx_resource = mm
            .allocate_device_local_image(
                engine.graphics().device(),
                br::ImageCreateInfo::new(
                    br::Extent2D { width, height },
                    br::vk::VK_FORMAT_BC7_SRGB_BLOCK,
                )
                .with_usage(br::ImageUsageFlags::SAMPLED | br::ImageUsageFlags::TRANSFER_DEST),
            )
            .expect("gfx_resource.allocate");
        let gfx_resource = br::ImageViewBuilder::new(
            gfx_resource,
            br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
        )
        .create()
        .expect("gfx_resource.view.create");
        let mut staging_resource = mm
            .allocate_upload_linear_image_buffer(
                engine.graphics().device(),
                width,
                height,
                peridot::PixelFormat::BC7_SRGB,
                br::BufferUsage::TRANSFER_SRC,
            )
            .expect("staging_resource.allocate");
        staging_resource
            .copy_content_from_slice(unsafe {
                core::slice::from_raw_parts(content.tex.data().add(offs), content.tex.data_size())
            })
            .expect("write image upload buffer");

        engine
            .submit_commands(|c| {
                c.pipeline_barrier(
                    br::PipelineStageFlags::TOP_OF_PIPE,
                    br::PipelineStageFlags::TRANSFER,
                    0,
                    &[],
                    &[],
                    &[br::ImageMemoryBarrier::new(
                        gfx_resource.image(),
                        br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1).0,
                        br::ImageLayout::TransferDestOpt.from_undefined(),
                    )],
                )
                .copy_buffer_to_image(
                    &staging_resource.inner,
                    gfx_resource.image(),
                    br::ImageLayout::TransferDestOpt,
                    &[br::vk::VkBufferImageCopy {
                        bufferOffset: 0,
                        bufferRowLength: staging_resource.row_texels,
                        bufferImageHeight: height,
                        imageSubresource: br::ImageSubresourceLayers::new(
                            br::AspectMask::COLOR,
                            0,
                            0..1,
                        )
                        .0,
                        imageOffset: br::Offset3D { x: 0, y: 0, z: 0 },
                        imageExtent: br::Extent3D {
                            width,
                            height,
                            depth: 1,
                        },
                    }],
                )
                .pipeline_barrier(
                    br::PipelineStageFlags::TRANSFER,
                    br::PipelineStageFlags::FRAGMENT_SHADER,
                    0,
                    &[],
                    &[],
                    &[br::ImageMemoryBarrier::new(
                        gfx_resource.image(),
                        br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1).0,
                        br::ImageLayout::ShaderReadOnlyOpt.from_undefined(),
                    )
                    .access_mask_transition(0, br::AccessFlags::SHADER.read)],
                )
            })
            .expect("submit data copy");

        Ok(AssetResource::Texture2D(RuntimeTexture2D {
            gfx_resource,
            sampler_key: RuntimeTextureSamplerKey::from_asset_data(&content.sampler),
            width,
            height,
        }))
    }
}
impl AssetResourceType for peridot_sprite_atlas::SpriteAsset {
    type Error = <Self as peridot::FromAssetBlob>::Error;
    type RuntimeResourceType = RuntimeSprite;

    fn load_core(
        id: &peridot::AssetID,
        dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let content = <Self as peridot::FromAssetBlob>::from_asset_blob(
            engine.open_raw_asset_by_id(id.clone())?,
        )?;

        let dep_atlas = dep_loader
            .load_by_id::<peridot_image::StdTexture2DAsset>(&content.atlas_texture_id, engine, mm)
            .expect("failed to load dependency")
            .expect("no dep");

        Ok(AssetResource::Sprite(RuntimeSprite {
            data: content,
            dep_atlas,
        }))
    }
}
impl AssetResourceType for peridot_sprite_atlas::SpriteAtlasAsset {
    type Error = <Self as peridot::FromAssetBlob>::Error;
    type RuntimeResourceType = RuntimeSpriteAtlas;

    fn load_core(
        id: &peridot::AssetID,
        dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let content = <Self as peridot::FromAssetBlob>::from_asset_blob(
            engine.open_raw_asset_by_id(id.clone())?,
        )?;

        let texture = dep_loader
            .load_by_id::<peridot_image::StdTexture2DAsset>(&content.texture_asset_id, engine, mm)
            .expect("Failed to load dependency")
            .expect("no dependent asset?");
        let sprites = content
            .sprite_ids
            .into_iter()
            .map(|(name, id)| {
                (
                    name,
                    dep_loader
                        .load_by_id::<peridot_sprite_atlas::SpriteAsset>(&id, engine, mm)
                        .expect("Failed to load dependency")
                        .expect("no dependent asset?"),
                )
            })
            .collect::<HashMap<_, _>>();

        Ok(AssetResource::SpriteAtlas(RuntimeSpriteAtlas {
            texture,
            sprites,
        }))
    }
}

pub trait ShaderSemanticVertexLocationProvider {
    fn vertex_ipnut_location_for_semantic(&self, sem: &peridot::VertexInputSemantic)
    -> Option<u32>;
}
impl ShaderSemanticVertexLocationProvider for RuntimeShader {
    #[inline(always)]
    fn vertex_ipnut_location_for_semantic(
        &self,
        sem: &peridot::VertexInputSemantic,
    ) -> Option<u32> {
        self.vertex_input_semantic_to_location(sem)
    }
}

pub struct RuntimeMeshVkPipelineVertexInputState {
    pub bindings: Vec<br::VertexInputBindingDescription>,
    pub attributes: Vec<br::VertexInputAttributeDescription>,
}
impl RuntimeMeshVkPipelineVertexInputState {
    #[inline(always)]
    pub fn build_state<'a>(&'a self) -> br::PipelineVertexInputStateCreateInfo<'a> {
        br::PipelineVertexInputStateCreateInfo::new(&self.bindings, &self.attributes)
    }
}

pub struct RuntimeMeshVertexStream {
    pub buffer_offset: u64,
    pub buffer_stride: u32,
    pub attributes: Vec<(peridot_mesh::Attribute, peridot_mesh::AttributeData)>,
}
pub struct RuntimeMeshIndexStream {
    pub buffer_offset: u64,
    pub r#type: peridot_mesh::IndexType,
    pub count: u32,
}
pub struct RuntimeMesh {
    pub gfx_resource: peridot_memory_manager::Buffer,
    pub topology: peridot_mesh::PrimitiveTopology,
    pub vertex_count: u32,
    pub vertex_streams: Vec<RuntimeMeshVertexStream>,
    pub index: Option<RuntimeMeshIndexStream>,
}
impl RuntimeResource for RuntimeMesh {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Mesh(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::Mesh(self)
    }
}
impl RuntimeMesh {
    pub fn vk_pipeline_vertex_input_state(
        &self,
        shader: &(impl ShaderSemanticVertexLocationProvider + ?Sized),
    ) -> RuntimeMeshVkPipelineVertexInputState {
        let mut bindings = Vec::with_capacity(self.vertex_streams.len());
        let mut attributes = Vec::new();
        for (binding, s) in self.vertex_streams.iter().enumerate() {
            bindings.push(br::VertexInputBindingDescription::per_vertex(
                binding as _,
                s.buffer_stride,
            ));

            for (a, ad) in s.attributes.iter() {
                let Some(loc) = shader.vertex_ipnut_location_for_semantic(&a.to_semantic()) else {
                    tracing::warn!(attribute = ?a, "attribute is not supported by the shader, ignoring");
                    continue;
                };

                attributes.push(br::VertexInputAttributeDescription(
                    br::vk::VkVertexInputAttributeDescription {
                        binding: binding as _,
                        location: loc,
                        format: ad.element_type.into_vk_format(),
                        offset: ad.offset as _,
                    },
                ));
            }
        }

        RuntimeMeshVkPipelineVertexInputState {
            bindings,
            attributes,
        }
    }

    pub fn vk_pipeline_input_assembly_state(&self) -> br::PipelineInputAssemblyStateCreateInfo {
        br::PipelineInputAssemblyStateCreateInfo::new(self.topology.into_vk())
    }
}

impl RuntimeResourceSource for peridot::Primitive<peridot::VertexUV2D> {
    type Resource = RuntimeMesh;

    fn build_resource(
        self,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Self::Resource {
        let vertex_count = self.vertices.len() as u32;

        // TODO: batch resource creation/uploading
        let mut prealloc = peridot::BufferPrealloc::new(engine.graphics());
        let pos_stream_offset = prealloc
            .add(peridot::BufferContent::vertices::<peridot_math::Vector2F32>(self.vertices.len()));
        let misc_stream_offset = prealloc
            .add(peridot::BufferContent::vertices::<peridot_math::Vector2F32>(self.vertices.len()));
        let buffer_size = prealloc.total_size();
        let device_buffer = mm
            .allocate_device_local_buffer(
                engine.graphics().device(),
                prealloc
                    .build_desc()
                    .with_usage(br::BufferUsage::TRANSFER_DEST),
            )
            .expect("buffer.device.alloc");
        let mut upload_buffer = mm
            .allocate_upload_buffer(
                engine.graphics().device(),
                prealloc.build_desc_custom_usage(br::BufferUsage::TRANSFER_SRC),
            )
            .expect("buffer.upload.create");
        upload_buffer
            .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| {
                for (n, v) in self.vertices.into_iter().enumerate() {
                    unsafe {
                        p.ptr()
                            .byte_add(pos_stream_offset as usize)
                            .cast::<peridot_math::Vector2F32>()
                            .add(n)
                            .write(v.pos);
                        p.ptr()
                            .byte_add(misc_stream_offset as usize)
                            .cast::<peridot_math::Vector2F32>()
                            .add(n)
                            .write(v.uv);
                    }
                }
            })
            .expect("buffer.upload.write");
        engine
            .submit_commands(|rec| {
                rec.copy_buffer(
                    &upload_buffer,
                    &device_buffer,
                    &[br::BufferCopy::mirror(0, buffer_size)],
                )
                .pipeline_barrier(
                    br::PipelineStageFlags::TRANSFER,
                    br::PipelineStageFlags::VERTEX_INPUT,
                    0,
                    &[br::MemoryBarrier::new(
                        br::AccessFlags::TRANSFER.write,
                        br::AccessFlags::VERTEX_ATTRIBUTE_READ,
                    )],
                    &[],
                    &[],
                )
            })
            .expect("upload.gfx_command");

        RuntimeMesh {
            gfx_resource: device_buffer,
            topology: peridot_mesh::PrimitiveTopology::TriangleStrip,
            vertex_count,
            vertex_streams: vec![
                RuntimeMeshVertexStream {
                    buffer_offset: pos_stream_offset,
                    buffer_stride: size_of::<peridot_math::Vector2F32>() as _,
                    attributes: vec![(
                        peridot_mesh::Attribute::Position,
                        peridot_mesh::AttributeData {
                            offset: 0,
                            element_type: peridot_mesh::BufferElementType::Float2,
                        },
                    )],
                },
                RuntimeMeshVertexStream {
                    buffer_offset: misc_stream_offset,
                    buffer_stride: size_of::<peridot_math::Vector2F32>() as _,
                    attributes: vec![(
                        peridot_mesh::Attribute::Texcoord(0),
                        peridot_mesh::AttributeData {
                            offset: 0,
                            element_type: peridot_mesh::BufferElementType::Float2,
                        },
                    )],
                },
            ],
            index: None,
        }
    }
}
impl RuntimeResourceSource for peridot::Primitive<peridot::VertexUV> {
    type Resource = RuntimeMesh;

    fn build_resource(
        self,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Self::Resource {
        let vertex_count = self.vertices.len() as u32;

        // TODO: batch resource creation/uploading
        let mut prealloc = peridot::BufferPrealloc::new(engine.graphics());
        let pos_stream_offset = prealloc
            .add(peridot::BufferContent::vertices::<peridot_math::Vector4F32>(self.vertices.len()));
        let misc_stream_offset = prealloc
            .add(peridot::BufferContent::vertices::<peridot_math::Vector4F32>(self.vertices.len()));
        let buffer_size = prealloc.total_size();
        let device_buffer = mm
            .allocate_device_local_buffer(
                engine.graphics().device(),
                prealloc
                    .build_desc()
                    .with_usage(br::BufferUsage::TRANSFER_DEST),
            )
            .expect("buffer.device.alloc");
        let mut upload_buffer = mm
            .allocate_upload_buffer(
                engine.graphics().device(),
                prealloc.build_desc_custom_usage(br::BufferUsage::TRANSFER_SRC),
            )
            .expect("buffer.upload.create");
        upload_buffer
            .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| {
                for (n, v) in self.vertices.into_iter().enumerate() {
                    unsafe {
                        p.ptr()
                            .byte_add(pos_stream_offset as usize)
                            .cast::<peridot_math::Vector4F32>()
                            .add(n)
                            .write(v.pos);
                        p.ptr()
                            .byte_add(misc_stream_offset as usize)
                            .cast::<peridot_math::Vector4F32>()
                            .add(n)
                            .write(v.uv);
                    }
                }
            })
            .expect("buffer.upload.write");
        engine
            .submit_commands(|rec| {
                rec.copy_buffer(
                    &upload_buffer,
                    &device_buffer,
                    &[br::BufferCopy::mirror(0, buffer_size)],
                )
                .pipeline_barrier(
                    br::PipelineStageFlags::TRANSFER,
                    br::PipelineStageFlags::VERTEX_INPUT,
                    0,
                    &[br::MemoryBarrier::new(
                        br::AccessFlags::TRANSFER.write,
                        br::AccessFlags::VERTEX_ATTRIBUTE_READ,
                    )],
                    &[],
                    &[],
                )
            })
            .expect("upload.gfx_command");

        RuntimeMesh {
            gfx_resource: device_buffer,
            topology: peridot_mesh::PrimitiveTopology::TriangleStrip,
            vertex_count,
            vertex_streams: vec![
                RuntimeMeshVertexStream {
                    buffer_offset: pos_stream_offset,
                    buffer_stride: size_of::<peridot_math::Vector4F32>() as _,
                    attributes: vec![(
                        peridot_mesh::Attribute::Position,
                        peridot_mesh::AttributeData {
                            offset: 0,
                            element_type: peridot_mesh::BufferElementType::Float4,
                        },
                    )],
                },
                RuntimeMeshVertexStream {
                    buffer_offset: misc_stream_offset,
                    buffer_stride: size_of::<peridot_math::Vector4F32>() as _,
                    attributes: vec![(
                        peridot_mesh::Attribute::Texcoord(0),
                        peridot_mesh::AttributeData {
                            offset: 0,
                            element_type: peridot_mesh::BufferElementType::Float4,
                        },
                    )],
                },
            ],
            index: None,
        }
    }
}

pub struct RuntimeMeshConstruct {
    pub index: Option<RuntimeMeshConstructIndexStream>,
    pub vertex_streams: Vec<RuntimeMeshConstructVertexStream>,
    pub primitive_topology: RuntimeMeshConstructPrimitiveTopology,
}

pub enum RuntimeMeshConstructIndexStream {
    U16(Vec<u16>),
    U32(Vec<u32>),
}

pub struct RuntimeMeshConstructVertexStream {
    pub attributes: Vec<RuntimeMeshConstructVertexAttribute>,
    pub stride: u64,
    pub data: Vec<u8>,
}

pub struct RuntimeMeshConstructVertexAttribute {
    pub semantic: RuntimeMeshConstructVertexSemantic,
    pub format: RuntimeMeshConstructVertexFormat,
    pub offset: u64,
}

pub enum RuntimeMeshConstructVertexSemantic {
    Position(u8),
    Texcoord(u8),
}

pub enum RuntimeMeshConstructVertexFormat {
    Float2,
    Float3,
}

pub enum RuntimeMeshConstructPrimitiveTopology {
    TriangleList,
}

impl RuntimeResourceSource for RuntimeMeshConstruct {
    type Resource = RuntimeMesh;

    fn build_resource(
        self,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Self::Resource {
        let vertex_count = match self.index {
            Some(RuntimeMeshConstructIndexStream::U16(ref xs)) => xs.len() as u32,
            Some(RuntimeMeshConstructIndexStream::U32(ref xs)) => xs.len() as u32,
            None => self
                .vertex_streams
                .first()
                .map_or(0, |vs| (vs.data.len() as u64 / vs.stride) as u32),
        };

        // TODO: batch resource creation/uploading
        let mut prealloc = peridot::BufferPrealloc::new(engine.graphics());
        let mut vertex_stream_offsets = Vec::with_capacity(self.vertex_streams.len());
        for vs in self.vertex_streams.iter() {
            vertex_stream_offsets
                .push(prealloc.add(peridot::BufferContent::Vertex(vs.data.len() as _, 16)));
        }
        let index_stream_offset = match self.index {
            Some(RuntimeMeshConstructIndexStream::U16(ref xs)) => {
                Some(prealloc.add(peridot::BufferContent::indices::<u16>(xs.len())))
            }
            Some(RuntimeMeshConstructIndexStream::U32(ref xs)) => {
                Some(prealloc.add(peridot::BufferContent::indices::<u32>(xs.len())))
            }
            None => None,
        };
        let buffer_size = prealloc.total_size();
        let device_buffer = mm
            .allocate_device_local_buffer(
                engine.graphics().device(),
                prealloc
                    .build_desc()
                    .with_usage(br::BufferUsage::TRANSFER_DEST),
            )
            .expect("buffer.device.alloc");
        let mut upload_buffer = mm
            .allocate_upload_buffer(
                engine.graphics().device(),
                prealloc.build_desc_custom_usage(br::BufferUsage::TRANSFER_SRC),
            )
            .expect("buffer.upload.create");
        upload_buffer
            .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| {
                for (vs, &o) in self.vertex_streams.iter().zip(vertex_stream_offsets.iter()) {
                    unsafe {
                        p.ptr().byte_add(o as _).copy_from_nonoverlapping(core::ptr::NonNull::new_unchecked(vs.data.as_ptr().cast_mut()), vs.data.len());
                    }
                }

                match self.index {
                    Some(RuntimeMeshConstructIndexStream::U16(ref xs)) => unsafe {
                        p.ptr().byte_add(index_stream_offset.expect("index offset not generated?") as _).cast::<u16>().copy_from_nonoverlapping(core::ptr::NonNull::new_unchecked(xs.as_ptr().cast_mut()), xs.len());
                    },
                    Some(RuntimeMeshConstructIndexStream::U32(ref xs)) => unsafe {
                        p.ptr().byte_add(index_stream_offset.expect("index offset not generated?") as _).cast::<u32>().copy_from_nonoverlapping(core::ptr::NonNull::new_unchecked(xs.as_ptr().cast_mut()), xs.len());
                    }
                    None => ()
                }
            })
            .expect("buffer.upload.write");
        engine
            .submit_commands(|rec| {
                rec.copy_buffer(
                    &upload_buffer,
                    &device_buffer,
                    &[br::BufferCopy::mirror(0, buffer_size)],
                )
                .pipeline_barrier(
                    br::PipelineStageFlags::TRANSFER,
                    br::PipelineStageFlags::VERTEX_INPUT,
                    0,
                    &[br::MemoryBarrier::new(
                        br::AccessFlags::TRANSFER.write,
                        br::AccessFlags::VERTEX_ATTRIBUTE_READ,
                    )],
                    &[],
                    &[],
                )
            })
            .expect("upload.gfx_command");

        RuntimeMesh {
            gfx_resource: device_buffer,
            topology: match self.primitive_topology {
                RuntimeMeshConstructPrimitiveTopology::TriangleList => {
                    peridot_mesh::PrimitiveTopology::Triangles
                }
            },
            vertex_count,
            vertex_streams: self
                .vertex_streams
                .into_iter()
                .zip(vertex_stream_offsets)
                .map(|(vs, o)| RuntimeMeshVertexStream {
                    buffer_offset: o,
                    buffer_stride: vs.stride as _,
                    attributes: vs
                        .attributes
                        .into_iter()
                        .map(|a| {
                            (
                                match a.semantic {
                                    RuntimeMeshConstructVertexSemantic::Position(_) => {
                                        peridot_mesh::Attribute::Position
                                    }
                                    RuntimeMeshConstructVertexSemantic::Texcoord(n) => {
                                        peridot_mesh::Attribute::Texcoord(n)
                                    }
                                },
                                peridot_mesh::AttributeData {
                                    offset: a.offset as _,
                                    element_type: match a.format {
                                        RuntimeMeshConstructVertexFormat::Float2 => {
                                            peridot_mesh::BufferElementType::Float2
                                        }
                                        RuntimeMeshConstructVertexFormat::Float3 => {
                                            peridot_mesh::BufferElementType::Float3
                                        }
                                    },
                                },
                            )
                        })
                        .collect(),
                })
                .collect(),
            index: self.index.map(|x| match x {
                RuntimeMeshConstructIndexStream::U16(xs) => RuntimeMeshIndexStream {
                    buffer_offset: index_stream_offset.expect("index stream not allocated"),
                    r#type: peridot_mesh::IndexType::UInt16,
                    count: xs.len() as _,
                },
                RuntimeMeshConstructIndexStream::U32(xs) => RuntimeMeshIndexStream {
                    buffer_offset: index_stream_offset.expect("index stream not allocated"),
                    r#type: peridot_mesh::IndexType::UInt32,
                    count: xs.len() as _,
                },
            }),
        }
    }
}

impl AssetResourceType for peridot_mesh::AssetCore {
    type Error = std::io::Error;
    type RuntimeResourceType = RuntimeMesh;

    fn load_core(
        id: &peridot::AssetID,
        _dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let content = peridot_mesh::Asset::open(engine.open_raw_asset_by_id(id.clone())?)?;

        let mut buffer_top = 0u64;
        let mut vk_buffer_usage = br::BufferUsage::TRANSFER_DEST;
        let mut vertex_streams = Vec::with_capacity(content.vertex_streams.len());
        let mut vertex_byte_length_per_stream = Vec::with_capacity(content.vertex_streams.len());
        for (stream, attrs) in content.vertex_streams.iter() {
            let buffer_offset = peridot_math::round_up_pow2n_u64(
                buffer_top,
                stream.buffer.device_alignment_requirement as _,
            );
            let mut buffer_stride = 0;
            for (_a, ad) in attrs.iter() {
                buffer_stride = buffer_stride.max(ad.offset as u32 + ad.element_type.size() as u32);
            }

            vertex_streams.push(RuntimeMeshVertexStream {
                buffer_offset,
                buffer_stride,
                attributes: attrs.clone(),
            });
            vertex_byte_length_per_stream.push(stream.buffer.byte_length);

            buffer_top = buffer_offset + stream.buffer.byte_length as u64;
            vk_buffer_usage |= br::BufferUsage::VERTEX_BUFFER;
        }
        let (index_offset_in_buffer, index_byte_length);
        let index_stream = match content.index_stream {
            peridot_mesh::IndexStream::None => {
                index_offset_in_buffer = 0;
                index_byte_length = 0;
                None
            }
            peridot_mesh::IndexStream::Stream {
                index_type,
                ref buffer,
            } => {
                let buffer_offset = peridot_math::round_up_pow2n_u64(
                    buffer_top,
                    buffer.device_alignment_requirement as _,
                );

                buffer_top = buffer_offset + buffer.byte_length as u64;
                vk_buffer_usage |= br::BufferUsage::INDEX_BUFFER;

                index_offset_in_buffer = buffer_offset;
                index_byte_length = buffer.byte_length;
                Some(RuntimeMeshIndexStream {
                    buffer_offset,
                    r#type: index_type,
                    count: content.index_count(),
                })
            }
        };

        // TODO: batch resource creation/uploading
        let buffer = mm
            .allocate_device_local_buffer(
                engine.graphics().device(),
                br::BufferCreateInfo::new(buffer_top, vk_buffer_usage),
            )
            .expect("buffer.create");
        let mut upload_buffer = mm
            .allocate_upload_buffer(
                engine.graphics().device(),
                br::BufferCreateInfo::new(buffer_top, br::BufferUsage::TRANSFER_SRC),
            )
            .expect("upload_buffer.create");
        upload_buffer
            .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| {
                for (n, v) in vertex_streams.iter().enumerate() {
                    content
                        .read_vertex_buffer_into(n, unsafe {
                            core::slice::from_raw_parts_mut(
                                p.ptr().byte_add(v.buffer_offset as _).cast().as_ptr(),
                                content.vertex_streams[n].0.buffer.byte_length as _,
                            )
                        })
                        .expect("vertex_buffer.read");
                }

                if index_stream.is_some() {
                    content
                        .read_index_buffer_into(unsafe {
                            core::slice::from_raw_parts_mut(
                                p.ptr()
                                    .byte_add(index_offset_in_buffer as _)
                                    .cast()
                                    .as_ptr(),
                                index_byte_length as _,
                            )
                        })
                        .expect("index_buffer.read");
                }
            })
            .expect("upload_buffer.write");

        let runtime_mesh = RuntimeMesh {
            gfx_resource: buffer,
            topology: content.header.primitive_topology,
            vertex_count: vertex_byte_length_per_stream[0] / vertex_streams[0].buffer_stride,
            vertex_streams,
            index: index_stream,
        };
        drop(content);

        engine
            .submit_commands(|rec| {
                rec.copy_buffer(
                    &upload_buffer,
                    &runtime_mesh.gfx_resource,
                    &[br::BufferCopy::mirror(0, buffer_top)],
                )
                .pipeline_barrier(
                    br::PipelineStageFlags::TRANSFER,
                    br::PipelineStageFlags::VERTEX_INPUT,
                    0,
                    &[br::MemoryBarrier::new(
                        br::AccessFlags::TRANSFER.write,
                        br::AccessFlags::VERTEX_ATTRIBUTE_READ,
                    )],
                    &[],
                    &[],
                )
            })
            .expect("upload.cmd");

        Ok(AssetResource::Mesh(runtime_mesh))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RuntimeShaderMaterialVkDescriptorSlot {
    UniformBuffer { binding: u32, count: u32 },
    CombinedImageSampler { binding: u32, count: u32 },
}

pub struct RuntimeShader {
    pub asset: peridot_shader::asset::AssetVk,
    pub module: br::ShaderModuleObject<peridot::VulkanGfx>,
    pub shader_stages_with_entry_point_name: Box<[(br::ShaderStage, CString)]>,
    pub material_uniform_buffer_range_by_descriptor:
        HashMap<peridot_shader::asset::AssetDescriptorPointer, core::range::Range<br::DeviceSize>>,
    pub material_uniform_buffer_size: br::DeviceSize,
    pub material_vk_descriptor_set_first_index: u32,
    pub material_vk_descriptor_slots_per_set: Vec<Vec<RuntimeShaderMaterialVkDescriptorSlot>>,
    pub descriptor_pool_size_per_set: Box<[RuntimeShaderDescriptorPoolSize]>,
}
impl RuntimeResource for RuntimeShader {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Shader(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::Shader(self)
    }
}
impl RuntimeShader {
    #[inline(always)]
    pub fn pipeline_shader_stages<'m, 's>(
        &'m self,
    ) -> impl Iterator<Item = br::PipelineShaderStage<'m, 's>>
    where
        'm: 's,
    {
        self.shader_stages_with_entry_point_name
            .iter()
            .map(move |&(s, ref e)| self.module.on_stage(s, e))
    }

    #[inline(always)]
    pub fn vertex_input_semantic_to_location(
        &self,
        semantic: &peridot::VertexInputSemantic,
    ) -> Option<u32> {
        self.asset
            .vertex_inputs
            .get(semantic)
            .map(|x| x.location as _)
    }

    pub fn pipeline_color_blend_attachment_state(
        &self,
        attachment_index: u32,
    ) -> br::PipelineColorBlendAttachmentState {
        let default = peridot_shader::config::blending::PartialBlendingConfiguration::default();
        let mut final_content =
            peridot_shader::config::blending::BlendPreset::PremultipliedAlpha.make_content();
        peridot_shader::config::blending::resolve_cascade(
            &mut final_content,
            self.asset
                .blending
                .per_attachment
                .get(&attachment_index)
                .unwrap_or(&default),
            &self.asset.blending.default,
        );

        br::PipelineColorBlendAttachmentState(br::vk::VkPipelineColorBlendAttachmentState {
            blendEnable: if final_content.enabled {
                br::vk::VK_TRUE
            } else {
                br::vk::VK_FALSE
            },
            srcColorBlendFactor: final_content.src_color_factor.into_vk(),
            dstColorBlendFactor: final_content.dst_color_factor.into_vk(),
            colorBlendOp: final_content.color_op.into_vk(),
            srcAlphaBlendFactor: final_content.src_alpha_factor.into_vk(),
            dstAlphaBlendFactor: final_content.dst_alpha_factor.into_vk(),
            alphaBlendOp: final_content.alpha_op.into_vk(),
            colorWriteMask: br::vk::VK_COLOR_COMPONENT_R_BIT
                | br::vk::VK_COLOR_COMPONENT_G_BIT
                | br::vk::VK_COLOR_COMPONENT_B_BIT
                | br::vk::VK_COLOR_COMPONENT_A_BIT,
        })
    }

    #[inline(always)]
    pub fn pipeline_color_blend_state<'d>(
        &self,
        attachment_states: &'d [br::PipelineColorBlendAttachmentState],
    ) -> br::PipelineColorBlendStateCreateInfo<'d> {
        let mut blend_state = br::PipelineColorBlendStateCreateInfo::new(attachment_states);
        if let Some(ref xs) = self.asset.blending.constant {
            blend_state = blend_state.blend_constants(*xs);
        }

        blend_state
    }

    #[inline(always)]
    pub fn uniform_buffer_offset_for_material_property(
        &self,
        name: &str,
    ) -> Option<br::DeviceSize> {
        let prop = self
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == name)?;
        let base_for_descriptor = self
            .material_uniform_buffer_range_by_descriptor
            .get(&prop.descriptor)?
            .start;

        Some(base_for_descriptor + prop.offset as br::DeviceSize)
    }

    #[inline(always)]
    pub fn write_material_texture_property<'r>(
        &self,
        name: &str,
        info: br::DescriptorImageInfo<'r>,
        descriptor_sets: &[br::DescriptorSet],
        sink: &mut Vec<br::DescriptorSetWriteInfo<'r>>,
    ) {
        let p = self
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == name)
            .expect("no material property found");
        sink.push(
            descriptor_sets
                [p.descriptor.set as usize - self.material_vk_descriptor_set_first_index as usize]
                .binding_at(p.descriptor.binding)
                .write(br::DescriptorContents::CombinedImageSampler(vec![info])),
        );
    }

    #[inline(always)]
    pub fn write_material_descriptor_sets<'r>(
        &self,
        material_descriptor_sets: &[br::DescriptorSet],
        material_uniform_buffer: &'r (impl br::VkHandle<Handle = br::vk::VkBuffer> + ?Sized),
        material_uniform_buffer_offset: br::DeviceSize,
        sink: &mut Vec<br::DescriptorSetWriteInfo<'r>>,
    ) {
        for (dp, &range) in self.material_uniform_buffer_range_by_descriptor.iter() {
            sink.push(
                material_descriptor_sets
                    [dp.set as usize - self.material_vk_descriptor_set_first_index as usize]
                    .binding_at(dp.binding)
                    .write(br::DescriptorContents::UniformBuffer(vec![
                        br::DescriptorBufferInfo::new(
                            material_uniform_buffer,
                            range.start + material_uniform_buffer_offset
                                ..range.end + material_uniform_buffer_offset,
                        ),
                    ])),
            )
        }
    }
}

pub struct RuntimeShaderDescriptorPoolSize {
    pub combined_image_sampler: u32,
    pub uniform_buffer: u32,
    pub uniform_buffer_dynamic: u32,
}

impl AssetResourceType for peridot_shader::asset::AssetCore {
    type Error = <peridot_shader::asset::AssetVk as peridot::FromAssetBlob>::Error;
    type RuntimeResourceType = RuntimeShader;

    fn load_core(
        id: &peridot::AssetID,
        _dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        _mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let asset = <peridot_shader::asset::AssetVk as peridot::FromAssetBlob>::from_asset_blob(
            engine.open_raw_asset_by_id(id.clone())?,
        )?;

        for x in asset.material_properties.iter() {
            println!("{x:?}");
        }

        let module = br::ShaderModuleObject::new(
            engine.graphics().device().clone(),
            &br::ShaderModuleCreateInfo::new(&asset.code_binary),
        )
        .expect("shader_module.create");
        let shader_stages_with_entry_point_name = core::iter::once((
            br::ShaderStage::Vertex,
            CString::new(asset.vertex_entry_point_name.as_str()).expect("nul in entry point name"),
        ))
        .chain(asset.fragment_entry_point_name.as_deref().map(|x| {
            (
                br::ShaderStage::Fragment,
                CString::new(x).expect("nul in entry point name"),
            )
        }))
        .collect::<Box<[_]>>();

        let mut material_uniform_buffer_top = 0;
        let mut material_uniform_buffer_base = 0;
        let mut material_uniform_buffer_range_by_descriptor = HashMap::<
            peridot_shader::asset::AssetDescriptorPointer,
            core::range::Range<br::DeviceSize>,
        >::new();
        let mut material_properties_sorted = asset
            .material_properties
            .iter()
            .filter(|p| p.r#type != peridot_shader::asset::AssetInputVariableType::Texture2D)
            .collect::<Vec<_>>();
        material_properties_sorted.sort_by(|a, b| {
            a.descriptor
                .cmp(&b.descriptor)
                .then(a.offset.cmp(&b.offset))
        });
        let mut current_descriptor = None;
        for p in material_properties_sorted {
            let element_base = material_uniform_buffer_base + p.offset;
            material_uniform_buffer_top = element_base + p.size;
            if current_descriptor.is_none_or(|d| p.descriptor != d) {
                // descriptor changed
                if let Some(d) = current_descriptor {
                    material_uniform_buffer_range_by_descriptor
                        .get_mut(&d)
                        .expect("not registered")
                        .end = element_base as _;
                }
                material_uniform_buffer_range_by_descriptor
                    .insert(p.descriptor, (element_base as _..element_base as _).into());
                material_uniform_buffer_base = element_base;
                current_descriptor = Some(p.descriptor);
            }
        }
        if let Some(d) = current_descriptor {
            // last
            material_uniform_buffer_range_by_descriptor
                .get_mut(&d)
                .expect("not registered")
                .end = material_uniform_buffer_top as _;
        }
        println!("material_uniform_top: {material_uniform_buffer_top}");
        println!(
            "material_uniform_buffer_range_by_descriptor: {material_uniform_buffer_range_by_descriptor:?}"
        );

        let max_set_number = asset
            .input_variable_layout
            .keys()
            .map(|k| k.set)
            .max()
            .unwrap_or(0);
        let mut descriptor_set_layouts = Vec::with_capacity((max_set_number + 1) as _);
        let mut descriptor_pool_size_per_set = Vec::with_capacity((max_set_number + 1) as _);
        let mut material_vk_descriptor_slots_per_set = Vec::new();
        let mut material_vk_descriptor_set_first_index = None;
        for set in 0..=max_set_number {
            let mut pool_size = RuntimeShaderDescriptorPoolSize {
                combined_image_sampler: 0,
                uniform_buffer: 0,
                uniform_buffer_dynamic: 0,
            };

            let mut bindings = Vec::new();
            if let Some(pd) = asset.object_parameters_placement
                && set == pd.set
            {
                bindings.push(br::DescriptorType::UniformBufferDynamic.make_binding(pd.binding, 1));
                pool_size.uniform_buffer_dynamic += 1;
            }
            if let Some(pd) = asset.camera_parameters_placement
                && set == pd.set
            {
                bindings.push(br::DescriptorType::UniformBufferDynamic.make_binding(pd.binding, 1));
                pool_size.uniform_buffer_dynamic += 1;
            }
            let mut material_vk_descriptor_slot_emitted =
                if material_vk_descriptor_set_first_index.is_some() {
                    // already seen material property set
                    material_vk_descriptor_slots_per_set.push(Vec::new());
                    true
                } else {
                    false
                };
            bindings.extend(
                asset
                    .input_variable_layout
                    .iter()
                    .filter(|(k, _)| k.set == set)
                    .map(|(k, v)| match *v {
                        peridot_shader::asset::AssetInputVariableLayoutVk::CombinedImageSampler { is_material_property } => {
                            if is_material_property {
                                let sink = if material_vk_descriptor_slot_emitted {
                                    material_vk_descriptor_slots_per_set.last_mut().expect("no last set")
                                } else {
                                    material_vk_descriptor_slot_emitted = true;
                                    material_vk_descriptor_slots_per_set.push_mut(Vec::new())
                                };
                                sink.push(RuntimeShaderMaterialVkDescriptorSlot::CombinedImageSampler { binding: k.binding, count: 1 });
                                material_vk_descriptor_set_first_index.get_or_insert(k.set);
                            }

                            pool_size.combined_image_sampler += 1;
                            br::DescriptorType::CombinedImageSampler.make_binding(k.binding, 1)
                        }
                        peridot_shader::asset::AssetInputVariableLayoutVk::UniformBuffer {
                            is_material_property,
                            ..
                        } => {
                            if is_material_property {
                                let sink = if material_vk_descriptor_slot_emitted {
                                    material_vk_descriptor_slots_per_set.last_mut().expect("no last set")
                                } else {
                                    material_vk_descriptor_slot_emitted = true;
                                    material_vk_descriptor_slots_per_set.push_mut(Vec::new())
                                };
                                sink.push(RuntimeShaderMaterialVkDescriptorSlot::UniformBuffer { binding: k.binding, count: 1 });
                                material_vk_descriptor_set_first_index.get_or_insert(k.set);
                            }

                            pool_size.uniform_buffer += 1;
                            br::DescriptorType::UniformBuffer.make_binding(k.binding, 1)
                        }
                    }),
            );

            // TODO: cache same shape layout
            descriptor_set_layouts.push(
                br::DescriptorSetLayoutObject::new(
                    engine.graphics().device().clone(),
                    &br::DescriptorSetLayoutCreateInfo::new(&bindings),
                )
                .expect("Create DescriptorSetLayout"),
            );
            descriptor_pool_size_per_set.push(pool_size);
        }

        Ok(AssetResource::Shader(RuntimeShader {
            asset,
            module,
            shader_stages_with_entry_point_name,
            material_uniform_buffer_range_by_descriptor,
            material_uniform_buffer_size: material_uniform_buffer_top as _,
            material_vk_descriptor_set_first_index: material_vk_descriptor_set_first_index
                .unwrap_or(0),
            material_vk_descriptor_slots_per_set,
            descriptor_pool_size_per_set: descriptor_pool_size_per_set.into_boxed_slice(),
        }))
    }
}

pub struct RuntimeMaterial {
    pub shader: TypedAssetResourceHandle<RuntimeShader>,
    pub properties: MaterialPropertyBlock<AssetResourceHandle>,
    pub wireframed: bool,
    pub culling: CullingMode,
    pub prim_order: PrimitiveOrder,
}
impl RuntimeResource for RuntimeMaterial {
    #[inline(always)]
    fn extract_ref(packed: &AssetResource) -> Option<&Self> {
        match packed {
            AssetResource::Material(x) => Some(x),
            _ => None,
        }
    }

    #[inline(always)]
    fn into_packed(self) -> AssetResource {
        AssetResource::Material(self)
    }
}
impl RuntimeMaterial {
    pub const fn vk_pipeline_rasterization_state<'a>(
        &'a self,
    ) -> br::PipelineRasterizationStateCreateInfo<'a> {
        br::PipelineRasterizationStateCreateInfo::new(
            if self.wireframed {
                br::PolygonMode::Line
            } else {
                br::PolygonMode::Fill
            },
            self.culling.into_vk(),
            self.prim_order.into_vk(),
        )
    }
}

impl AssetResourceType for MaterialAsset {
    type RuntimeResourceType = RuntimeMaterial;
    type Error = std::io::Error;

    fn load_core(
        id: &peridot::AssetID,
        dep_loader: &mut RuntimeAssetManager,
        engine: &mut peridot::Engine<impl peridot::NativeLinker>,
        mm: &mut peridot_memory_manager::MemoryManager,
    ) -> Result<AssetResource, Self::Error> {
        let content = Self::from_asset_blob(engine.open_raw_asset_by_id(id.clone())?)?;

        let shader = dep_loader
            .load_by_id::<peridot_shader::asset::AssetCore>(&content.shader, engine, mm)
            .expect("dep shader")
            .expect("no dep shader");
        let mut properties = HashMap::with_capacity(content.properties.map.len());
        for (k, v) in content.properties.map {
            let v = match v {
                MaterialPropertySlot::Float(x) => MaterialPropertySlot::Float(x),
                MaterialPropertySlot::Float2(x) => MaterialPropertySlot::Float2(x),
                MaterialPropertySlot::Float3(x) => MaterialPropertySlot::Float3(x),
                MaterialPropertySlot::Float4(x) => MaterialPropertySlot::Float4(x),
                MaterialPropertySlot::Float4x4(x) => MaterialPropertySlot::Float4x4(x),
                MaterialPropertySlot::Texture2D(r) => MaterialPropertySlot::Texture2D(
                    dep_loader
                        .load_by_id::<StdTexture2DAsset>(&r, engine, mm)
                        .expect("dep prop tex2d")
                        .expect("no dep prop tex2d")
                        .into_untyped(),
                ),
                MaterialPropertySlot::Sprite2D(r) => MaterialPropertySlot::Sprite2D(
                    dep_loader
                        .load_by_id::<SpriteAsset>(&r, engine, mm)
                        .expect("dep prop sprite2d")
                        .expect("no dep prop sprite2d")
                        .into_untyped(),
                ),
            };

            properties.insert(k, v);
        }

        Ok(AssetResource::Material(RuntimeMaterial {
            shader,
            properties: MaterialPropertyBlock { map: properties },
            wireframed: content.wireframed,
            culling: content.culling,
            prim_order: content.prim_order,
        }))
    }
}
