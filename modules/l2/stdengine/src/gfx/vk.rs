use std::collections::{BTreeSet, HashMap, HashSet, hash_map};

use bedrock::{
    self as br, DescriptorPoolMut, Device, DeviceMemoryMut, MemoryBound, RenderPass, VkHandle,
};
use peridot::{VulkanGfx, align2};
use peridot_material::MaterialPropertySlot;
use peridot_math::Vector2;
use peridot_memory_manager::MemoryManager;
use peridot_runtime_asset_manager::{
    AssetResourceHandle, RuntimeAssetManager, RuntimeMaterial, RuntimeMesh, RuntimeShader,
    RuntimeShaderMaterialVkDescriptorSlot, RuntimeSprite, RuntimeTexture2D,
    RuntimeTextureSamplerKey, TypedAssetResourceHandle,
};
use peridot_shader::{
    asset::{AssetDescriptorPointer, AssetInputVariableType, AssetMaterialPropertyVk},
    engine_params::{CameraParameters, ObjectParameters},
};

use crate::{CameraOutputSize, Engine, FinalRenderTarget, entity::CameraData};

pub struct GfxDevice {
    pub base: VulkanGfx,
    pub sampler_store: VulkanSamplerCache,
    pub render_pass_store: VulkanGfxRenderPassStore,
    pub framebuffer_store: VulkanGfxFramebufferStorage,
    pub pipeline_layout_store: PipelineLayoutStorage,
    pub pipeline_store: VulkanGfxGraphicsPipelineStore,
    pub engine_params_descriptor_set_layout: br::DescriptorSetLayoutObject<VulkanGfx>,
    pub engine_params_descriptor_pool: br::DescriptorPoolObject<VulkanGfx>,
    pub camera_param_dsl0: br::DescriptorSet,
    pub object_param_dsl0: br::DescriptorSet,
    pub material_descriptor_storage: MaterialDescriptorStorage,
    pub descriptor_update_batcher: DescriptorUpdateBatcher,
    pub object_uniform_buffer: ObjectUniformBufferManager,
    pub camera_param_buffer: GraphicDeviceCameraParameterManager,
    pub staging_scratch_buffer: StagingScratchBuffer,
    pub device_memory_manager: MemoryManager,
}
impl Drop for GfxDevice {
    fn drop(&mut self) {
        unsafe {
            self.material_descriptor_storage.drop(&self.base);
            self.object_uniform_buffer.drop(&self.base);
            self.staging_scratch_buffer.drop(&self.base);
        }
    }
}
impl GfxDevice {
    pub fn new(base: VulkanGfx) -> Self {
        let mut device_memory_manager = MemoryManager::new(&base);
        let engine_params_descriptor_set_layout = br::DescriptorSetLayoutObject::new(
            base.clone(),
            &br::DescriptorSetLayoutCreateInfo::new(&[
                br::DescriptorType::UniformBufferDynamic.make_binding(0, 1)
            ]),
        )
        .expect("engine_parameters.descriptor_set_layout.create");
        let mut engine_params_descriptor_pool = br::DescriptorPoolObject::new(
            base.clone(),
            &br::DescriptorPoolCreateInfo::new(
                2,
                &[br::DescriptorType::UniformBufferDynamic.make_size(2)],
            ),
        )
        .expect("Create DescriptorPool");
        let [camera_params0, object_params0] = engine_params_descriptor_pool
            .alloc_array(&[
                engine_params_descriptor_set_layout.as_transparent_ref(),
                engine_params_descriptor_set_layout.as_transparent_ref(),
            ])
            .expect("Create main Descriptors");

        let object_uniform_buffer = ObjectUniformBufferManager::new(&base);
        let camera_param_buffer =
            GraphicDeviceCameraParameterManager::new(&base, &mut device_memory_manager);

        // TODO: batch this?
        base.update_descriptor_sets(
            &[
                object_params0
                    .binding_at(0)
                    .write(br::DescriptorContents::UniformBufferDynamic(vec![
                        br::DescriptorBufferInfo::new(
                            br::VkHandleRef::from_raw_ref(&object_uniform_buffer.pages[0].buffer),
                            0..size_of::<ObjectParameters>() as _,
                        ),
                    ])),
                camera_params0
                    .binding_at(0)
                    .write(br::DescriptorContents::UniformBufferDynamic(vec![
                        br::DescriptorBufferInfo::new(
                            &camera_param_buffer.pages[0].buffer,
                            0..size_of::<CameraParameters>() as _,
                        ),
                    ])),
            ],
            &[],
        );

        Self {
            sampler_store: VulkanSamplerCache::new(),
            render_pass_store: VulkanGfxRenderPassStore::new(),
            framebuffer_store: VulkanGfxFramebufferStorage::new(),
            pipeline_layout_store: PipelineLayoutStorage::new(),
            pipeline_store: VulkanGfxGraphicsPipelineStore::new(),
            engine_params_descriptor_set_layout,
            engine_params_descriptor_pool,
            camera_param_dsl0: camera_params0,
            object_param_dsl0: object_params0,
            material_descriptor_storage: MaterialDescriptorStorage::new(),
            descriptor_update_batcher: DescriptorUpdateBatcher::new(),
            object_uniform_buffer,
            camera_param_buffer,
            staging_scratch_buffer: StagingScratchBuffer::new(&base),
            device_memory_manager,
            base,
        }
    }

    pub(crate) unsafe fn wait(&mut self) {
        unsafe {
            self.base.wait().expect("gfx_device.wait");
        }
    }
}

pub struct MaterialPropertyBlock {
    source_mat: TypedAssetResourceHandle<RuntimeMaterial>,
    source_shader: TypedAssetResourceHandle<RuntimeShader>,
    pub descriptor_sets: Vec<br::DescriptorSet>,
    pub uniform_buffer: peridot_memory_manager::Buffer,
    pub property_overrides: HashMap<String, MaterialPropertySlot<AssetResourceHandle>>,
    pub dirty_uniform_property_staging_offset: HashMap<String, (usize, br::DeviceSize, usize)>,
    pub dirty_tex2d_property_write_batch_offset: HashMap<String, (usize, u32, u32)>,
}
impl MaterialPropertyBlock {
    fn convert_property_name_mat_to_shader(mat_prop_name: &str) -> String {
        let mut shader_prop_name = String::with_capacity(mat_prop_name.len());
        let mut uppercase_next = false;
        for c in mat_prop_name.chars() {
            if c == '-' {
                uppercase_next = true;
                continue;
            }

            shader_prop_name.push(if core::mem::replace(&mut uppercase_next, false) {
                c.to_ascii_uppercase()
            } else {
                c
            });
        }

        shader_prop_name
    }

    pub fn new(
        e: &mut Engine,
        source_mat: TypedAssetResourceHandle<RuntimeMaterial>,
        initial_overrides: HashMap<String, MaterialPropertySlot<AssetResourceHandle>>,
    ) -> Self {
        Self::new_internal(
            source_mat,
            initial_overrides,
            &e.runtime_asset_manager,
            &mut e.gfx,
        )
    }

    pub(crate) fn new_internal(
        source_mat: TypedAssetResourceHandle<RuntimeMaterial>,
        initial_overrides: HashMap<String, MaterialPropertySlot<AssetResourceHandle>>,
        runtime_asset_manager: &RuntimeAssetManager,
        gfx: &mut GfxDevice,
    ) -> Self {
        let source_mat_handle = source_mat;
        let source_mat = runtime_asset_manager
            .get_typed(&source_mat)
            .expect("invalid mat ref");
        let source_shader = runtime_asset_manager
            .get_typed(&source_mat.shader)
            .expect("invalid shader ref");

        let descriptor_sets = source_shader
            .material_vk_descriptor_slots_per_set
            .iter()
            .map(|bindings| {
                let dest_storage = gfx
                    .material_descriptor_storage
                    .query_pool(bindings.clone(), &gfx.base);
                dest_storage.alloc(&gfx.base)
            })
            .collect::<Vec<_>>();
        let uniform_buffer = gfx
            .device_memory_manager
            .allocate_device_local_buffer(
                &gfx.base,
                br::BufferCreateInfo::new(
                    source_shader.material_uniform_buffer_size,
                    br::BufferUsage::UNIFORM_BUFFER | br::BufferUsage::TRANSFER_DEST,
                ),
            )
            .expect("material_property_block.uniform_buffer.alloc");

        // TODO: batch ops
        let mut descriptor_writes = Vec::new();
        source_shader.write_material_descriptor_sets(
            &descriptor_sets,
            &uniform_buffer,
            0,
            &mut descriptor_writes,
        );
        gfx.base.update_descriptor_sets(&descriptor_writes, &[]);

        // dirty all properties
        let target_keys = initial_overrides
            .keys()
            .chain(source_mat.properties.map.keys())
            .collect::<HashSet<_>>();
        let mut dirty_uniform_property_staging_offset = HashMap::new();
        let mut dirty_tex2d_property_write_batch_offset = HashMap::new();
        for mat_prop_name in target_keys {
            let shader_prop_name = Self::convert_property_name_mat_to_shader(mat_prop_name);

            match *initial_overrides
                .get(mat_prop_name)
                .unwrap_or_else(|| &source_mat.properties.map[mat_prop_name])
            {
                MaterialPropertySlot::Float(v) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {
                        continue;
                    }
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Float,
                        ref descriptor,
                        offset,
                        ..
                    }) => {
                        dirty_uniform_property_staging_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [descriptor]
                                    .start
                                    + offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Float2(v) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {
                        continue;
                    }
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Float2,
                        ref descriptor,
                        offset,
                        ..
                    }) => {
                        dirty_uniform_property_staging_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [descriptor]
                                    .start
                                    + offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Float3(v) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {
                        continue;
                    }
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Float3,
                        ref descriptor,
                        offset,
                        ..
                    }) => {
                        dirty_uniform_property_staging_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [descriptor]
                                    .start
                                    + offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Float4(v) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {
                        continue;
                    }
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Float4,
                        ref descriptor,
                        offset,
                        ..
                    }) => {
                        dirty_uniform_property_staging_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [descriptor]
                                    .start
                                    + offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Float4x4(ref v) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {
                        continue;
                    }
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Float4x4,
                        ref descriptor,
                        offset,
                        ..
                    }) => {
                        let size = size_of_val(v);
                        dirty_uniform_property_staging_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.staging_scratch_buffer.push_data(v.clone()),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [descriptor]
                                    .start
                                    + offset as br::DeviceSize,
                                size,
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Texture2D(_) => match source_shader
                    .asset
                    .material_properties
                    .iter()
                    .find(|x| x.name == shader_prop_name)
                {
                    None => {}
                    Some(&AssetMaterialPropertyVk {
                        r#type: AssetInputVariableType::Texture2D,
                        ref descriptor,
                        ..
                    }) => {
                        dirty_tex2d_property_write_batch_offset.insert(
                            mat_prop_name.clone(),
                            (
                                gfx.descriptor_update_batcher.queue_write(),
                                descriptor.set
                                    - source_shader.material_vk_descriptor_set_first_index,
                                descriptor.binding,
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = mat_prop_name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                MaterialPropertySlot::Sprite2D(r) => {
                    // texture, uvstの2つを指定する
                    let sprite_ref = runtime_asset_manager
                        .get_of::<RuntimeSprite>(&r)
                        .expect("invalid sprite ref");
                    let uvst = sprite_ref.uvst(
                        runtime_asset_manager
                            .get_typed(&sprite_ref.dep_atlas)
                            .expect("invalid sprite atlas ref"),
                    );

                    let texture_prop_name = format!("{shader_prop_name}.texture");
                    let uvst_prop_name = format!("{shader_prop_name}.uvst");

                    match source_shader
                        .asset
                        .material_properties
                        .iter()
                        .find(|x| x.name == texture_prop_name)
                    {
                        None => {
                            tracing::warn!(shader_prop_name = ?texture_prop_name, "shader property not found");
                        }
                        Some(&AssetMaterialPropertyVk {
                            r#type: AssetInputVariableType::Texture2D,
                            ref descriptor,
                            ..
                        }) => {
                            dirty_tex2d_property_write_batch_offset.insert(
                                mat_prop_name.clone(),
                                (
                                    gfx.descriptor_update_batcher.queue_write(),
                                    descriptor.set
                                        - source_shader.material_vk_descriptor_set_first_index,
                                    descriptor.binding,
                                ),
                            );
                        }
                        _ => {
                            tracing::error!(
                                name = mat_prop_name,
                                subprop = "texture",
                                "incompatible material property slot with shader"
                            );
                        }
                    }
                    match source_shader
                        .asset
                        .material_properties
                        .iter()
                        .find(|x| x.name == uvst_prop_name)
                    {
                        None => {
                            tracing::warn!(shader_prop_name = ?uvst_prop_name, "shader property not found");
                        }
                        Some(&AssetMaterialPropertyVk {
                            r#type: AssetInputVariableType::Float4,
                            ref descriptor,
                            offset,
                            ..
                        }) => {
                            let size = size_of_val(&uvst);
                            dirty_uniform_property_staging_offset.insert(
                                mat_prop_name.clone(),
                                (
                                    gfx.staging_scratch_buffer.push_data(uvst),
                                    source_shader.material_uniform_buffer_range_by_descriptor
                                        [descriptor]
                                        .start
                                        + offset as br::DeviceSize,
                                    size,
                                ),
                            );
                        }
                        _ => {
                            tracing::error!(
                                name = mat_prop_name,
                                subprop = "uvst",
                                "incompatible material property slot with shader"
                            );
                        }
                    }
                }
            }
        }

        Self {
            source_mat: source_mat_handle,
            source_shader: source_mat.shader,
            descriptor_sets,
            uniform_buffer,
            property_overrides: initial_overrides,
            dirty_uniform_property_staging_offset,
            dirty_tex2d_property_write_batch_offset,
        }
    }

    pub fn store_actual_descriptor_updates<'d>(
        &'d self,
        write_set: &mut [core::mem::MaybeUninit<br::DescriptorSetWriteInfo<'d>>],
        asset_mgr: &'d RuntimeAssetManager,
        gfx: &mut crate::gfx::vk::GfxDevice,
    ) {
        let source_mat = asset_mgr
            .get_typed(&self.source_mat)
            .expect("invalid mat ref");

        for (n, &(o, set, binding)) in self.dirty_tex2d_property_write_batch_offset.iter() {
            match self
                .property_overrides
                .get(n)
                .unwrap_or_else(|| &source_mat.properties.map[n])
            {
                peridot_material::MaterialPropertySlot::Texture2D(r) => {
                    let res = asset_mgr
                        .get_of::<RuntimeTexture2D>(r)
                        .expect("invalid tex ref");

                    write_set[o].write(
                        self.descriptor_sets[set as usize]
                            .binding_at(binding)
                            .write(br::DescriptorContents::CombinedImageSampler(vec![
                                br::DescriptorImageInfo::new(
                                    &res.gfx_resource,
                                    br::ImageLayout::ShaderReadOnlyOpt,
                                )
                                .with_unbounded_sampler(
                                    gfx.sampler_store
                                        .query(res.sampler_key.clone(), &gfx.base)
                                        .native_ptr(),
                                ),
                            ])),
                    );
                }
                peridot_material::MaterialPropertySlot::Sprite2D(r) => {
                    let res = asset_mgr
                        .get_of::<RuntimeSprite>(r)
                        .expect("invalid sprite ref");
                    let res_tex = asset_mgr
                        .get_typed(&res.dep_atlas)
                        .expect("invalid sprite atlas ref");

                    write_set[o].write(
                        self.descriptor_sets[set as usize]
                            .binding_at(binding)
                            .write(br::DescriptorContents::CombinedImageSampler(vec![
                                br::DescriptorImageInfo::new(
                                    &res_tex.gfx_resource,
                                    br::ImageLayout::ShaderReadOnlyOpt,
                                )
                                .with_unbounded_sampler(
                                    gfx.sampler_store
                                        .query(res_tex.sampler_key.clone(), &gfx.base)
                                        .native_ptr(),
                                ),
                            ])),
                    );
                }
                _ => {
                    tracing::error!(name = n, "incompatible material property slot with shader");
                }
            }
        }
    }

    fn schedule_uniform_prop_update<T>(
        &mut self,
        name: String,
        v: T,
        gfx: &mut GfxDevice,
        shader: &RuntimeShader,
        descriptor: &AssetDescriptorPointer,
        offset: br::DeviceSize,
    ) {
        match self.dirty_uniform_property_staging_offset.entry(name) {
            hash_map::Entry::Vacant(e) => {
                // new update
                let size = size_of_val(&v);
                let src_offset = gfx.staging_scratch_buffer.push_data(v);
                let dst_offset =
                    shader.material_uniform_buffer_range_by_descriptor[descriptor].start + offset;

                e.insert((src_offset, dst_offset, size));
            }
            hash_map::Entry::Occupied(e) => {
                // overwrite existing
                let src_offset = e.get().0;

                unsafe {
                    gfx.staging_scratch_buffer.write_data(src_offset, v);
                }
            }
        }
    }

    fn schedule_descriptor_prop_update(
        &mut self,
        name: String,
        gfx: &mut GfxDevice,
        shader: &RuntimeShader,
        descriptor: &AssetDescriptorPointer,
    ) {
        self.dirty_tex2d_property_write_batch_offset
            .entry(name)
            .or_insert_with(|| {
                (
                    gfx.descriptor_update_batcher.queue_write(),
                    descriptor.set - shader.material_vk_descriptor_set_first_index,
                    descriptor.binding,
                )
            });
    }

    pub(crate) fn set_float_internal(
        &mut self,
        name: String,
        v: f32,
        gfx: &mut GfxDevice,
        runtime_asset_manager: &RuntimeAssetManager,
    ) {
        self.property_overrides
            .insert(name.clone(), MaterialPropertySlot::Float(v));

        let source_shader = runtime_asset_manager
            .get_typed(&self.source_shader)
            .expect("invalid shader ref");
        let shader_prop_name = Self::convert_property_name_mat_to_shader(&name);

        match source_shader
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == shader_prop_name)
        {
            None => {
                tracing::warn!(shader_prop_name, "shader property not found");
            }
            Some(&AssetMaterialPropertyVk {
                r#type: AssetInputVariableType::Float,
                ref descriptor,
                offset,
                ..
            }) => {
                self.schedule_uniform_prop_update(
                    name.clone(),
                    v,
                    gfx,
                    source_shader,
                    descriptor,
                    offset as _,
                );
            }
            _ => {
                tracing::error!(name, "incompatible material property slot with shader");
            }
        }
    }

    pub(crate) fn set_float2_internal(
        &mut self,
        name: String,
        v: Vector2<f32>,
        gfx: &mut GfxDevice,
        runtime_asset_manager: &RuntimeAssetManager,
    ) {
        self.property_overrides
            .insert(name.clone(), MaterialPropertySlot::Float2(v));

        let source_shader = runtime_asset_manager
            .get_typed(&self.source_shader)
            .expect("invalid shader ref");
        let shader_prop_name = Self::convert_property_name_mat_to_shader(&name);

        match source_shader
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == shader_prop_name)
        {
            None => {
                tracing::warn!(shader_prop_name, "shader property not found");
            }
            Some(&AssetMaterialPropertyVk {
                r#type: AssetInputVariableType::Float2,
                ref descriptor,
                offset,
                ..
            }) => {
                self.schedule_uniform_prop_update(
                    name.clone(),
                    v,
                    gfx,
                    source_shader,
                    descriptor,
                    offset as _,
                );
            }
            _ => {
                tracing::error!(name, "incompatible material property slot with shader");
            }
        }
    }

    pub(crate) fn set_sprite2d_internal(
        &mut self,
        name: String,
        r: TypedAssetResourceHandle<RuntimeSprite>,
        gfx: &mut GfxDevice,
        runtime_asset_manager: &RuntimeAssetManager,
    ) {
        self.property_overrides.insert(
            name.clone(),
            MaterialPropertySlot::Sprite2D(r.into_untyped()),
        );

        // texture, uvstの2つを指定する
        let source_shader = runtime_asset_manager
            .get_typed(&self.source_shader)
            .expect("invalid shader ref");
        let sprite_ref = runtime_asset_manager
            .get_typed(&r)
            .expect("invalid sprite ref");
        let uvst = sprite_ref.uvst(
            runtime_asset_manager
                .get_typed(&sprite_ref.dep_atlas)
                .expect("invalid sprite atlas ref"),
        );

        let shader_prop_name = Self::convert_property_name_mat_to_shader(&name);
        let texture_prop_name = format!("{shader_prop_name}.texture");
        let uvst_prop_name = format!("{shader_prop_name}.uvst");

        match source_shader
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == texture_prop_name)
        {
            None => {
                tracing::warn!(shader_prop_name = ?texture_prop_name, "shader property not found");
            }
            Some(&AssetMaterialPropertyVk {
                r#type: AssetInputVariableType::Texture2D,
                ref descriptor,
                ..
            }) => {
                self.schedule_descriptor_prop_update(name.clone(), gfx, source_shader, descriptor);
            }
            _ => {
                tracing::error!(
                    name,
                    subprop = "texture",
                    "incompatible material property slot with shader"
                );
            }
        }
        match source_shader
            .asset
            .material_properties
            .iter()
            .find(|x| x.name == uvst_prop_name)
        {
            None => {
                tracing::warn!(shader_prop_name = ?uvst_prop_name, "shader property not found");
            }
            Some(&AssetMaterialPropertyVk {
                r#type: AssetInputVariableType::Float4,
                ref descriptor,
                offset,
                ..
            }) => {
                self.schedule_uniform_prop_update(
                    name.clone(),
                    uvst,
                    gfx,
                    source_shader,
                    descriptor,
                    offset as _,
                );
            }
            _ => {
                tracing::error!(
                    name,
                    subprop = "uvst",
                    "incompatible material property slot with shader"
                );
            }
        }
    }
}

#[derive(PartialEq, Eq, Hash)]
pub struct VulkanGfxRenderPassAttachmentDescription {
    pub format: br::Format,
    pub layout: br::LayoutTransition,
    pub load_op: br::LoadOp,
    pub store_op: br::StoreOp,
    pub stencil_load_op: br::LoadOp,
    pub stencil_store_op: br::StoreOp,
}

#[derive(PartialEq, Eq, Hash, Default)]
pub struct VulkanGfxRenderPassSubpassDescription {
    pub input_attachments: Vec<br::AttachmentReference>,
    pub color_attachments: Vec<br::AttachmentReference>,
    pub depth_stencil_attachment: Option<br::AttachmentReference>,
    pub preserve_attachment_indices: Vec<u32>,
}

#[derive(PartialEq, Eq, Hash)]
pub struct VulkanGfxRenderPassSubpassDependency {
    pub src_pass: Option<u32>,
    pub dst_pass: Option<u32>,
    pub src_access_mask: u32,
    pub dst_access_mask: u32,
    pub src_pipeline_stage_mask: br::PipelineStageFlags,
    pub dst_pipeline_stage_mask: br::PipelineStageFlags,
}

#[derive(PartialEq, Eq, Hash)]
pub struct VulkanGfxRenderPassShape {
    pub attachment_descriptions: Vec<VulkanGfxRenderPassAttachmentDescription>,
    pub subpass_descriptions: Vec<VulkanGfxRenderPassSubpassDescription>,
    pub subpass_dependencies: Vec<VulkanGfxRenderPassSubpassDependency>,
}

pub struct PeridotVulkanGfxNativeRenderPass {
    object: br::RenderPassObject<peridot::VulkanGfx>,
    rt_count_per_subpass: Vec<u32>,
}
impl br::VkHandle for PeridotVulkanGfxNativeRenderPass {
    type Handle = br::vk::VkRenderPass;

    #[inline(always)]
    fn native_ptr(&self) -> Self::Handle {
        self.object.native_ptr()
    }
}
impl br::DeviceChildHandle for PeridotVulkanGfxNativeRenderPass {
    #[inline(always)]
    fn device_handle(&self) -> bedrock::vk::VkDevice {
        self.object.device_handle()
    }
}
impl br::RenderPass for PeridotVulkanGfxNativeRenderPass {}

pub struct VulkanGfxRenderPassStore {
    render_pass_by_shape: HashMap<VulkanGfxRenderPassShape, PeridotVulkanGfxNativeRenderPass>,
}
impl VulkanGfxRenderPassStore {
    pub fn new() -> Self {
        Self {
            render_pass_by_shape: HashMap::new(),
        }
    }

    pub fn query(
        &mut self,
        shape: VulkanGfxRenderPassShape,
        gfx: &VulkanGfx,
    ) -> &PeridotVulkanGfxNativeRenderPass {
        self.render_pass_by_shape
            .entry(shape)
            .or_insert_with_key(|shape| {
                let object = br::RenderPassObject::new(
                    gfx.clone(),
                    &br::RenderPassCreateInfo::new(
                        &shape
                            .attachment_descriptions
                            .iter()
                            .map(|x| {
                                br::AttachmentDescription(br::vk::VkAttachmentDescription {
                                    format: x.format,
                                    initialLayout: x.layout.from as _,
                                    finalLayout: x.layout.to as _,
                                    loadOp: x.load_op as _,
                                    storeOp: x.store_op as _,
                                    stencilLoadOp: x.stencil_load_op as _,
                                    stencilStoreOp: x.stencil_store_op as _,
                                    samples: 1,
                                    flags: 0,
                                })
                            })
                            .collect::<Vec<_>>(),
                        &shape
                            .subpass_descriptions
                            .iter()
                            .map(|x| unsafe {
                                br::SubpassDescription::from_raw(br::vk::VkSubpassDescription {
                                    inputAttachmentCount: x.input_attachments.len() as _,
                                    pInputAttachments: x.input_attachments.as_ptr().cast(),
                                    colorAttachmentCount: x.color_attachments.len() as _,
                                    pColorAttachments: x.color_attachments.as_ptr().cast(),
                                    pResolveAttachments: core::ptr::null(),
                                    pDepthStencilAttachment: x
                                        .depth_stencil_attachment
                                        .as_ref()
                                        .map_or(core::ptr::null(), core::ptr::from_ref)
                                        .cast(),
                                    preserveAttachmentCount: x.preserve_attachment_indices.len()
                                        as _,
                                    pPreserveAttachments: x.preserve_attachment_indices.as_ptr(),
                                    pipelineBindPoint: br::PipelineBindPoint::Graphics as _,
                                    flags: 0,
                                })
                            })
                            .collect::<Vec<_>>(),
                        &shape
                            .subpass_dependencies
                            .iter()
                            .map(|x| br::vk::VkSubpassDependency {
                                srcSubpass: x.src_pass.unwrap_or(br::vk::VK_SUBPASS_EXTERNAL),
                                dstSubpass: x.dst_pass.unwrap_or(br::vk::VK_SUBPASS_EXTERNAL),
                                srcAccessMask: x.src_access_mask,
                                dstAccessMask: x.dst_access_mask,
                                srcStageMask: x.src_pipeline_stage_mask.bits(),
                                dstStageMask: x.dst_pipeline_stage_mask.bits(),
                                dependencyFlags: 0,
                            })
                            .collect::<Vec<_>>(),
                    ),
                )
                .expect("render_pass.create");

                PeridotVulkanGfxNativeRenderPass {
                    object,
                    rt_count_per_subpass: shape
                        .subpass_descriptions
                        .iter()
                        .map(|x| x.color_attachments.len() as _)
                        .collect(),
                }
            })
    }
}

#[derive(PartialEq, Eq, Hash)]
pub struct VulkanGfxFramebufferKey {
    render_pass: br::vk::VkRenderPass,
    images: Vec<br::vk::VkImageView>,
}

pub struct PeridotVulkanGfxFramebuffer {
    gfx: peridot::VulkanGfx,
    handle: br::vk::VkFramebuffer,
}
impl Drop for PeridotVulkanGfxFramebuffer {
    fn drop(&mut self) {
        drop(unsafe { br::FramebufferObject::manage(self.handle, &self.gfx) });
    }
}
impl br::VkHandle for PeridotVulkanGfxFramebuffer {
    type Handle = br::vk::VkFramebuffer;

    #[inline(always)]
    fn native_ptr(&self) -> Self::Handle {
        self.handle
    }
}
impl br::Framebuffer for PeridotVulkanGfxFramebuffer {}

pub struct VulkanGfxFramebufferStorage {
    objects: HashMap<VulkanGfxFramebufferKey, PeridotVulkanGfxFramebuffer>,
}
impl VulkanGfxFramebufferStorage {
    pub fn new() -> Self {
        Self {
            objects: HashMap::new(),
        }
    }

    pub fn query(
        &mut self,
        render_pass: &PeridotVulkanGfxNativeRenderPass,
        images: Vec<impl br::VkHandle<Handle = br::vk::VkImageView>>,
        width: u32,
        height: u32,
        gfx: &peridot::VulkanGfx,
    ) -> &PeridotVulkanGfxFramebuffer {
        self.objects
            .entry(VulkanGfxFramebufferKey {
                render_pass: render_pass.native_ptr(),
                images: images.into_iter().map(|x| x.native_ptr()).collect(),
            })
            .or_insert_with_key(|k| {
                let (h, d) = br::FramebufferObject::new(
                    gfx.clone(),
                    &br::FramebufferCreateInfo::new(
                        br::VkHandleRef::from_raw_ref(&k.render_pass),
                        &k.images
                            .iter()
                            .map(|&x| unsafe { br::VkHandleRef::dangling(x) })
                            .collect::<Vec<_>>(),
                        width,
                        height,
                    ),
                )
                .expect("framebuffer.create")
                .unmanage();

                PeridotVulkanGfxFramebuffer { handle: h, gfx: d }
            })
    }

    pub fn discard_for_image_view(
        &mut self,
        image: &(impl br::VkHandle<Handle = br::vk::VkImageView> + ?Sized),
    ) {
        let target = image.native_ptr();
        self.objects.retain(|k, _| !k.images.contains(&target));
    }
}

pub struct PipelineLayoutStorage {
    pub pipeline_layout_for_shader:
        HashMap<TypedAssetResourceHandle<RuntimeShader>, br::PipelineLayoutObject<VulkanGfx>>,
}
impl PipelineLayoutStorage {
    pub fn new() -> Self {
        Self {
            pipeline_layout_for_shader: HashMap::new(),
        }
    }

    pub fn query(
        &mut self,
        shader: TypedAssetResourceHandle<RuntimeShader>,
        gfx: &VulkanGfx,
        engine_parameters_descriptor_set_layout: &(
             impl br::VkHandle<Handle = br::vk::VkDescriptorSetLayout> + ?Sized
         ),
        asset_mgr: &RuntimeAssetManager,
        material_descriptor_storage: &mut MaterialDescriptorStorage,
    ) -> &br::PipelineLayoutObject<peridot::VulkanGfx> {
        self.pipeline_layout_for_shader
            .entry(shader)
            .or_insert_with_key(|shader| {
                // TODO: maybe needs cache for same-shape layout

                br::PipelineLayoutObject::new(
                    gfx.clone(),
                    &br::PipelineLayoutCreateInfo::new(
                        &[
                            engine_parameters_descriptor_set_layout.as_transparent_ref(),
                            engine_parameters_descriptor_set_layout.as_transparent_ref(),
                        ]
                        .into_iter()
                        .chain(
                            asset_mgr
                                .get_typed(shader)
                                .expect("invalid ref")
                                .material_vk_descriptor_slots_per_set
                                .iter()
                                .map(|bindings| unsafe {
                                    br::VkHandleRef::dangling(
                                        material_descriptor_storage
                                            .query_pool(bindings.clone(), gfx)
                                            .set_layout,
                                    )
                                }),
                        )
                        .collect::<Vec<_>>(),
                        &[],
                    ),
                )
                .expect("Create PipelineLayout")
            })
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineMeshData {
    primitive_topology: br::PrimitiveTopology,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineShaderMeshData {
    vertex_bindings: Vec<br::VertexInputBindingDescription>,
    vertex_attributes: Vec<br::VertexInputAttributeDescription>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineMaterialData {
    pub culling: br::CullModeFlags,
    pub front_face: br::FrontFace,
    pub polygon: br::PolygonMode,
}

pub struct VulkanGfxCachedGraphicsPipelineData {
    object: br::PipelineObject<peridot::VulkanGfx>,
    bound_rt_size: br::Extent2D,
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineMeshDataIdentifier(usize);

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineShaderMeshDataIdentifier(usize);

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct VulkanGfxPipelineMaterialDataIdentifier(usize);

#[derive(PartialEq, Eq, Hash)]
pub struct VulkanGfxGraphicsPipelineIdentifier {
    shader: TypedAssetResourceHandle<RuntimeShader>,
    mesh: VulkanGfxPipelineMeshDataIdentifier,
    shader_mesh: VulkanGfxPipelineShaderMeshDataIdentifier,
    material: VulkanGfxPipelineMaterialDataIdentifier,
    render_pass_handle: br::vk::VkRenderPass,
    subpass_index: u32,
}

pub struct VulkanGfxGraphicsPipelineStore {
    objects: HashMap<VulkanGfxGraphicsPipelineIdentifier, VulkanGfxCachedGraphicsPipelineData>,
    assigned_mesh_data_identifier:
        HashMap<TypedAssetResourceHandle<RuntimeMesh>, VulkanGfxPipelineMeshDataIdentifier>,
    mesh_data_identifier: HashMap<VulkanGfxPipelineMeshData, VulkanGfxPipelineMeshDataIdentifier>,
    mesh_data_last_identifier: usize,
    assigned_shader_mesh_data_identifier: HashMap<
        (
            TypedAssetResourceHandle<RuntimeMesh>,
            TypedAssetResourceHandle<RuntimeShader>,
        ),
        VulkanGfxPipelineShaderMeshDataIdentifier,
    >,
    shader_mesh_data_identifier:
        HashMap<VulkanGfxPipelineShaderMeshData, VulkanGfxPipelineShaderMeshDataIdentifier>,
    shader_mesh_data_last_identifier: usize,
    assigned_material_data_identifier:
        HashMap<TypedAssetResourceHandle<RuntimeMaterial>, VulkanGfxPipelineMaterialDataIdentifier>,
    material_data_identifier:
        HashMap<VulkanGfxPipelineMaterialData, VulkanGfxPipelineMaterialDataIdentifier>,
    material_data_last_identifier: usize,
}
impl VulkanGfxGraphicsPipelineStore {
    pub fn new() -> Self {
        Self {
            objects: HashMap::new(),
            assigned_mesh_data_identifier: HashMap::new(),
            mesh_data_identifier: HashMap::new(),
            mesh_data_last_identifier: 0,
            assigned_shader_mesh_data_identifier: HashMap::new(),
            shader_mesh_data_identifier: HashMap::new(),
            shader_mesh_data_last_identifier: 0,
            assigned_material_data_identifier: HashMap::new(),
            material_data_identifier: HashMap::new(),
            material_data_last_identifier: 0,
        }
    }

    pub fn query(
        &mut self,
        material: TypedAssetResourceHandle<RuntimeMaterial>,
        mesh: TypedAssetResourceHandle<RuntimeMesh>,
        camera: &CameraData,
        pass: br::SubpassRef<PeridotVulkanGfxNativeRenderPass>,
        gfx: &VulkanGfx,
        asset_mgr: &RuntimeAssetManager,
        engine_parameters_descriptor_set_layout: &(
             impl br::VkHandle<Handle = br::vk::VkDescriptorSetLayout> + ?Sized
         ),
        material_descriptor_storage: &mut MaterialDescriptorStorage,
        shader_pipeline_layout_storage: &mut PipelineLayoutStorage,
        final_rt: &FinalRenderTarget,
    ) -> &br::PipelineObject<VulkanGfx> {
        let shader = asset_mgr
            .get_typed(&material)
            .expect("invalid material ref")
            .shader;

        let mesh_data_identifier = *self
            .assigned_mesh_data_identifier
            .entry(mesh)
            .or_insert_with(|| {
                let data = VulkanGfxPipelineMeshData {
                    primitive_topology: asset_mgr
                        .get_typed(&mesh)
                        .expect("invalid mesh ref")
                        .topology
                        .into_vk(),
                };

                *self.mesh_data_identifier.entry(data).or_insert_with(|| {
                    self.mesh_data_last_identifier += 1;
                    VulkanGfxPipelineMeshDataIdentifier(self.mesh_data_last_identifier - 1)
                })
            });
        let shader_mesh_data_identifier = *self
            .assigned_shader_mesh_data_identifier
            .entry((mesh, shader))
            .or_insert_with(|| {
                let ba = asset_mgr
                    .get_typed(&mesh)
                    .expect("invaild mesh ref")
                    .vk_pipeline_vertex_input_state(
                        asset_mgr.get_typed(&shader).expect("invalid shader ref"),
                    );
                let data = VulkanGfxPipelineShaderMeshData {
                    vertex_bindings: ba.bindings,
                    vertex_attributes: ba.attributes,
                };

                *self
                    .shader_mesh_data_identifier
                    .entry(data)
                    .or_insert_with(|| {
                        self.shader_mesh_data_last_identifier += 1;
                        VulkanGfxPipelineShaderMeshDataIdentifier(
                            self.shader_mesh_data_last_identifier - 1,
                        )
                    })
            });
        let material_data_identifier = *self
            .assigned_material_data_identifier
            .entry(material)
            .or_insert_with(|| {
                let material = asset_mgr
                    .get_typed(&material)
                    .expect("invalid material ref");
                let data = VulkanGfxPipelineMaterialData {
                    culling: material.culling.into_vk(),
                    polygon: if material.wireframed {
                        br::PolygonMode::Line
                    } else {
                        br::PolygonMode::Fill
                    },
                    front_face: material.prim_order.into_vk(),
                };

                *self
                    .material_data_identifier
                    .entry(data)
                    .or_insert_with(|| {
                        self.material_data_last_identifier += 1;
                        VulkanGfxPipelineMaterialDataIdentifier(
                            self.material_data_last_identifier - 1,
                        )
                    })
            });
        let output_size = match camera.output_size {
            CameraOutputSize::FinalRenderTarget => final_rt.size(),
            CameraOutputSize::Custom(x) => x,
        };

        match self.objects.entry(VulkanGfxGraphicsPipelineIdentifier {
            shader,
            mesh: mesh_data_identifier,
            shader_mesh: shader_mesh_data_identifier,
            material: material_data_identifier,
            render_pass_handle: pass.0.object.native_ptr(),
            subpass_index: pass.1,
        }) {
            hash_map::Entry::Occupied(e) => {
                let sink = e.into_mut();
                if sink.bound_rt_size.width == output_size.0
                    && sink.bound_rt_size.height == output_size.1
                {
                    // same size
                    return &sink.object;
                }

                // recreate
                let pl = shader_pipeline_layout_storage.query(
                    shader,
                    gfx,
                    engine_parameters_descriptor_set_layout,
                    asset_mgr,
                    material_descriptor_storage,
                );
                let mesh = asset_mgr.get_typed(&mesh).expect("invalid mesh ref");
                let material = asset_mgr
                    .get_typed(&material)
                    .expect("invalid material ref");
                let shader = asset_mgr.get_typed(&shader).expect("invalid shader ref");

                let pipeline_vertex_input_state = mesh.vk_pipeline_vertex_input_state(shader);
                let pipeline_vertex_input_state = pipeline_vertex_input_state.build_state();
                let pipeline_input_assembly_state = mesh.vk_pipeline_input_assembly_state();

                let sc = [br::Extent2D::from(output_size).into_rect(br::Offset2D::ZERO)];
                let vp = [sc[0].make_viewport(0.0..1.0)];
                let attachment_color_blend_states = (0..pass.0.rt_count_per_subpass
                    [pass.1 as usize])
                    .map(|n| shader.pipeline_color_blend_attachment_state(n))
                    .collect::<Vec<_>>();
                let pipeline_color_blend_state =
                    shader.pipeline_color_blend_state(&attachment_color_blend_states);

                let [gp] = gfx
                    .new_graphics_pipeline_array(
                        &[br::GraphicsPipelineCreateInfo::new(
                            &pl,
                            pass.0.object.subpass(pass.1),
                            &shader.pipeline_shader_stages().collect::<Vec<_>>(),
                            &pipeline_vertex_input_state,
                            &pipeline_input_assembly_state,
                            &br::PipelineViewportStateCreateInfo::new_array(&vp, &sc),
                            &material.vk_pipeline_rasterization_state(),
                            &pipeline_color_blend_state,
                        )
                        .set_multisample_state(
                            // TODO: alpha coverage setting from material/shader config
                            &br::PipelineMultisampleStateCreateInfo::new()
                                .enable_alpha_to_coverage(),
                        )
                        .set_depth_stencil_state(
                            // TODO: per material/shader config
                            &br::PipelineDepthStencilStateCreateInfo::new()
                                .config_depth(Some(br::CompareOp::LessOrEqual), true),
                        )],
                        None::<&br::PipelineCacheObject<peridot::DeviceObject>>,
                    )
                    .expect("Create GraphicsPipeline");

                *sink = VulkanGfxCachedGraphicsPipelineData {
                    object: gp.clone_parent(),
                    bound_rt_size: br::Extent2D::from(output_size),
                };
                &sink.object
            }
            hash_map::Entry::Vacant(e) => {
                // create new
                let pl = shader_pipeline_layout_storage.query(
                    shader,
                    gfx,
                    engine_parameters_descriptor_set_layout,
                    asset_mgr,
                    material_descriptor_storage,
                );
                let mesh = asset_mgr.get_typed(&mesh).expect("invalid mesh ref");
                let material = asset_mgr
                    .get_typed(&material)
                    .expect("invalid material ref");
                let shader = asset_mgr.get_typed(&shader).expect("invalid shader ref");

                let pipeline_vertex_input_state = mesh.vk_pipeline_vertex_input_state(shader);
                let pipeline_vertex_input_state = pipeline_vertex_input_state.build_state();
                let pipeline_input_assembly_state = mesh.vk_pipeline_input_assembly_state();

                let sc = [br::Extent2D::from(output_size).into_rect(br::Offset2D::ZERO)];
                let vp = [sc[0].make_viewport(0.0..1.0)];
                let attachment_color_blend_states = (0..pass.0.rt_count_per_subpass
                    [pass.1 as usize])
                    .map(|n| shader.pipeline_color_blend_attachment_state(n))
                    .collect::<Vec<_>>();
                let pipeline_color_blend_state =
                    shader.pipeline_color_blend_state(&attachment_color_blend_states);

                let [gp] = gfx
                    .new_graphics_pipeline_array(
                        &[br::GraphicsPipelineCreateInfo::new(
                            &pl,
                            pass.0.object.subpass(pass.1),
                            &shader.pipeline_shader_stages().collect::<Vec<_>>(),
                            &pipeline_vertex_input_state,
                            &pipeline_input_assembly_state,
                            &br::PipelineViewportStateCreateInfo::new_array(&vp, &sc),
                            &material.vk_pipeline_rasterization_state(),
                            &pipeline_color_blend_state,
                        )
                        .set_multisample_state(
                            // TODO: alpha coverage setting from material/shader config
                            &br::PipelineMultisampleStateCreateInfo::new()
                                .enable_alpha_to_coverage(),
                        )
                        .set_depth_stencil_state(
                            // TODO: per material/shader config
                            &br::PipelineDepthStencilStateCreateInfo::new()
                                .config_depth(Some(br::CompareOp::LessOrEqual), true),
                        )],
                        None::<&br::PipelineCacheObject<peridot::DeviceObject>>,
                    )
                    .expect("Create GraphicsPipeline");

                &e.insert(VulkanGfxCachedGraphicsPipelineData {
                    object: gp.clone_parent(),
                    bound_rt_size: br::Extent2D::from(output_size),
                })
                .object
            }
        }
    }
}

pub struct MaterialDescriptorStorage {
    pub pool_by_bindings:
        HashMap<Vec<RuntimeShaderMaterialVkDescriptorSlot>, MaterialDescriptorPool>,
}
impl MaterialDescriptorStorage {
    pub unsafe fn drop(&mut self, gfx: &VulkanGfx) {
        for (_, mut v) in self.pool_by_bindings.drain() {
            unsafe {
                v.drop(gfx);
            }
        }
    }

    pub fn new() -> Self {
        Self {
            pool_by_bindings: HashMap::new(),
        }
    }

    pub fn query_pool(
        &mut self,
        bindings: Vec<RuntimeShaderMaterialVkDescriptorSlot>,
        gfx: &peridot::VulkanGfx,
    ) -> &mut MaterialDescriptorPool {
        self.pool_by_bindings
            .entry(bindings)
            .or_insert_with_key(|k| MaterialDescriptorPool::new(gfx, k))
    }
}

pub struct MaterialDescriptorPool {
    pub set_layout: br::vk::VkDescriptorSetLayout,
    sizes: DescriptorPoolSizes,
    pub pages: Vec<MaterialDescriptorPoolPage>,
}
impl MaterialDescriptorPool {
    unsafe fn drop(&mut self, gfx: &VulkanGfx) {
        for p in self.pages.drain(..) {
            unsafe {
                p.drop(gfx);
            }
        }

        unsafe {
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.set_layout),
                None,
            );
        }
    }

    pub fn new(gfx: &VulkanGfx, bindings: &[RuntimeShaderMaterialVkDescriptorSlot]) -> Self {
        let mut layout_bindings = Vec::with_capacity(bindings.len());
        let mut combined_image_sampler_size = 0;
        let mut uniform_buffer_size = 0;
        for b in bindings {
            match *b {
                RuntimeShaderMaterialVkDescriptorSlot::CombinedImageSampler { count, binding } => {
                    combined_image_sampler_size += count;
                    layout_bindings.push(
                        br::DescriptorType::CombinedImageSampler.make_binding(binding, count),
                    );
                }
                RuntimeShaderMaterialVkDescriptorSlot::UniformBuffer { count, binding } => {
                    uniform_buffer_size += count;
                    layout_bindings
                        .push(br::DescriptorType::UniformBuffer.make_binding(binding, count));
                }
            }
        }

        let set_layout = br::DescriptorSetLayoutObject::new(
            gfx.clone(),
            &br::DescriptorSetLayoutCreateInfo::new(&layout_bindings),
        )
        .expect("set_layout.create");
        let sizes = DescriptorPoolSizes {
            combined_image_sampler_size,
            uniform_buffer_size,
        };

        Self {
            pages: vec![MaterialDescriptorPoolPage::new(gfx, &sizes)],
            sizes,
            set_layout: set_layout.unmanage().0,
        }
    }

    pub fn alloc(&mut self, gfx: &VulkanGfx) -> br::DescriptorSet {
        for p in self.pages.iter_mut() {
            if let Some(ds) = p.try_alloc(gfx, self.set_layout) {
                return ds;
            }
        }

        self.pages
            .push(MaterialDescriptorPoolPage::new(gfx, &self.sizes));
        self.pages
            .last_mut()
            .expect("empty")
            .try_alloc(gfx, self.set_layout)
            .expect("filled newly-created pool")
    }
}

struct DescriptorPoolSizes {
    combined_image_sampler_size: u32,
    uniform_buffer_size: u32,
}

pub struct MaterialDescriptorPoolPage {
    pub pool: br::vk::VkDescriptorPool,
    pub used: u32,
}
impl MaterialDescriptorPoolPage {
    const MAX_SETS_PER_PAGE: u32 = 16;

    unsafe fn drop(self, gfx: &peridot::VulkanGfx) {
        unsafe {
            br::vkfn_wrapper::destroy_descriptor_pool(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pool),
                None,
            );
        }
    }

    fn new(gfx: &peridot::VulkanGfx, sizes: &DescriptorPoolSizes) -> Self {
        let pool = br::DescriptorPoolObject::new(
            gfx.clone(),
            &br::DescriptorPoolCreateInfo::new(
                Self::MAX_SETS_PER_PAGE,
                &[
                    br::DescriptorType::CombinedImageSampler
                        .make_size(sizes.combined_image_sampler_size * Self::MAX_SETS_PER_PAGE),
                    br::DescriptorType::UniformBuffer
                        .make_size(sizes.uniform_buffer_size * Self::MAX_SETS_PER_PAGE),
                ],
            ),
        )
        .expect("pool.create");

        Self {
            pool: pool.unmanage().0,
            used: 0,
        }
    }

    fn try_alloc(
        &mut self,
        gfx: &peridot::VulkanGfx,
        set_layout: br::vk::VkDescriptorSetLayout,
    ) -> Option<br::DescriptorSet> {
        if self.used >= Self::MAX_SETS_PER_PAGE {
            return None;
        }

        let mut set = [core::mem::MaybeUninit::uninit()];
        unsafe {
            br::vkfn_wrapper::allocate_descriptor_sets(
                gfx.as_transparent_ref(),
                &br::vk::VkDescriptorSetAllocateInfo {
                    sType: <br::vk::VkDescriptorSetAllocateInfo as br::TypedVulkanStructure>::TYPE,
                    pNext: core::ptr::null(),
                    descriptorPool: self.pool,
                    descriptorSetCount: 1,
                    pSetLayouts: &set_layout,
                },
                &mut set,
            )
            .expect("descriptor_set.alloc");
        }
        self.used += 1;

        Some(unsafe { set[0].assume_init() })
    }
}

pub struct DescriptorUpdateBatcher {
    pub write_queued: usize,
}
impl DescriptorUpdateBatcher {
    pub fn new() -> Self {
        Self { write_queued: 0 }
    }

    pub fn clear(&mut self) {
        self.write_queued = 0;
    }

    pub fn queue_write(&mut self) -> usize {
        self.write_queued += 1;
        self.write_queued - 1
    }
}

pub struct ObjectUniformBufferPage {
    pub buffer: br::vk::VkBuffer,
    pub mem: br::vk::VkDeviceMemory,
    pub top_free_slot: usize,
}
impl ObjectUniformBufferPage {
    const ELEMENT_COUNT_IN_PAGE: usize = 1024;
    pub const BYTE_LENGTH_PER_PAGE: usize =
        Self::ELEMENT_COUNT_IN_PAGE * size_of::<ObjectParameters>();

    pub unsafe fn drop(self, gfx: &VulkanGfx) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.mem),
                None,
            );
        }
    }

    pub fn new(gfx: &VulkanGfx) -> Self {
        let mut buffer = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                Self::BYTE_LENGTH_PER_PAGE as _,
                br::BufferUsage::UNIFORM_BUFFER | br::BufferUsage::TRANSFER_DEST,
            ),
        )
        .expect("buffer.create");
        let memreq = buffer.requirements();
        let memindex = gfx
            .adapter_memory_properties()
            .types()
            .iter()
            .enumerate()
            .find(|(n, p)| {
                p.property_flags()
                    .has_all(br::MemoryPropertyFlags::DEVICE_LOCAL)
                    && (memreq.memoryTypeBits & (1 << n) as u32) != 0
            })
            .expect("memindex.none")
            .0;
        let mem = br::DeviceMemoryObject::new(
            gfx,
            &br::MemoryAllocateInfo::new(memreq.size, memindex as _)
                .with_next(&br::MemoryDedicatedAllocateInfo::for_buffer(&buffer)),
        )
        .expect("mem.alloc");
        br::bind_memory(&mut buffer, &mem, 0).expect("buffer.bind");

        Self {
            buffer: buffer.unmanage().0,
            mem: mem.unmanage().0,
            top_free_slot: 0,
        }
    }

    pub fn try_allocate(&mut self) -> Option<usize> {
        if self.top_free_slot >= Self::ELEMENT_COUNT_IN_PAGE {
            return None;
        }

        self.top_free_slot += 1;
        Some((self.top_free_slot - 1) * size_of::<ObjectParameters>())
    }
}

pub struct ObjectUniformBufferManager {
    pub pages: Vec<ObjectUniformBufferPage>,
}
impl ObjectUniformBufferManager {
    pub unsafe fn drop(&mut self, gfx: &VulkanGfx) {
        for x in self.pages.drain(..) {
            unsafe {
                x.drop(gfx);
            }
        }
    }

    pub fn new(gfx: &VulkanGfx) -> Self {
        Self {
            pages: vec![ObjectUniformBufferPage::new(gfx)],
        }
    }

    pub fn allocate(&mut self) -> usize {
        for x in self.pages.iter_mut() {
            if let Some(o) = x.try_allocate() {
                return o;
            }
        }

        todo!("allocate new page")
    }
}

pub struct GraphicDeviceCameraParameterBufferPage {
    pub buffer: peridot_memory_manager::Buffer,
}
impl GraphicDeviceCameraParameterBufferPage {
    const MAX_SLOT: usize = 64;
    const BYTE_LENGTH: usize = Self::MAX_SLOT * size_of::<CameraParameters>();
    const _CONST_ASSERT: () = const { assert!(Self::MAX_SLOT.is_power_of_two()) };

    pub fn new(gfx: &VulkanGfx, mm: &mut MemoryManager) -> Self {
        let buffer = mm
            .allocate_device_local_buffer(
                gfx,
                br::BufferCreateInfo::new(
                    Self::BYTE_LENGTH as _,
                    br::BufferUsage::UNIFORM_BUFFER | br::BufferUsage::TRANSFER_DEST,
                ),
            )
            .expect("buffer.create");

        Self { buffer }
    }
}

pub struct GraphicDeviceCameraParameterManager {
    free_top: usize,
    free_slots: BTreeSet<usize>,
    pub pages: Vec<GraphicDeviceCameraParameterBufferPage>,
}
impl GraphicDeviceCameraParameterManager {
    pub fn new(gfx: &VulkanGfx, mm: &mut MemoryManager) -> Self {
        Self {
            free_top: 0,
            free_slots: BTreeSet::new(),
            pages: vec![GraphicDeviceCameraParameterBufferPage::new(gfx, mm)],
        }
    }

    pub fn alloc(&mut self) -> usize {
        if let Some(x) = self.free_slots.pop_first() {
            return x;
        }

        self.free_top += 1;
        self.free_top - 1
    }

    pub fn release(&mut self, slot: usize) {
        if slot == self.free_top - 1 {
            self.free_top -= 1;
            return;
        }

        self.free_slots.insert(slot);
    }

    /// `(page, offset)`
    pub fn slot_to_buffer_pointer(slot: usize) -> (usize, br::DeviceSize) {
        const OFFSET_MASK: usize = GraphicDeviceCameraParameterBufferPage::MAX_SLOT - 1;
        const PAGE_INDEX_SHIFTS: u32 =
            GraphicDeviceCameraParameterBufferPage::MAX_SLOT.trailing_zeros();

        (slot >> PAGE_INDEX_SHIFTS, (slot & OFFSET_MASK) as _)
    }
}

pub struct StagingScratchBufferPage {
    pub buffer: br::vk::VkBuffer,
    mem: br::vk::VkDeviceMemory,
    is_coherent_memory: bool,
    mapped_ptr: *mut core::ffi::c_void,
    top: usize,
}
impl StagingScratchBufferPage {
    const BYTE_LENGTH_PER_PAGE: usize = 4 * 1024 * 1024;
    const PAGE_INDEX_SHIFT_BITS: u32 = Self::BYTE_LENGTH_PER_PAGE.trailing_zeros();

    unsafe fn drop(self, gfx: &VulkanGfx) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.mem),
                None,
            );
        }
    }

    fn new(gfx: &VulkanGfx) -> Self {
        let mut buffer = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                Self::BYTE_LENGTH_PER_PAGE as _,
                br::BufferUsage::TRANSFER_SRC,
            ),
        )
        .expect("buffer.create");
        let memreq = buffer.requirements();
        let mut memcandidates = gfx
            .adapter_memory_properties()
            .types()
            .iter()
            .enumerate()
            .filter(|(n, p)| {
                p.property_flags()
                    .has_all(br::MemoryPropertyFlags::HOST_VISIBLE)
                    && (memreq.memoryTypeBits & (1 << n) as u32) != 0
            })
            .collect::<Vec<_>>();
        // order by size ascending, then coherent is prefer choice(bring to top)
        memcandidates.sort_by(|a, b| {
            gfx.adapter_memory_properties().heaps()[b.1.heap_index() as usize]
                .size()
                .cmp(&gfx.adapter_memory_properties().heaps()[a.1.heap_index() as usize].size())
                .then_with(|| {
                    match (
                        a.1.property_flags()
                            .has_all(br::MemoryPropertyFlags::HOST_COHERENT),
                        b.1.property_flags()
                            .has_all(br::MemoryPropertyFlags::HOST_COHERENT),
                    ) {
                        (true, false) => core::cmp::Ordering::Greater,
                        (false, true) => core::cmp::Ordering::Less,
                        _ => core::cmp::Ordering::Equal,
                    }
                })
        });
        let memindex = memcandidates.first().expect("memindex.none").0;
        let is_coherent_memory = memcandidates
            .first()
            .expect("memindex.none")
            .1
            .property_flags()
            .has_all(br::MemoryPropertyFlags::HOST_COHERENT);
        let mut mem = br::DeviceMemoryObject::new(
            gfx,
            &br::MemoryAllocateInfo::new(memreq.size, memindex as _)
                .with_next(&br::MemoryDedicatedAllocateInfo::for_buffer(&buffer)),
        )
        .expect("mem.alloc");
        br::bind_memory(&mut buffer, &mem, 0).expect("buffer.bind");

        let mapped_ptr = unsafe {
            mem.map_raw(0..Self::BYTE_LENGTH_PER_PAGE as _)
                .expect("mem.map")
        };

        Self {
            buffer: buffer.unmanage().0,
            mem: mem.unmanage().0,
            is_coherent_memory,
            mapped_ptr,
            top: 0,
        }
    }

    pub fn clear(&mut self) {
        self.top = 0;
    }

    pub fn try_reserve(&mut self, size: usize, align: usize) -> Option<usize> {
        let placed = align2!(self.top, align);
        let Some(new_top) = placed.checked_add(size) else {
            // overflow
            return None;
        };
        if new_top >= Self::BYTE_LENGTH_PER_PAGE {
            return None;
        }

        self.top = new_top;
        Some(placed)
    }
}

pub struct StagingScratchBuffer {
    pub pages: Vec<StagingScratchBufferPage>,
}
impl StagingScratchBuffer {
    pub unsafe fn drop(&mut self, gfx: &VulkanGfx) {
        for x in self.pages.drain(..) {
            unsafe {
                x.drop(gfx);
            }
        }
    }

    pub fn new(gfx: &VulkanGfx) -> Self {
        Self {
            pages: vec![StagingScratchBufferPage::new(gfx)],
        }
    }

    pub fn clear(&mut self) {
        for p in self.pages.iter_mut() {
            p.clear();
        }
    }

    pub fn push_data<T>(&mut self, value: T) -> usize {
        for (n, p) in self.pages.iter_mut().enumerate() {
            let Some(placed) = p.try_reserve(size_of_val(&value), align_of_val(&value)) else {
                continue;
            };

            unsafe {
                p.mapped_ptr.byte_add(placed).cast::<T>().write(value);
            }
            return placed | (n << StagingScratchBufferPage::PAGE_INDEX_SHIFT_BITS);
        }

        todo!("expand scratch buffer")
    }

    pub unsafe fn write_data<T>(&mut self, offset: usize, value: T) {
        let offset_in_page = offset & (StagingScratchBufferPage::BYTE_LENGTH_PER_PAGE - 1);
        let page_index = offset >> StagingScratchBufferPage::PAGE_INDEX_SHIFT_BITS;

        unsafe {
            self.pages[page_index]
                .mapped_ptr
                .byte_add(offset_in_page)
                .cast::<T>()
                .write(value);
        }
    }
}

pub struct VulkanSamplerCache {
    pub samplers: HashMap<RuntimeTextureSamplerKey, br::SamplerObject<VulkanGfx>>,
}
impl VulkanSamplerCache {
    pub fn new() -> Self {
        Self {
            samplers: HashMap::new(),
        }
    }

    pub fn query(
        &mut self,
        key: RuntimeTextureSamplerKey,
        gfx: &VulkanGfx,
    ) -> &br::SamplerObject<VulkanGfx> {
        self.samplers.entry(key).or_insert_with_key(|k| {
            br::SamplerObject::new(gfx.clone(), &unsafe {
                br::SamplerCreateInfo::from_raw(k.make_vk_create_info())
            })
            .expect("sampler.create")
        })
    }
}
