use std::collections::{BTreeSet, HashMap, hash_map};

use bedrock::{
    self as br, DescriptorPoolMut, Device, DeviceMemoryMut, MemoryBound, RenderPass, VkHandle,
};
use peridot::{VulkanGfx, align2};
use peridot_material::MaterialPropertySlot;
use peridot_memory_manager::MemoryManager;
use peridot_runtime_asset_manager::{
    AssetResourceHandle, RuntimeAssetManager, RuntimeMaterial, RuntimeMesh, RuntimeShader,
    RuntimeShaderMaterialVkDescriptorSlot, RuntimeTexture2D, RuntimeTextureSamplerKey,
    TypedAssetResourceHandle,
};
use peridot_shader::{
    asset::AssetInputVariableType,
    engine_params::{CameraParameters, ObjectParameters},
};

use crate::{Engine, entity::CameraData};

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
                            0..ObjectUniformBufferPage::BYTE_LENGTH_PER_PAGE as _,
                        ),
                    ])),
                camera_params0
                    .binding_at(0)
                    .write(br::DescriptorContents::UniformBufferDynamic(vec![
                        br::DescriptorBufferInfo::new(
                            &camera_param_buffer.pages[0].buffer,
                            0..GraphicDeviceCameraParameterBufferPage::BYTE_LENGTH as _,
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
    pub descriptor_sets: Vec<br::DescriptorSet>,
    pub uniform_buffer: peridot_memory_manager::Buffer,
    pub property_overrides: HashMap<String, MaterialPropertySlot<AssetResourceHandle>>,
    pub dirty_uniform_property_staging_offset: HashMap<String, (usize, br::DeviceSize, usize)>,
    pub dirty_tex2d_property_write_batch_offset: HashMap<String, (usize, u32, u32)>,
}
impl MaterialPropertyBlock {
    pub fn new(e: &mut Engine, source_mat: TypedAssetResourceHandle<RuntimeMaterial>) -> Self {
        let source_mat_handle = source_mat;
        let source_mat = e
            .runtime_asset_manager
            .get_typed(&source_mat)
            .expect("invalid mat ref");
        let source_shader = e
            .runtime_asset_manager
            .get_typed(&source_mat.shader)
            .expect("invalid shader ref");

        let descriptor_sets = source_shader
            .material_vk_descriptor_slots_per_set
            .iter()
            .map(|bindings| {
                let dest_storage = e
                    .gfx
                    .material_descriptor_storage
                    .query_pool(bindings.clone(), &e.gfx.base);
                dest_storage
                    .try_alloc(&e.gfx.base)
                    .expect("descriptor pool starving")
            })
            .collect::<Vec<_>>();
        let uniform_buffer = e
            .gfx
            .device_memory_manager
            .allocate_device_local_buffer(
                &e.gfx.base,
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
        e.gfx.base.update_descriptor_sets(&descriptor_writes, &[]);

        // dirty all properties
        let mut dirty_uniform_property_staging_offset = HashMap::new();
        let mut dirty_tex2d_property_write_batch_offset = HashMap::new();
        for p in source_shader.asset.material_properties.iter() {
            let mut material_property_name = String::with_capacity(p.name.len());
            for c in p.name.chars() {
                if c.is_ascii_uppercase() {
                    material_property_name.push('-');
                }

                material_property_name.push(c.to_ascii_lowercase());
            }

            let Some(prop_value) = source_mat.properties.map.get(&material_property_name) else {
                continue;
            };

            match p.r#type {
                AssetInputVariableType::Float => match *prop_value {
                    MaterialPropertySlot::Float(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [&p.descriptor]
                                    .start
                                    + p.offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                AssetInputVariableType::Float2 => match *prop_value {
                    MaterialPropertySlot::Float2(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [&p.descriptor]
                                    .start
                                    + p.offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                AssetInputVariableType::Float3 => match *prop_value {
                    MaterialPropertySlot::Float3(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [&p.descriptor]
                                    .start
                                    + p.offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                AssetInputVariableType::Float4 => match *prop_value {
                    MaterialPropertySlot::Float4(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.staging_scratch_buffer.push_data(v),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [&p.descriptor]
                                    .start
                                    + p.offset as br::DeviceSize,
                                size_of_val(&v),
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                AssetInputVariableType::Float4x4 => match prop_value {
                    MaterialPropertySlot::Float4x4(v) => {
                        let size = size_of_val(v);

                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.staging_scratch_buffer.push_data(v.clone()),
                                source_shader.material_uniform_buffer_range_by_descriptor
                                    [&p.descriptor]
                                    .start
                                    + p.offset as br::DeviceSize,
                                size,
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
                AssetInputVariableType::Texture2D => match prop_value {
                    MaterialPropertySlot::Texture2D(_) => {
                        dirty_tex2d_property_write_batch_offset.insert(
                            material_property_name.clone(),
                            (
                                e.gfx.descriptor_update_batcher.queue_write(),
                                p.descriptor.set
                                    - source_shader.material_vk_descriptor_set_first_index,
                                p.descriptor.binding,
                            ),
                        );
                    }
                    _ => {
                        tracing::error!(
                            name = p.name,
                            "incompatible material property slot with shader"
                        );
                    }
                },
            }
        }

        Self {
            source_mat: source_mat_handle,
            descriptor_sets,
            uniform_buffer,
            property_overrides: HashMap::new(),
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
                _ => {
                    tracing::error!(name = n, "incompatible material property slot with shader");
                }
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
                                    pDepthStencilAttachment: core::ptr::null(),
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
                if sink.bound_rt_size.width == camera.output_size.0
                    && sink.bound_rt_size.height == camera.output_size.1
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

                let sc = [br::Extent2D::from(camera.output_size).into_rect(br::Offset2D::ZERO)];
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
                        .set_multisample_state(&br::PipelineMultisampleStateCreateInfo::new())],
                        None::<&br::PipelineCacheObject<peridot::DeviceObject>>,
                    )
                    .expect("Create GraphicsPipeline");

                *sink = VulkanGfxCachedGraphicsPipelineData {
                    object: gp.clone_parent(),
                    bound_rt_size: br::Extent2D::from(camera.output_size),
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

                let sc = [br::Extent2D::from(camera.output_size).into_rect(br::Offset2D::ZERO)];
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
                        .set_multisample_state(&br::PipelineMultisampleStateCreateInfo::new())],
                        None::<&br::PipelineCacheObject<peridot::DeviceObject>>,
                    )
                    .expect("Create GraphicsPipeline");

                &e.insert(VulkanGfxCachedGraphicsPipelineData {
                    object: gp.clone_parent(),
                    bound_rt_size: br::Extent2D::from(camera.output_size),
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
        for (_, v) in self.pool_by_bindings.drain() {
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
    pub pool: br::vk::VkDescriptorPool,
    pub used: u32,
}
impl MaterialDescriptorPool {
    const MAX_SETS_PER_PAGE: u32 = 16;

    pub unsafe fn drop(self, gfx: &peridot::VulkanGfx) {
        unsafe {
            br::vkfn_wrapper::destroy_descriptor_pool(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pool),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.set_layout),
                None,
            );
        }
    }

    pub fn new(
        gfx: &peridot::VulkanGfx,
        bindings: &[RuntimeShaderMaterialVkDescriptorSlot],
    ) -> Self {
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
        let pool = br::DescriptorPoolObject::new(
            gfx.clone(),
            &br::DescriptorPoolCreateInfo::new(
                Self::MAX_SETS_PER_PAGE,
                &[
                    br::DescriptorType::CombinedImageSampler
                        .make_size(combined_image_sampler_size * Self::MAX_SETS_PER_PAGE),
                    br::DescriptorType::UniformBuffer
                        .make_size(uniform_buffer_size * Self::MAX_SETS_PER_PAGE),
                ],
            ),
        )
        .expect("pool.create");

        Self {
            set_layout: set_layout.unmanage().0,
            pool: pool.unmanage().0,
            used: 0,
        }
    }

    pub fn try_alloc(&mut self, gfx: &peridot::VulkanGfx) -> Option<br::DescriptorSet> {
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
                    pSetLayouts: &self.set_layout,
                },
                &mut set,
            )
            .expect("descriptor_set.alloc");
        }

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
        for p in self.pages.iter_mut() {
            let Some(placed) = p.try_reserve(size_of_val(&value), align_of_val(&value)) else {
                continue;
            };

            unsafe {
                p.mapped_ptr.byte_add(placed).cast::<T>().write(value);
            }
            return placed;
        }

        todo!("expand scratch buffer")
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
