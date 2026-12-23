use bedrock::{self as br, Device, RenderPass, VkHandle};
use peridot::{
    AssetID, CBSubmissionType, CommandBundle, Engine as BaseEngine, Event, FrameData,
    LogicalAssetData, NativeLinker, SubmissionBatchBuilder, VulkanGfx,
};
use peridot_math::Vector2;
use peridot_runtime_asset_manager::{
    AssetResourceType, RuntimeAssetManager, RuntimePrefab, RuntimePrefabEntity,
    RuntimeResourceSource, TypedAssetResourceHandle,
};
use peridot_shader::engine_params::CameraParameters;

mod entity;
mod gfx;

pub use crate::{entity::*, gfx::vk::MaterialPropertyBlock};

// dependent re-exports
pub use peridot_material::MaterialAsset;
pub use peridot_mesh::AssetCore as MeshAsset;
pub use peridot_prefab_base::GeneratedPrefabAsset as PrefabAsset;
pub use peridot_shader::asset::AssetCore as ShaderAsset;

pub async fn run<'q, NL: NativeLinker>(
    std_engine: &mut Engine,
    e: &mut BaseEngine<'q, NL>,
    mut update_fn: impl FnMut(&mut Engine, &mut BaseEngine<'q, NL>, &FrameData),
) {
    let mut update_cb =
        CommandBundle::new(e.graphics(), CBSubmissionType::Graphics, 1).expect("update_cb.alloc");
    let mut resize_pending = None;

    e.start_frame_drain();
    loop {
        match e.next_event().await {
            Event::Shutdown => break,
            Event::NextFrame => {
                let final_rt_resized = if let Some(new_size) = resize_pending.take() {
                    perform_resize(new_size, std_engine, e);
                    true
                } else {
                    false
                };

                let fd = match e.prepare_frame() {
                    Ok(fd) => fd,
                    Err(peridot::PrepareFrameError::FramebufferOutOfDate) => {
                        // resize and do noting
                        resize_pending = Some(e.back_buffer_size());
                        continue;
                    }
                };

                update_fn(std_engine, e, &fd);

                let should_update =
                    sync_graphic_device_data(std_engine, &mut update_cb, final_rt_resized);
                if std_engine.needs_populate_render_command(fd.backbuffer_index) {
                    populate_render_commands(
                        std_engine,
                        fd.backbuffer_index,
                        e.requesting_back_buffer_layout().0,
                    );
                }

                let update_batch = if should_update {
                    let mut batch = SubmissionBatchBuilder::new();
                    batch.add_command_buffers([update_cb.nth_transparent_ref(0)]);
                    Some(batch)
                } else {
                    None
                };
                perform_render(std_engine, e, fd.backbuffer_index, update_batch);
            }
            Event::Resize(new_size) => {
                resize_pending = Some(new_size);
            }
        }
    }

    unsafe {
        std_engine.gfx.wait();
    }
}

pub struct FinalRenderTarget {
    image_views: Vec<LocalImageView>,
    format: br::Format,
    width: u32,
    height: u32,
}
impl FinalRenderTarget {
    pub fn new(e: &BaseEngine<impl NativeLinker>) -> Self {
        let format = e.back_buffer_format();
        let size = e.back_buffer_size();
        let image_views = e
            .iter_back_buffers()
            .map(|bb| LocalImageView {
                handle: unsafe {
                    br::vkfn_wrapper::create_image_view(
                        e.graphics().device().as_transparent_ref(),
                        &br::ImageViewCreateInfo::new(
                            &bb,
                            br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
                            br::vk::VK_IMAGE_VIEW_TYPE_2D,
                            format,
                        ),
                        None,
                    )
                    .expect("final_rt.image_view.create")
                },
                device: e.graphics().device().clone(),
            })
            .collect::<Vec<_>>();

        Self {
            image_views,
            format,
            width: size.0,
            height: size.1,
        }
    }

    #[inline(always)]
    pub const fn size(&self) -> Vector2<u32> {
        Vector2(self.width, self.height)
    }
}

struct LocalImageView {
    handle: br::vk::VkImageView,
    device: peridot::VulkanGfx,
}
impl Drop for LocalImageView {
    fn drop(&mut self) {
        unsafe {
            br::vkfn_wrapper::destroy_image_view(
                self.device.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.handle),
                None,
            );
        }
    }
}
impl br::VkHandle for LocalImageView {
    type Handle = br::vk::VkImageView;

    fn native_ptr(&self) -> Self::Handle {
        self.handle
    }
}

pub fn perform_resize(
    size: Vector2<u32>,
    std_engine: &mut Engine,
    e: &mut BaseEngine<impl NativeLinker>,
) {
    unsafe {
        std_engine.gfx.wait();
    }

    // invalidate render cb due to framebuffer recreation
    std_engine.invalidate_render_commands();
    for x in std_engine.final_rt.image_views.iter() {
        std_engine.gfx.framebuffer_store.discard_for_image_view(x);
    }
    unsafe {
        // release resources holded by final_rt
        core::ptr::drop_in_place(&mut std_engine.final_rt);
    }

    e.resize_presenter_backbuffers(size);
    unsafe {
        core::ptr::write(&mut std_engine.final_rt, FinalRenderTarget::new(e));
    }
}

/// returns should_update flag
pub fn sync_graphic_device_data(
    e: &mut Engine,
    update_cb: &mut CommandBundle<VulkanGfx>,
    final_rt_resized: bool,
) -> bool {
    let sync_req = e.object_storage.sync_graphic_device_data(
        &mut e.gfx,
        &e.runtime_asset_manager,
        &e.final_rt,
        final_rt_resized,
    );
    if sync_req.invalidate_render_commands || e.gfx.descriptor_update_batcher.write_queued > 0 {
        e.invalidate_render_commands();
    }

    if e.gfx.descriptor_update_batcher.write_queued > 0 {
        let mut writes = Vec::with_capacity(e.gfx.descriptor_update_batcher.write_queued);
        for &entity in sync_req.descriptor_update_required_entities.iter() {
            e.object_storage
                .get_render_data(entity)
                .as_ref()
                .expect("no render data?")
                .material_property_block
                .store_actual_descriptor_updates(
                    writes.spare_capacity_mut(),
                    &e.runtime_asset_manager,
                    &mut e.gfx,
                );
        }

        unsafe {
            writes.set_len(e.gfx.descriptor_update_batcher.write_queued);
        }
        e.gfx.base.update_descriptor_sets(&writes, &[]);

        e.gfx.descriptor_update_batcher.clear();
        for entity in sync_req.descriptor_update_required_entities {
            e.object_storage
                .get_render_data_mut(entity)
                .as_mut()
                .expect("no render data?")
                .material_property_block
                .dirty_tex2d_property_write_batch_offset
                .clear();
        }
    }

    let should_update = !sync_req.object_uniform_copies.is_empty()
        || !sync_req.camera_uniform_copies.is_empty()
        || !sync_req.entity_render_data_uniform_copies.is_empty();
    if should_update {
        unsafe {
            update_cb.reset().expect("update_cb.reset");
        }
        let mut update_cb = update_cb.synchronized_nth(0);
        let mut rec = update_cb
            .begin(&br::CommandBufferBeginInfo::new())
            .expect("update_cb.begin");

        let mut mem_barrier_out = 0;
        let mut mem_barrier_out_stages = br::PipelineStageFlags(0);
        if !sync_req.object_uniform_copies.is_empty() {
            rec = rec.copy_buffer(
                br::VkHandleRef::from_raw_ref(&e.gfx.staging_scratch_buffer.pages[0].buffer),
                br::VkHandleRef::from_raw_ref(&e.gfx.object_uniform_buffer.pages[0].buffer),
                &sync_req
                    .object_uniform_copies
                    .into_iter()
                    .map(|(r#do, so, size)| {
                        br::BufferCopy(br::vk::VkBufferCopy {
                            srcOffset: so as _,
                            dstOffset: r#do as _,
                            size: size as _,
                        })
                    })
                    .collect::<Vec<_>>(),
            );

            mem_barrier_out |= br::AccessFlags::UNIFORM_READ;
            mem_barrier_out_stages |=
                br::PipelineStageFlags::VERTEX_SHADER | br::PipelineStageFlags::FRAGMENT_SHADER;
        }
        if !sync_req.camera_uniform_copies.is_empty() {
            rec = rec.copy_buffer(
                br::VkHandleRef::from_raw_ref(&e.gfx.staging_scratch_buffer.pages[0].buffer),
                &e.gfx.camera_param_buffer.pages[0].buffer,
                &sync_req
                    .camera_uniform_copies
                    .into_iter()
                    .map(|(r#do, so)| {
                        br::BufferCopy(br::vk::VkBufferCopy {
                            srcOffset: so as _,
                            dstOffset: r#do as _,
                            size: size_of::<CameraParameters>() as _,
                        })
                    })
                    .collect::<Vec<_>>(),
            );

            mem_barrier_out |= br::AccessFlags::UNIFORM_READ;
            mem_barrier_out_stages |= br::PipelineStageFlags::VERTEX_SHADER;
        }
        for (entity, cs) in sync_req.entity_render_data_uniform_copies {
            let rd = e
                .object_storage
                .get_render_data(entity)
                .as_ref()
                .expect("no render data");

            rec = rec.copy_buffer(
                br::VkHandleRef::from_raw_ref(&e.gfx.staging_scratch_buffer.pages[0].buffer),
                &rd.material_property_block.uniform_buffer,
                &cs.into_iter()
                    .map(|(so, r#do, size)| {
                        br::BufferCopy(br::vk::VkBufferCopy {
                            srcOffset: so as _,
                            dstOffset: r#do as _,
                            size: size as _,
                        })
                    })
                    .collect::<Vec<_>>(),
            );

            mem_barrier_out |= br::AccessFlags::UNIFORM_READ;
            mem_barrier_out_stages |=
                br::PipelineStageFlags::VERTEX_SHADER | br::PipelineStageFlags::FRAGMENT_SHADER;
        }

        if mem_barrier_out != 0 {
            // needs out barriers
            rec = rec.pipeline_barrier(
                br::PipelineStageFlags::TRANSFER,
                mem_barrier_out_stages,
                0,
                &[br::MemoryBarrier::new(
                    br::AccessFlags::TRANSFER.write,
                    mem_barrier_out,
                )],
                &[],
                &[],
            );
        }

        rec.end().expect("update_cb.end");
    }
    e.gfx.staging_scratch_buffer.clear();

    should_update
}

pub fn populate_render_commands(
    e: &mut Engine,
    target_backbuffer_index: u32,
    backbuffer_fin_layout: br::ImageLayout,
) {
    let mut cb = e
        .main_render_cb
        .synchronized_nth(target_backbuffer_index as usize);
    let mut rec = cb
        .begin(&br::CommandBufferBeginInfo::new())
        .expect("render_cb.begin");

    for &camera_handle in e.object_storage.ordered_cameras.values().flatten() {
        let camera = e.object_storage.get_camera_direct(camera_handle);
        let camera_internal = &e.object_storage.camera_internals[camera_handle.0.get() - 1];
        let output_size = match camera.output_size {
            CameraOutputSize::FinalRenderTarget => e.final_rt.size(),
            CameraOutputSize::Custom(x) => x,
        };
        // TODO: defined by camera(composite graph)
        let mut attachment_descriptions =
            vec![crate::gfx::vk::VulkanGfxRenderPassAttachmentDescription {
                format: e.final_rt.format,
                layout: backbuffer_fin_layout.from_undefined(),
                load_op: br::LoadOp::Clear,
                store_op: br::StoreOp::Store,
                stencil_load_op: br::LoadOp::DontCare,
                stencil_store_op: br::StoreOp::DontCare,
            }];
        let mut framebuffer_attachments =
            vec![e.final_rt.image_views[target_backbuffer_index as usize].as_transparent_ref()];
        let mut clear_values = vec![br::ClearValue::color_f32([0.0; 4])];
        let main_subpass_depth_stencil_attachment =
            if let Some(ref x) = camera_internal.depth_buffer {
                attachment_descriptions.push(
                    crate::gfx::vk::VulkanGfxRenderPassAttachmentDescription {
                        format: x.format,
                        layout: br::ImageLayout::DepthStencilAttachmentOpt.from_undefined(),
                        load_op: br::LoadOp::Clear,
                        store_op: br::StoreOp::DontCare,
                        stencil_load_op: br::LoadOp::DontCare,
                        stencil_store_op: br::StoreOp::DontCare,
                    },
                );
                framebuffer_attachments.push(x.gfx_resource.as_transparent_ref());
                clear_values.push(br::ClearValue::depth_stencil(1.0, 0));

                Some(br::AttachmentReference::new(
                    attachment_descriptions.len() as u32 - 1,
                    br::ImageLayout::DepthStencilAttachmentOpt,
                ))
            } else {
                None
            };
        let render_pass = e.gfx.render_pass_store.query(
            crate::gfx::vk::VulkanGfxRenderPassShape {
                attachment_descriptions,
                subpass_descriptions: vec![crate::gfx::vk::VulkanGfxRenderPassSubpassDescription {
                    color_attachments: vec![br::AttachmentReference::new(
                        0,
                        br::ImageLayout::ColorAttachmentOpt,
                    )],
                    depth_stencil_attachment: main_subpass_depth_stencil_attachment,
                    ..Default::default()
                }],
                subpass_dependencies: vec![crate::gfx::vk::VulkanGfxRenderPassSubpassDependency {
                    src_pass: Some(0),
                    dst_pass: None,
                    src_access_mask: br::AccessFlags::COLOR_ATTACHMENT.write,
                    dst_access_mask: br::AccessFlags::MEMORY.read,
                    src_pipeline_stage_mask: br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    dst_pipeline_stage_mask: br::PipelineStageFlags::TOP_OF_PIPE,
                }],
            },
            &e.gfx.base,
        );
        let framebuffer = e.gfx.framebuffer_store.query(
            render_pass,
            framebuffer_attachments,
            output_size.0,
            output_size.1,
            &e.gfx.base,
        );
        rec = rec.begin_render_pass(
            &br::RenderPassBeginInfo::new(
                render_pass,
                framebuffer,
                br::Extent2D::from(output_size).into_rect(br::Offset2D::ZERO),
                &clear_values,
            ),
            br::SubpassContents::Inline,
        );

        // TODO: batching / minimize state changes
        // TODO: filtering by camera
        for (_, xs) in &e.object_storage.ordered_render_entities {
            for &entity in xs {
                let entity_ref = &e.object_storage.entities[entity.0.get() - 1];
                let Some(rd) = e.object_storage.get_render_data(entity).as_ref() else {
                    continue;
                };
                let object_uniform_offset = entity_ref
                    .graphic_device_uniform_offset
                    .expect("object uniform not assigned");

                let mat_ref = e
                    .runtime_asset_manager
                    .get_typed(&rd.material)
                    .expect("invalid material ref");
                let shader_ref = e
                    .runtime_asset_manager
                    .get_typed(&mat_ref.shader)
                    .expect("invalid shader ref");
                let gp = e.gfx.pipeline_store.query(
                    rd.material,
                    rd.mesh,
                    camera,
                    render_pass.subpass(0),
                    &e.gfx.base,
                    &e.runtime_asset_manager,
                    &e.gfx.engine_params_descriptor_set_layout,
                    &mut e.gfx.material_descriptor_storage,
                    &mut e.gfx.pipeline_layout_store,
                    &e.final_rt,
                );
                let pl = e.gfx.pipeline_layout_store.query(
                    mat_ref.shader,
                    &e.gfx.base,
                    &e.gfx.engine_params_descriptor_set_layout,
                    &e.runtime_asset_manager,
                    &mut e.gfx.material_descriptor_storage,
                );

                let plane_mesh_ref = e
                    .runtime_asset_manager
                    .get_typed(&rd.mesh)
                    .expect("invalid ref");

                rec = rec
                    .bind_pipeline(br::PipelineBindPoint::Graphics, &gp)
                    .bind_descriptor_sets(
                        br::PipelineBindPoint::Graphics,
                        &pl,
                        0,
                        &[e.gfx.camera_param_dsl0, e.gfx.object_param_dsl0],
                        &[0, object_uniform_offset as _],
                    )
                    .bind_descriptor_sets(
                        br::PipelineBindPoint::Graphics,
                        &pl,
                        shader_ref.material_vk_descriptor_set_first_index,
                        &rd.material_property_block.descriptor_sets,
                        &[],
                    );
                rec = rec.bind_vertex_buffers(
                    0,
                    &plane_mesh_ref
                        .vertex_streams
                        .iter()
                        .map(|_| plane_mesh_ref.gfx_resource.as_transparent_ref())
                        .collect::<Vec<_>>(),
                    &plane_mesh_ref
                        .vertex_streams
                        .iter()
                        .map(|x| x.buffer_offset as _)
                        .collect::<Vec<_>>(),
                );
                if let Some(ref index) = plane_mesh_ref.index {
                    rec = rec
                        .bind_index_buffer(
                            &plane_mesh_ref.gfx_resource,
                            index.buffer_offset as _,
                            index.r#type.into_vk(),
                        )
                        .draw_indexed(plane_mesh_ref.vertex_count, 1, 0, 0, 0);
                } else {
                    rec = rec.draw(plane_mesh_ref.vertex_count, 1, 0, 0);
                }
            }
        }

        rec = rec.end_render_pass();
    }
    rec.end().expect("render_cb.end");

    unsafe {
        e.validate_render_command_unchecked(target_backbuffer_index);
    }
}

pub fn perform_render(
    std_engine: &Engine,
    e: &mut BaseEngine<impl NativeLinker>,
    target_backbuffer_index: u32,
    update_batch: Option<SubmissionBatchBuilder>,
) {
    let mut render_batch = SubmissionBatchBuilder::new();
    render_batch.add_command_buffers([std_engine
        .main_render_cb
        .nth_transparent_ref(target_backbuffer_index as _)]);
    e.do_render(target_backbuffer_index, update_batch, render_batch)
        .expect("Failed to present");
}

pub struct Engine {
    runtime_asset_manager: RuntimeAssetManager,
    gfx: crate::gfx::vk::GfxDevice,
    final_rt: FinalRenderTarget,
    object_storage: ObjectDataStorage,
    main_render_cb: CommandBundle<VulkanGfx>,
    main_render_cb_validity: Vec<bool>,
}
impl Engine {
    pub fn new(e: &mut BaseEngine<impl NativeLinker>) -> Self {
        let gfx = crate::gfx::vk::GfxDevice::new(e.graphics().device().clone());

        Self {
            runtime_asset_manager: RuntimeAssetManager::new(),
            gfx,
            object_storage: ObjectDataStorage::new(),
            final_rt: FinalRenderTarget::new(e),
            main_render_cb: CommandBundle::new(
                e.graphics(),
                CBSubmissionType::Graphics,
                e.back_buffer_count(),
            )
            .expect("main_render_cb.create"),
            main_render_cb_validity: vec![false; e.back_buffer_count()],
        }
    }

    #[inline(always)]
    pub fn create_runtime_asset<Source: RuntimeResourceSource>(
        &mut self,
        source: Source,
        e: &mut peridot::Engine<impl peridot::NativeLinker>,
    ) -> TypedAssetResourceHandle<Source::Resource> {
        self.runtime_asset_manager
            .create(source, e, &mut self.gfx.device_memory_manager)
    }

    #[inline(always)]
    pub fn load_asset<Asset>(
        &mut self,
        identifier: &str,
        e: &mut BaseEngine<impl NativeLinker>,
    ) -> Result<Option<TypedAssetResourceHandle<Asset::RuntimeResourceType>>, Asset::Error>
    where
        Asset: AssetResourceType + LogicalAssetData,
    {
        self.runtime_asset_manager
            .load::<Asset>(identifier, e, &mut self.gfx.device_memory_manager)
    }

    #[inline(always)]
    pub fn load_asset_by_id<Asset>(
        &mut self,
        identifier: &AssetID,
        e: &mut BaseEngine<impl NativeLinker>,
    ) -> Result<Option<TypedAssetResourceHandle<Asset::RuntimeResourceType>>, Asset::Error>
    where
        Asset: AssetResourceType + LogicalAssetData,
    {
        self.runtime_asset_manager.load_by_id::<Asset>(
            identifier,
            e,
            &mut self.gfx.device_memory_manager,
        )
    }

    pub fn instantiate_prefab(
        &mut self,
        prefab: TypedAssetResourceHandle<RuntimePrefab>,
    ) -> EntityHandle {
        fn rec(
            base: &RuntimePrefabEntity,
            object_data_storage: &mut ObjectDataStorage,
            asset_mgr: &RuntimeAssetManager,
            gfx: &mut crate::gfx::vk::GfxDevice,
        ) -> EntityHandle {
            let entity = object_data_storage.create_entity();
            let tf = object_data_storage.modify_transform(entity);
            tf.position = base.transform.position;
            tf.rotation = base.transform.rotation;
            tf.scale = base.transform.scale;
            if let Some(ref x) = base.render {
                *object_data_storage.modify_render_data(entity, asset_mgr) =
                    Some(EntityRenderData {
                        mesh: x.mesh,
                        material: x.material,
                        material_property_block: MaterialPropertyBlock::new_internal(
                            x.material,
                            Default::default(),
                            asset_mgr,
                            gfx,
                        ),
                        order_override: None,
                    });
            }

            for c in base.transform.children.iter() {
                let child_entity = rec(c, object_data_storage, asset_mgr, gfx);
                object_data_storage.set_parent(child_entity, entity);
            }

            entity
        }

        rec(
            &self
                .runtime_asset_manager
                .get_typed(&prefab)
                .expect("invalid ref")
                .root_entity,
            &mut self.object_storage,
            &self.runtime_asset_manager,
            &mut self.gfx,
        )
    }

    #[inline(always)]
    pub fn create_entity(&mut self) -> EntityHandle {
        self.object_storage.create_entity()
    }

    pub fn invalidate_render_commands(&mut self) {
        unsafe {
            self.main_render_cb.reset().expect("main_render_cb.reset");
        }

        for x in self.main_render_cb_validity.iter_mut() {
            *x = false;
        }
    }

    pub fn needs_populate_render_command(&self, backbuffer_index: u32) -> bool {
        !self.main_render_cb_validity[backbuffer_index as usize]
    }

    unsafe fn validate_render_command_unchecked(&mut self, backbuffer_index: u32) {
        self.main_render_cb_validity[backbuffer_index as usize] = true;
    }

    #[inline(always)]
    pub fn final_rt_size(&self) -> Vector2<u32> {
        self.final_rt.size()
    }
}
