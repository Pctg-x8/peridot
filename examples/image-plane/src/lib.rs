use bedrock::{
    self as br, CommandBufferMut, DescriptorPoolMut, DeviceMemoryMut, MemoryBound, RenderPass,
    VkHandle,
};
use br::Device;
use parking_lot::RwLock;
use peridot::audio::PreloadedPlayableWav;
use peridot::math::{Matrix4, One, ProjectionMethod, Quaternion, Vector3};
use peridot::{CBSubmissionType, CommandBundle, align2};
use peridot_math::{Matrix4F32, QuaternionF32, Vector3F32, Zero};
use peridot_memory_manager::MemoryManager;
use peridot_runtime_asset_manager::{
    AssetResourceHandle, RuntimeAssetManager, RuntimeMaterial, RuntimeMesh, RuntimeShader,
    RuntimeShaderMaterialVkDescriptorSlot, RuntimeTexture2D, TypedAssetResourceHandle,
};
use peridot_shader::engine_params::{CameraParameters, ObjectParameters};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, hash_map};
use std::num::NonZeroUsize;
use std::sync::Arc;

use peridot_command_object::{RangedBuffer, StandardMesh};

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

pub async fn game_main<'q>(e: &mut peridot::Engine<'q, impl peridot::NativeLinker>) {
    let screen_size = e.back_buffer_size();

    let (bgm,): (PreloadedPlayableWav,) =
        futures_util::try_join!(e.load_async("bgm")).expect("asset loading");

    // TODO: streamingなassetが複数ある時に相性が悪い どうしたものか
    let bgm = Arc::new(RwLock::new(bgm));
    e.audio_mixer().write().add_process(bgm.clone());
    e.audio_mixer().write().set_master_volume(0.5);

    let mut memory_manager = MemoryManager::new(e.graphics());
    let mut runtime_asset_manager = RuntimeAssetManager::new();
    let mut object_data_storage = ObjectDataStorage::new(e.graphics(), &mut memory_manager);
    let mut material_descriptor_storage = MaterialDescriptorStorage::new();
    let mut staging_scratch_buffer = StagingScratchBuffer::new(e.graphics());
    let mut descriptor_update_batcher = DescriptorUpdateBatcher::new();
    let mut render_pass_store = VulkanGfxRenderPassStore::new();
    let mut shader_pipeline_layout_storage = PipelineLayoutStorage::new();
    let mut pipeline_storage = VulkanGfxGraphicsPipelineStore::new();

    let plane_mesh = runtime_asset_manager.create(
        peridot::Primitive::uv_plane_centric_xy(1.0, 0.0),
        e,
        &mut memory_manager,
    );
    let mat = runtime_asset_manager
        .load::<peridot_material::MaterialAsset>("plane", e, &mut memory_manager)
        .expect("loading plane mat")
        .expect("missing plane mat");
    let smp = br::SamplerObject::new(e.graphics().device().clone(), &br::SamplerCreateInfo::new())
        .expect("Creating Sampler");

    let camera_object = object_data_storage.create_entity();
    object_data_storage.set_camera(
        camera_object,
        ProjectionMethod::Physical {
            focal_length: 30.0,
            sensor_size: peridot_math::Vector2(35.0, 24.0),
            screen_fitting: peridot_math::PhysicalScreenFitting::Shrink,
            lens_shift: peridot_math::Vector2(0.0, 0.0),
        },
        (1.0f32..10.0f32).into(),
        screen_size,
    );
    {
        let tf = object_data_storage.modify_transform(camera_object);
        tf.position = Vector3(-4.0, -1.0, -3.0);
        tf.rotation = tf.position.look_at(Vector3::ZERO, None);
    }

    let plane_object = object_data_storage.create_entity();
    *object_data_storage.modify_render_data(plane_object, &runtime_asset_manager) =
        Some(EntityRenderData {
            mesh: plane_mesh,
            material: mat,
            material_property_block: MaterialPropertyBlock::new(
                e.graphics(),
                mat,
                &runtime_asset_manager,
                &mut memory_manager,
                &mut material_descriptor_storage,
                &mut staging_scratch_buffer,
                &mut descriptor_update_batcher,
            ),
            order_override: None,
        });

    let mut update_cb =
        CommandBundle::new(&e.graphics(), CBSubmissionType::Graphics, 1).expect("Alloc UpdateCB");

    // defined by camera(graphic workflow)
    let renderpass = render_pass_store.query(
        VulkanGfxRenderPassShape {
            attachment_descriptions: vec![VulkanGfxRenderPassAttachmentDescription {
                format: e.back_buffer_format(),
                layout: e.requesting_back_buffer_layout().0.from_undefined(),
                load_op: br::LoadOp::Clear,
                store_op: br::StoreOp::Store,
                stencil_load_op: br::LoadOp::DontCare,
                stencil_store_op: br::StoreOp::DontCare,
            }],
            subpass_descriptions: vec![VulkanGfxRenderPassSubpassDescription {
                color_attachments: vec![br::AttachmentReference::new(
                    0,
                    br::ImageLayout::ColorAttachmentOpt,
                )],
                ..Default::default()
            }],
            subpass_dependencies: vec![VulkanGfxRenderPassSubpassDependency {
                src_pass: Some(0),
                dst_pass: None,
                src_access_mask: br::AccessFlags::COLOR_ATTACHMENT.write,
                dst_access_mask: br::AccessFlags::MEMORY.read,
                src_pipeline_stage_mask: br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                dst_pipeline_stage_mask: br::PipelineStageFlags::TOP_OF_PIPE,
            }],
        },
        e.graphics(),
    );
    let mut backbuffer_resources = e
        .iter_back_buffers()
        .map(|x| LocalImageView {
            handle: unsafe {
                br::vkfn_wrapper::create_image_view(
                    e.graphics().device().as_transparent_ref(),
                    &br::ImageViewCreateInfo::new(
                        &x,
                        br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
                        br::vk::VK_IMAGE_VIEW_TYPE_2D,
                        e.back_buffer_format(),
                    ),
                    None,
                )
                .expect("Failed to create backbuffer view")
            },
            device: e.graphics().device().clone(),
        })
        .collect::<Vec<_>>();
    let mut framebuffers = backbuffer_resources
        .iter()
        .map(|b| {
            br::FramebufferObject::new(
                e.graphics_device().clone(),
                &br::FramebufferCreateInfo::new(
                    &renderpass.object,
                    &[b.as_transparent_ref()],
                    screen_size.0,
                    screen_size.1,
                ),
            )
        })
        .collect::<Result<Vec<_>, _>>()
        .expect("Bind Framebuffer");

    let engine_parameters_descriptor_set_layout = br::DescriptorSetLayoutObject::new(
        e.graphics().device().clone(),
        &br::DescriptorSetLayoutCreateInfo::new(&[
            br::DescriptorType::UniformBufferDynamic.make_binding(0, 1)
        ]),
    )
    .expect("engine_parameters.descriptor_set_layout.create");
    let mut engine_params_descriptor_pool = br::DescriptorPoolObject::new(
        e.graphics().device().clone(),
        &br::DescriptorPoolCreateInfo::new(
            2,
            &[br::DescriptorType::UniformBufferDynamic.make_size(2)],
        ),
    )
    .expect("Create DescriptorPool");
    let [camera_params0, object_params0] = engine_params_descriptor_pool
        .alloc_array(&[
            engine_parameters_descriptor_set_layout.as_transparent_ref(),
            engine_parameters_descriptor_set_layout.as_transparent_ref(),
        ])
        .expect("Create main Descriptors");

    {
        let mut descriptor_writes = Vec::with_capacity(3);
        descriptor_writes.push(object_params0.binding_at(0).write(
            br::DescriptorContents::UniformBufferDynamic(vec![br::DescriptorBufferInfo::new(
                br::VkHandleRef::from_raw_ref(&object_data_storage.object_uniform_buffer[0].buffer),
                0..ObjectUniformBufferPage::BYTE_LENGTH_PER_PAGE as _,
            )]),
        ));
        descriptor_writes.push(camera_params0.binding_at(0).write(
            br::DescriptorContents::UniformBufferDynamic(vec![br::DescriptorBufferInfo::new(
                &object_data_storage.camera_parameter_manager.pages[0].buffer,
                0..GraphicDeviceCameraParameterBufferPage::BYTE_LENGTH as _,
            )]),
        ));

        e.graphics()
            .device()
            .update_descriptor_sets(&descriptor_writes, &[]);
    }

    let mut render_cb = CommandBundle::new(
        e.graphics(),
        CBSubmissionType::Graphics,
        e.back_buffer_count(),
    )
    .expect("Alloc RenderCB");
    let mut render_cb_valid = false;

    bgm.write().play();
    e.start_frame_drain();

    loop {
        match e.next_event().await {
            peridot::Event::Shutdown => break,
            peridot::Event::NextFrame => {
                let fd = match e.prepare_frame() {
                    Ok(fd) => fd,
                    Err(peridot::PrepareFrameError::FramebufferOutOfDate) => {
                        // resize and do nothing
                        let new_size = e.back_buffer_size();

                        e.wait_for_last_rendering_completion()
                            .expect("Failed to wait last render completion");

                        if render_cb_valid {
                            // invalidate render cb due to framebuffer recreation
                            unsafe {
                                render_cb.reset().expect("Resetting RenderCB");
                            }
                            render_cb_valid = false;
                        }
                        drop(framebuffers);
                        drop(backbuffer_resources);

                        e.resize_presenter_backbuffers(new_size);

                        backbuffer_resources = e
                            .iter_back_buffers()
                            .map(|x| LocalImageView {
                                handle: unsafe {
                                    br::vkfn_wrapper::create_image_view(
                                        e.graphics().device().as_transparent_ref(),
                                        &br::ImageViewCreateInfo::new(
                                            &x,
                                            br::ImageSubresourceRange::new(
                                                br::AspectMask::COLOR,
                                                0..1,
                                                0..1,
                                            ),
                                            br::vk::VK_IMAGE_VIEW_TYPE_2D,
                                            e.back_buffer_format(),
                                        ),
                                        None,
                                    )
                                    .expect("Failed to create backbuffer view")
                                },
                                device: e.graphics().device().clone(),
                            })
                            .collect();
                        framebuffers = backbuffer_resources
                            .iter()
                            .map(|b| {
                                br::FramebufferObject::new(
                                    e.graphics_device().clone(),
                                    &br::FramebufferCreateInfo::new(
                                        &renderpass.object,
                                        &[b.as_transparent_ref()],
                                        new_size.0,
                                        new_size.1,
                                    ),
                                )
                            })
                            .collect::<Result<Vec<_>, _>>()
                            .expect("Bind Framebuffers");

                        continue;
                    }
                };

                let dtsec = fd.delta_time.as_secs_f32();
                object_data_storage.modify_transform(plane_object).rotation *=
                    Quaternion::new((dtsec * 90.0).to_radians(), Vector3::up());

                // sync transform
                let sync_req = object_data_storage
                    .sync_graphic_device_data(&mut staging_scratch_buffer, &runtime_asset_manager);

                if sync_req.invalidate_render_commands {
                    if render_cb_valid {
                        unsafe {
                            render_cb.reset().expect("render_cb.reset");
                        }
                        render_cb_valid = false;
                    }
                }

                if descriptor_update_batcher.write_queued > 0 {
                    let mut writes = Vec::with_capacity(descriptor_update_batcher.write_queued);
                    for &e in sync_req.descriptor_update_required_entities.iter() {
                        object_data_storage
                            .get_render_data(e)
                            .as_ref()
                            .expect("no render data?")
                            .material_property_block
                            .store_actual_descriptor_updates(
                                writes.spare_capacity_mut(),
                                &runtime_asset_manager,
                                &smp,
                            );
                    }

                    if render_cb_valid {
                        // invalidate render commands due to descriptor update
                        // TODO: support update-after-bind flag?
                        unsafe {
                            render_cb.reset().expect("render_cb.reset");
                        }
                        render_cb_valid = false;
                    }

                    unsafe {
                        writes.set_len(descriptor_update_batcher.write_queued);
                    }
                    e.graphics().device().update_descriptor_sets(&writes, &[]);

                    descriptor_update_batcher.clear();
                    for e in sync_req.descriptor_update_required_entities {
                        object_data_storage
                            .get_render_data_mut(e)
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
                            br::VkHandleRef::from_raw_ref(&staging_scratch_buffer.pages[0].buffer),
                            br::VkHandleRef::from_raw_ref(
                                &object_data_storage.object_uniform_buffer[0].buffer,
                            ),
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
                        mem_barrier_out_stages |= br::PipelineStageFlags::VERTEX_SHADER
                            | br::PipelineStageFlags::FRAGMENT_SHADER;
                    }
                    if !sync_req.camera_uniform_copies.is_empty() {
                        rec = rec.copy_buffer(
                            br::VkHandleRef::from_raw_ref(&staging_scratch_buffer.pages[0].buffer),
                            &object_data_storage.camera_parameter_manager.pages[0].buffer,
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
                    for (e, cs) in sync_req.entity_render_data_uniform_copies {
                        let rd = object_data_storage
                            .get_render_data(e)
                            .as_ref()
                            .expect("no render data");

                        rec = rec.copy_buffer(
                            br::VkHandleRef::from_raw_ref(&staging_scratch_buffer.pages[0].buffer),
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
                        mem_barrier_out_stages |= br::PipelineStageFlags::VERTEX_SHADER
                            | br::PipelineStageFlags::FRAGMENT_SHADER;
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
                staging_scratch_buffer.clear();

                if !render_cb_valid {
                    eprintln!(
                        "ordered render entities: {:?}",
                        object_data_storage.ordered_render_entities
                    );

                    let mut main_camera_graphic_workflow =
                        GraphicWorkflowBuilder::new(TextureResourceDescriptor {
                            width: object_data_storage
                                .get_camera(camera_object)
                                .expect("no camera")
                                .output_size
                                .0,
                            height: object_data_storage
                                .get_camera(camera_object)
                                .expect("no camera")
                                .output_size
                                .1,
                            depth: 1,
                            format: match e.back_buffer_format() {
                                x if x == br::vk::VK_FORMAT_R8G8B8A8_UNORM => {
                                    peridot::PixelFormat::RGBA32
                                }
                                x if x == br::vk::VK_FORMAT_R8G8B8A8_SRGB => {
                                    peridot::PixelFormat::RGBA32_SRGB
                                }
                                x if x == br::vk::VK_FORMAT_B8G8R8A8_UNORM => {
                                    peridot::PixelFormat::BGRA32
                                }
                                x if x == br::vk::VK_FORMAT_B8G8R8A8_SRGB => {
                                    peridot::PixelFormat::BGRA32_SRGB
                                }
                                _ => unimplemented!(),
                            },
                        });
                    ObjectStorageRenderWorkflow::new(
                        &mut main_camera_graphic_workflow,
                        &object_data_storage,
                    );
                    // TODO: build commands and render passes from workflow builder
                    drop(main_camera_graphic_workflow);

                    #[allow(unused_variables)]
                    for (n, (mut cb, fb)) in render_cb.iter_mut().zip(&framebuffers).enumerate() {
                        #[cfg(feature = "debug")]
                        e.graphics()
                            .device()
                            .set_object_name(
                                &cb,
                                &std::ffi::CString::new(format!("Primary Render Commands #{n}"))
                                    .expect("invalid sequence?"),
                            )
                            .expect("Failed to set render cb name");

                        let mut rec = unsafe {
                            cb.begin(&br::CommandBufferBeginInfo::new())
                                .expect("render_cb.begin")
                        };

                        rec = rec.begin_render_pass(
                            &br::RenderPassBeginInfo::new(
                                &renderpass,
                                fb,
                                br::Extent2D::from(screen_size).into_rect(br::Offset2D::ZERO),
                                &[br::ClearValue::color([0.0; 4])],
                            ),
                            br::SubpassContents::Inline,
                        );

                        // TODO: batching / minimize state changes
                        for (_, xs) in &object_data_storage.ordered_render_entities {
                            for &entity in xs {
                                let Some(rd) = object_data_storage.get_render_data(entity).as_ref()
                                else {
                                    continue;
                                };

                                let mat_ref = runtime_asset_manager
                                    .get_typed(&rd.material)
                                    .expect("invalid material ref");
                                let shader_ref = runtime_asset_manager
                                    .get_typed(&mat_ref.shader)
                                    .expect("invalid shader ref");
                                let gp = pipeline_storage.query(
                                    rd.material,
                                    rd.mesh,
                                    object_data_storage
                                        .get_camera(camera_object)
                                        .expect("no camera?"),
                                    renderpass.subpass(0),
                                    e.graphics(),
                                    &runtime_asset_manager,
                                    &engine_parameters_descriptor_set_layout,
                                    &mut material_descriptor_storage,
                                    &mut shader_pipeline_layout_storage,
                                );
                                let pl = shader_pipeline_layout_storage.query(
                                    mat_ref.shader,
                                    e.graphics(),
                                    &&engine_parameters_descriptor_set_layout,
                                    &runtime_asset_manager,
                                    &mut material_descriptor_storage,
                                );

                                let plane_mesh_ref = runtime_asset_manager
                                    .get_typed(&rd.mesh)
                                    .expect("invalid ref");
                                let plane_mesh = StandardMesh {
                                    vertex_buffers: plane_mesh_ref
                                        .vertex_streams
                                        .iter()
                                        .map(|s| {
                                            RangedBuffer::from_offset_length(
                                                &plane_mesh_ref.gfx_resource,
                                                s.buffer_offset as _,
                                                (s.buffer_stride * plane_mesh_ref.vertex_count)
                                                    as _,
                                            )
                                        })
                                        .collect(),
                                    vertex_count: plane_mesh_ref.vertex_count,
                                };

                                rec = rec
                                    .bind_pipeline(br::PipelineBindPoint::Graphics, &gp)
                                    .bind_descriptor_sets(
                                        br::PipelineBindPoint::Graphics,
                                        &pl,
                                        0,
                                        &[camera_params0, object_params0],
                                        &[0, 0],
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
                        rec.end().expect("render_cb.end");
                    }

                    render_cb_valid = true;
                }

                let update_batch = if should_update {
                    let mut batch = peridot::SubmissionBatchBuilder::new();
                    batch.add_command_buffers([update_cb.nth_transparent_ref(0)]);
                    Some(batch)
                } else {
                    None
                };
                let mut render_batch = peridot::SubmissionBatchBuilder::new();
                render_batch
                    .add_command_buffers([render_cb.nth_transparent_ref(fd.backbuffer_index as _)]);
                e.do_render(fd.backbuffer_index, update_batch, render_batch)
                    .expect("Failed to present");
            }
            peridot::Event::Resize(new_size) => {
                e.wait_for_last_rendering_completion()
                    .expect("Failed to wait last render completion");

                if render_cb_valid {
                    // invalidate render cb due to framebuffer recreation
                    unsafe {
                        render_cb.reset().expect("Resetting RenderCB");
                    }
                    render_cb_valid = false;
                }
                drop(framebuffers);
                drop(backbuffer_resources);

                e.resize_presenter_backbuffers(new_size);

                backbuffer_resources = e
                    .iter_back_buffers()
                    .map(|x| LocalImageView {
                        handle: unsafe {
                            br::vkfn_wrapper::create_image_view(
                                e.graphics().device().as_transparent_ref(),
                                &br::ImageViewCreateInfo::new(
                                    &x,
                                    br::ImageSubresourceRange::new(
                                        br::AspectMask::COLOR,
                                        0..1,
                                        0..1,
                                    ),
                                    br::vk::VK_IMAGE_VIEW_TYPE_2D,
                                    e.back_buffer_format(),
                                ),
                                None,
                            )
                            .expect("Failed to create backbuffer view")
                        },
                        device: e.graphics().device().clone(),
                    })
                    .collect();
                framebuffers = backbuffer_resources
                    .iter()
                    .map(|b| {
                        br::FramebufferObject::new(
                            e.graphics_device().clone(),
                            &br::FramebufferCreateInfo::new(
                                &renderpass.object,
                                &[b.as_transparent_ref()],
                                new_size.0,
                                new_size.1,
                            ),
                        )
                    })
                    .collect::<Result<Vec<_>, _>>()
                    .expect("Bind Framebuffers");
            }
        }
    }

    unsafe {
        e.graphics_device().wait().expect("Failed to wait for work");
        staging_scratch_buffer.drop(e.graphics());
        material_descriptor_storage.drop(e.graphics());
        object_data_storage.drop(e.graphics());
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
        gfx: &peridot::Graphics,
    ) -> &PeridotVulkanGfxNativeRenderPass {
        self.render_pass_by_shape
            .entry(shape)
            .or_insert_with_key(|shape| {
                let object = br::RenderPassObject::new(
                    gfx.device().clone(),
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

pub struct PipelineLayoutStorage {
    pub pipeline_layout_for_shader: HashMap<
        TypedAssetResourceHandle<RuntimeShader>,
        br::PipelineLayoutObject<peridot::VulkanGfx>,
    >,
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
        gfx: &peridot::Graphics,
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
                    gfx.device().clone(),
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
        gfx: &peridot::Graphics,
        asset_mgr: &RuntimeAssetManager,
        engine_parameters_descriptor_set_layout: &(
             impl br::VkHandle<Handle = br::vk::VkDescriptorSetLayout> + ?Sized
         ),
        material_descriptor_storage: &mut MaterialDescriptorStorage,
        shader_pipeline_layout_storage: &mut PipelineLayoutStorage,
    ) -> &br::PipelineObject<peridot::VulkanGfx> {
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
                if (*sink).bound_rt_size.width == camera.output_size.0
                    && (*sink).bound_rt_size.height == camera.output_size.1
                {
                    // same size
                    return &(*sink).object;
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
                    .device()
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
                &(*sink).object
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
                    .device()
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

pub struct EntityData {
    pub graphic_device_uniform_offset: Option<usize>,
    pub transform: TransformHandle,
    pub render_data: Option<EntityRenderData>,
    pub camera: Option<CameraHandle>,
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct EntityHandle(NonZeroUsize);

pub struct TransformData {
    bound_entity: EntityHandle,
    parent: Option<TransformHandle>,
    pub position: Vector3F32,
    pub rotation: QuaternionF32,
    pub scale: Vector3F32,
}
impl TransformData {
    pub fn build_matrix(&self) -> Matrix4F32 {
        Matrix4::trs(self.position, self.rotation, self.scale)
    }
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct TransformHandle(NonZeroUsize);

pub struct EntityRenderData {
    pub mesh: TypedAssetResourceHandle<RuntimeMesh>,
    pub material: TypedAssetResourceHandle<RuntimeMaterial>,
    pub material_property_block: MaterialPropertyBlock,
    pub order_override: Option<i32>,
}

pub struct CameraData {
    pub bound_entity: EntityHandle,
    pub projection_method: peridot_math::ProjectionMethod,
    pub depth_range: core::range::Range<f32>,
    pub output_size: peridot_math::Vector2<u32>,
    pub graphic_device_camera_data_slot_index: Option<usize>,
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct CameraHandle(NonZeroUsize);

pub struct ObjectUniformBufferPage {
    pub buffer: br::vk::VkBuffer,
    pub mem: br::vk::VkDeviceMemory,
    pub top_free_slot: usize,
}
impl ObjectUniformBufferPage {
    const ELEMENT_COUNT_IN_PAGE: usize = 1024;
    pub const BYTE_LENGTH_PER_PAGE: usize =
        Self::ELEMENT_COUNT_IN_PAGE * size_of::<ObjectParameters>();

    pub unsafe fn drop(self, gfx: &peridot::Graphics) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.mem),
                None,
            );
        }
    }

    pub fn new(gfx: &peridot::Graphics) -> Self {
        let mut buffer = br::BufferObject::new(
            gfx.device(),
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
            gfx.device(),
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

    pub fn allocate(&mut self) -> usize {
        if self.top_free_slot >= Self::ELEMENT_COUNT_IN_PAGE {
            todo!("expand pool");
        }

        self.top_free_slot += 1;
        (self.top_free_slot - 1) * size_of::<ObjectParameters>()
    }
}

pub struct MaterialDescriptorStorage {
    pub pool_by_bindings:
        HashMap<Vec<RuntimeShaderMaterialVkDescriptorSlot>, MaterialDescriptorPool>,
}
impl MaterialDescriptorStorage {
    pub unsafe fn drop(mut self, gfx: &peridot::Graphics) {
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
        gfx: &peridot::Graphics,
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

    pub unsafe fn drop(self, gfx: &peridot::Graphics) {
        unsafe {
            br::vkfn_wrapper::destroy_descriptor_pool(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pool),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.set_layout),
                None,
            );
        }
    }

    pub fn new(
        gfx: &peridot::Graphics,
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
            gfx.device().clone(),
            &br::DescriptorSetLayoutCreateInfo::new(&layout_bindings),
        )
        .expect("set_layout.create");
        let pool = br::DescriptorPoolObject::new(
            gfx.device().clone(),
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

    pub fn try_alloc(&mut self, gfx: &peridot::Graphics) -> Option<br::DescriptorSet> {
        if self.used >= Self::MAX_SETS_PER_PAGE {
            return None;
        }

        let mut set = [core::mem::MaybeUninit::uninit()];
        unsafe {
            br::vkfn_wrapper::allocate_descriptor_sets(
                gfx.device().as_transparent_ref(),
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

pub struct MaterialPropertyBlock {
    source_mat: TypedAssetResourceHandle<RuntimeMaterial>,
    pub descriptor_sets: Vec<br::DescriptorSet>,
    pub uniform_buffer: peridot_memory_manager::Buffer,
    pub property_overrides:
        HashMap<String, peridot_material::MaterialPropertySlot<AssetResourceHandle>>,
    pub dirty_uniform_property_staging_offset: HashMap<String, (usize, br::DeviceSize, usize)>,
    pub dirty_tex2d_property_write_batch_offset: HashMap<String, (usize, u32, u32)>,
}
impl MaterialPropertyBlock {
    pub fn new(
        gfx: &peridot::Graphics,
        source_mat: TypedAssetResourceHandle<RuntimeMaterial>,
        asset_mgr: &RuntimeAssetManager,
        mm: &mut peridot_memory_manager::MemoryManager,
        desc_storage: &mut MaterialDescriptorStorage,
        staging_buffer: &mut StagingScratchBuffer,
        descriptor_update_batcher: &mut DescriptorUpdateBatcher,
    ) -> Self {
        let source_mat_handle = source_mat;
        let source_mat = asset_mgr.get_typed(&source_mat).expect("invalid mat ref");
        let source_shader = asset_mgr
            .get_typed(&source_mat.shader)
            .expect("invalid shader ref");

        let descriptor_sets = source_shader
            .material_vk_descriptor_slots_per_set
            .iter()
            .map(|bindings| {
                let dest_storage = desc_storage.query_pool(bindings.clone(), gfx);
                dest_storage
                    .try_alloc(gfx)
                    .expect("descriptor pool starving")
            })
            .collect::<Vec<_>>();
        let uniform_buffer = mm
            .allocate_device_local_buffer(
                gfx,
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
        gfx.device().update_descriptor_sets(&descriptor_writes, &[]);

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
                peridot_shader::asset::AssetInputVariableType::Float => match *prop_value {
                    peridot_material::MaterialPropertySlot::Float(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                staging_buffer.push_data(v),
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
                peridot_shader::asset::AssetInputVariableType::Float2 => match *prop_value {
                    peridot_material::MaterialPropertySlot::Float2(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                staging_buffer.push_data(v),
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
                peridot_shader::asset::AssetInputVariableType::Float3 => match *prop_value {
                    peridot_material::MaterialPropertySlot::Float3(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                staging_buffer.push_data(v),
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
                peridot_shader::asset::AssetInputVariableType::Float4 => match *prop_value {
                    peridot_material::MaterialPropertySlot::Float4(v) => {
                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                staging_buffer.push_data(v),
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
                peridot_shader::asset::AssetInputVariableType::Float4x4 => match prop_value {
                    peridot_material::MaterialPropertySlot::Float4x4(v) => {
                        let size = size_of_val(v);

                        dirty_uniform_property_staging_offset.insert(
                            material_property_name.clone(),
                            (
                                staging_buffer.push_data(v.clone()),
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
                peridot_shader::asset::AssetInputVariableType::Texture2D => match prop_value {
                    peridot_material::MaterialPropertySlot::Texture2D(_) => {
                        dirty_tex2d_property_write_batch_offset.insert(
                            material_property_name.clone(),
                            (
                                descriptor_update_batcher.queue_write(),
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
        sampler: &'d (impl br::VkHandle<Handle = br::vk::VkSampler> + ?Sized),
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
                    write_set[o].write(
                        self.descriptor_sets[set as usize]
                            .binding_at(binding)
                            .write(br::DescriptorContents::CombinedImageSampler(vec![
                                br::DescriptorImageInfo::new(
                                    &asset_mgr
                                        .get_of::<RuntimeTexture2D>(r)
                                        .expect("invalid tex ref")
                                        .gfx_resource,
                                    br::ImageLayout::ShaderReadOnlyOpt,
                                )
                                .with_sampler(sampler),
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

pub struct ObjectDataStorage {
    pub entities: Vec<EntityData>,
    pub transforms: Vec<TransformData>,
    pub dirty_transform_handles: HashSet<TransformHandle>,
    pub cameras: Vec<CameraData>,
    pub dirty_camera_handles: HashSet<CameraHandle>,
    pub object_uniform_buffer: Vec<ObjectUniformBufferPage>,
    pub camera_parameter_manager: GraphicDeviceCameraParameterManager,
    pub dirty_render_data: HashMap<EntityHandle, Option<i32>>,
    pub ordered_render_entities: BTreeMap<i32, HashSet<EntityHandle>>,
    pub dirty_ordered_render_entities: bool,
}
impl ObjectDataStorage {
    pub unsafe fn drop(self, gfx: &peridot::Graphics) {
        for x in self.object_uniform_buffer {
            unsafe {
                x.drop(gfx);
            }
        }
    }

    pub fn new(gfx: &peridot::Graphics, mm: &mut peridot_memory_manager::MemoryManager) -> Self {
        let mut object_uniform_buffer = Vec::new();
        object_uniform_buffer.push(ObjectUniformBufferPage::new(gfx));

        Self {
            entities: Vec::with_capacity(1024),
            transforms: Vec::with_capacity(1024),
            dirty_transform_handles: HashSet::new(),
            cameras: Vec::with_capacity(8),
            dirty_camera_handles: HashSet::new(),
            object_uniform_buffer,
            camera_parameter_manager: GraphicDeviceCameraParameterManager::new(gfx, mm),
            dirty_render_data: HashMap::new(),
            ordered_render_entities: BTreeMap::new(),
            dirty_ordered_render_entities: true,
        }
    }

    pub fn create_entity(&mut self) -> EntityHandle {
        let entity_handle =
            EntityHandle(unsafe { NonZeroUsize::new_unchecked(self.entities.len() + 1) });
        let transform_handle =
            TransformHandle(unsafe { NonZeroUsize::new_unchecked(self.transforms.len() + 1) });
        self.transforms.push(TransformData {
            bound_entity: entity_handle,
            parent: None,
            position: Vector3::ZERO,
            rotation: Quaternion::ONE,
            scale: Vector3::ONE,
        });
        self.entities.push(EntityData {
            graphic_device_uniform_offset: None,
            transform: transform_handle,
            render_data: None,
            camera: None,
        });

        // should update for newly-created objects
        self.dirty_transform_handles.insert(transform_handle);

        entity_handle
    }

    pub fn get_transform(&self, entity: EntityHandle) -> &TransformData {
        &self.transforms[self.entities[entity.0.get() - 1].transform.0.get() - 1]
    }

    pub fn modify_transform(&mut self, entity: EntityHandle) -> &mut TransformData {
        let t = self.entities[entity.0.get() - 1].transform;

        self.dirty_transform_handles.insert(t);
        &mut self.transforms[t.0.get() - 1]
    }

    pub fn get_render_data(&self, entity: EntityHandle) -> &Option<EntityRenderData> {
        &self.entities[entity.0.get() - 1].render_data
    }

    pub fn get_render_data_mut(&mut self, entity: EntityHandle) -> &mut Option<EntityRenderData> {
        &mut self.entities[entity.0.get() - 1].render_data
    }

    pub fn modify_render_data(
        &mut self,
        entity: EntityHandle,
        asset_mgr: &RuntimeAssetManager,
    ) -> &mut Option<EntityRenderData> {
        self.dirty_render_data.entry(entity).or_insert_with(|| {
            self.entities[entity.0.get() - 1]
                .render_data
                .as_ref()
                .map(|rd| {
                    rd.order_override.unwrap_or_else(|| {
                        asset_mgr
                            .get_typed(
                                &asset_mgr
                                    .get_typed(&rd.material)
                                    .expect("invalid material ref")
                                    .shader,
                            )
                            .expect("invalid shader ref")
                            .asset
                            .render_order
                    })
                })
        });

        &mut self.entities[entity.0.get() - 1].render_data
    }

    pub fn set_camera(
        &mut self,
        entity: EntityHandle,
        projection_method: peridot_math::ProjectionMethod,
        depth_range: core::range::Range<f32>,
        output_size: peridot_math::Vector2<u32>,
    ) {
        match self.entities[entity.0.get() - 1].camera {
            Some(c) => {
                self.cameras[c.0.get() - 1].projection_method = projection_method;
                self.cameras[c.0.get() - 1].depth_range = depth_range;
                self.dirty_camera_handles.insert(c);
            }
            None => {
                // new camera
                self.cameras.push(CameraData {
                    bound_entity: entity,
                    projection_method,
                    depth_range,
                    output_size,
                    graphic_device_camera_data_slot_index: None,
                });
                let camera_handle =
                    CameraHandle(unsafe { NonZeroUsize::new_unchecked(self.cameras.len()) });
                self.entities[entity.0.get() - 1].camera = Some(camera_handle);
                self.dirty_camera_handles.insert(camera_handle);
            }
        }
    }

    pub fn get_camera(&self, entity: EntityHandle) -> Option<&CameraData> {
        self.entities[entity.0.get() - 1]
            .camera
            .map(|x| &self.cameras[x.0.get() - 1])
    }

    pub fn sync_graphic_device_data(
        &mut self,
        staging_scratch_buffer: &mut StagingScratchBuffer,
        asset_mgr: &RuntimeAssetManager,
    ) -> SyncGraphicDeviceData {
        let mut extreq = SyncGraphicDeviceData {
            object_uniform_copies: Vec::new(),
            camera_uniform_copies: Vec::new(),
            entity_render_data_uniform_copies: Vec::new(),
            descriptor_update_required_entities: Vec::new(),
            invalidate_render_commands: false,
        };

        // TODO: 親子関係を洗い出して、親から処理する必要がある
        for t in self.dirty_transform_handles.drain() {
            let transform = &self.transforms[t.0.get() - 1];

            if let Some(h) = self.entities[transform.bound_entity.0.get() - 1].camera {
                // update camera data(transform changed)
                self.dirty_camera_handles.insert(h);
            }

            if let Some(_) = self.entities[transform.bound_entity.0.get() - 1].render_data {
                let uniform_offset = *self.entities[transform.bound_entity.0.get() - 1]
                    .graphic_device_uniform_offset
                    .get_or_insert_with(|| self.object_uniform_buffer[0].allocate());
                let staging_offset = staging_scratch_buffer.push_data(ObjectParameters {
                    transform_matrix: transform.build_matrix(),
                });
                extreq.object_uniform_copies.push((
                    uniform_offset,
                    staging_offset,
                    size_of::<ObjectParameters>(),
                ));
            }
        }

        for c in self.dirty_camera_handles.drain() {
            let camera = &mut self.cameras[c.0.get() - 1];
            let transform = &self.transforms[self.entities[camera.bound_entity.0.get() - 1]
                .transform
                .0
                .get()
                - 1];

            let uniform_offset = *camera
                .graphic_device_camera_data_slot_index
                .get_or_insert_with(|| self.camera_parameter_manager.alloc());
            let staging_offset = staging_scratch_buffer.push_data(CameraParameters {
                view_projection_matrix: peridot_math::Camera {
                    projection: Some(camera.projection_method.clone()),
                    depth_range: camera.depth_range.into(),
                    position: transform.position,
                    rotation: transform.rotation,
                }
                .view_projection_matrix(camera.output_size.0 as f32 / camera.output_size.1 as f32),
            });
            extreq
                .camera_uniform_copies
                .push((uniform_offset, staging_offset));
        }

        for (e, org_order) in self.dirty_render_data.drain() {
            match (org_order, &self.entities[e.0.get() - 1].render_data) {
                (None, None) => { /* nop(no changes?) */ }
                (Some(ord), None) => {
                    // removed
                    let should_remove = if let Some(d) = self.ordered_render_entities.get_mut(&ord)
                    {
                        d.remove(&e);
                        d.is_empty()
                    } else {
                        false
                    };
                    if should_remove {
                        self.ordered_render_entities.remove(&ord);
                    }
                    self.dirty_ordered_render_entities = true;
                }
                (None, Some(rd)) => {
                    // added
                    self.ordered_render_entities
                        .entry(rd.order_override.unwrap_or_else(|| {
                            asset_mgr
                                .get_typed(
                                    &asset_mgr
                                        .get_typed(&rd.material)
                                        .expect("invalid material ref")
                                        .shader,
                                )
                                .expect("invalid shader ref")
                                .asset
                                .render_order
                        }))
                        .or_insert_with(HashSet::new)
                        .insert(e);
                    self.dirty_ordered_render_entities = true;
                }
                (Some(ord), Some(rd)) => {
                    // maybe reorder
                    let new_ord = rd.order_override.unwrap_or_else(|| {
                        asset_mgr
                            .get_typed(
                                &asset_mgr
                                    .get_typed(&rd.material)
                                    .expect("invalid material ref")
                                    .shader,
                            )
                            .expect("invalid shader ref")
                            .asset
                            .render_order
                    });
                    if ord != new_ord {
                        // reorder
                        let should_remove =
                            if let Some(d) = self.ordered_render_entities.get_mut(&ord) {
                                d.remove(&e);
                                d.is_empty()
                            } else {
                                false
                            };
                        if should_remove {
                            self.ordered_render_entities.remove(&ord);
                        }
                        self.ordered_render_entities
                            .entry(new_ord)
                            .or_insert_with(HashSet::new)
                            .insert(e);

                        self.dirty_ordered_render_entities = true;
                    }
                }
            }

            let render_data_uniform_copies = self.entities[e.0.get() - 1]
                .render_data
                .iter_mut()
                .flat_map(|rd| {
                    rd.material_property_block
                        .dirty_uniform_property_staging_offset
                        .drain()
                        .map(|(_, (so, r#do, size))| (so, r#do, size))
                })
                .collect::<Vec<_>>();
            if !render_data_uniform_copies.is_empty() {
                extreq
                    .entity_render_data_uniform_copies
                    .push((e, render_data_uniform_copies));
            }

            if self.entities[e.0.get() - 1]
                .render_data
                .as_ref()
                .is_some_and(|x| {
                    !x.material_property_block
                        .dirty_tex2d_property_write_batch_offset
                        .is_empty()
                })
            {
                extreq.descriptor_update_required_entities.push(e);
            }
        }

        if core::mem::replace(&mut self.dirty_ordered_render_entities, false) {
            extreq.invalidate_render_commands = true;
        }

        extreq
    }
}

pub struct SyncGraphicDeviceData {
    pub object_uniform_copies: Vec<(usize, usize, usize)>,
    pub camera_uniform_copies: Vec<(usize, usize)>,
    pub entity_render_data_uniform_copies: Vec<(EntityHandle, Vec<(usize, br::DeviceSize, usize)>)>,
    pub descriptor_update_required_entities: Vec<EntityHandle>,
    pub invalidate_render_commands: bool,
}

pub struct GraphicDeviceCameraParameterBufferPage {
    buffer: peridot_memory_manager::Buffer,
}
impl GraphicDeviceCameraParameterBufferPage {
    const MAX_SLOT: usize = 64;
    const BYTE_LENGTH: usize = Self::MAX_SLOT * size_of::<CameraParameters>();
    const _CONST_ASSERT: () = const { assert!(Self::MAX_SLOT.is_power_of_two()) };

    pub fn new(gfx: &peridot::Graphics, mm: &mut peridot_memory_manager::MemoryManager) -> Self {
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
    pages: Vec<GraphicDeviceCameraParameterBufferPage>,
}
impl GraphicDeviceCameraParameterManager {
    pub fn new(gfx: &peridot::Graphics, mm: &mut peridot_memory_manager::MemoryManager) -> Self {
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
    buffer: br::vk::VkBuffer,
    mem: br::vk::VkDeviceMemory,
    is_coherent_memory: bool,
    mapped_ptr: *mut core::ffi::c_void,
    top: usize,
}
impl StagingScratchBufferPage {
    const BYTE_LENGTH_PER_PAGE: usize = 4 * 1024 * 1024;

    unsafe fn drop(self, gfx: &peridot::Graphics) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.device().as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.mem),
                None,
            );
        }
    }

    fn new(gfx: &peridot::Graphics) -> Self {
        let mut buffer = br::BufferObject::new(
            gfx.device(),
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
            gfx.device(),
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
    pages: Vec<StagingScratchBufferPage>,
}
impl StagingScratchBuffer {
    pub unsafe fn drop(self, gfx: &peridot::Graphics) {
        for x in self.pages {
            unsafe {
                x.drop(gfx);
            }
        }
    }

    pub fn new(gfx: &peridot::Graphics) -> Self {
        let mut pages = Vec::new();
        pages.push(StagingScratchBufferPage::new(gfx));

        Self { pages }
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

/// Peridot Graphic Workflow(API like RenderGraph)
pub struct GraphicWorkflowBuilder<'a> {
    texture_resources: Vec<TextureResourceDescriptor>,
    buffer_resources: Vec<BufferResourceDescriptor>,
    output_texture_desc: TextureResourceDescriptor,
    blocks: Vec<(
        Box<dyn GraphicWorkflowBlock + 'a>,
        GraphicWorkflowIODescriptor,
    )>,
}
impl<'a> GraphicWorkflowBuilder<'a> {
    pub fn new(output_texture_desc: TextureResourceDescriptor) -> Self {
        Self {
            texture_resources: Vec::new(),
            buffer_resources: Vec::new(),
            output_texture_desc,
            blocks: Vec::new(),
        }
    }

    pub fn add_block<B: GraphicWorkflowBlock + 'a>(
        &mut self,
        mut b: Box<B>,
        io_desc: GraphicWorkflowIODescriptor,
    ) -> GraphicWorkflowBlockHandle {
        let h = GraphicWorkflowBlockHandle(Box::as_mut_ptr(&mut b).cast());
        self.blocks.push((b, io_desc));

        h
    }

    pub fn create_texture(&mut self, desc: TextureResourceDescriptor) -> TextureResourceHandle {
        self.texture_resources.push(desc);
        TextureResourceHandle(unsafe { NonZeroUsize::new_unchecked(self.texture_resources.len()) })
    }

    pub fn create_buffer(&mut self, desc: BufferResourceDescriptor) -> BufferResourceHandle {
        self.buffer_resources.push(desc);
        BufferResourceHandle(unsafe { NonZeroUsize::new_unchecked(self.buffer_resources.len()) })
    }

    pub fn output_texture_desc(&self) -> &TextureResourceDescriptor {
        &self.output_texture_desc
    }
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TextureResourceHandle(NonZeroUsize);

#[derive(Clone)]
pub struct TextureResourceDescriptor {
    pub width: u32,
    pub height: u32,
    pub depth: u32,
    pub format: peridot::PixelFormat,
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BufferResourceHandle(NonZeroUsize);

pub struct BufferResourceDescriptor {
    pub byte_length: u64,
}

pub enum TextureResourceUsageFlags {
    Read,
    Write,
    ReadWrite,
    Sampled,
}

pub enum BufferResourceUsageFlags {
    Read,
    Write,
    ReadWrite,
}

pub enum RenderTargetTextureResourceLoadAction {
    DontCare,
    Clear,
    Load,
    /// 初回利用　かつ　Cameraが背景消去を要求していればClear、それ以外はLoad
    Auto,
}

pub enum RenderTargetTextureResourceStoreAction {
    DontCare,
    Store,
}

pub struct GraphicWorkflowIODescriptor {
    pub texture_usages: HashMap<TextureResourceHandle, TextureResourceUsageFlags>,
    pub buffer_usages: HashMap<BufferResourceHandle, BufferResourceUsageFlags>,
    pub render_targets: Vec<(
        TextureResourceHandle,
        RenderTargetTextureResourceLoadAction,
        RenderTargetTextureResourceStoreAction,
    )>,
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct GraphicWorkflowBlockHandle(*mut core::ffi::c_void);

pub trait GraphicWorkflowBlock {}

pub trait GraphicRenderWorkflowBlock: GraphicWorkflowBlock {
    fn populate_commands(&mut self, commands: &mut GraphicWorkflowRenderCommands);
}

pub struct ObjectStorageRenderWorkflow<'a> {
    object_data_storage: &'a ObjectDataStorage,
}
impl<'a> ObjectStorageRenderWorkflow<'a> {
    pub fn new(
        builder: &mut GraphicWorkflowBuilder<'a>,
        object_data_storage: &'a ObjectDataStorage,
    ) -> GraphicWorkflowBlockHandle {
        let rt = builder.create_texture(builder.output_texture_desc().clone());
        builder.add_block(
            Box::new(Self {
                object_data_storage,
            }),
            GraphicWorkflowIODescriptor {
                texture_usages: FromIterator::from_iter([]),
                buffer_usages: FromIterator::from_iter([]),
                render_targets: vec![(
                    rt,
                    RenderTargetTextureResourceLoadAction::Auto,
                    RenderTargetTextureResourceStoreAction::Store,
                )],
            },
        )
    }
}
impl GraphicWorkflowBlock for ObjectStorageRenderWorkflow<'_> {}
impl GraphicRenderWorkflowBlock for ObjectStorageRenderWorkflow<'_> {
    fn populate_commands(&mut self, commands: &mut GraphicWorkflowRenderCommands) {
        commands.push(GraphicWorkflowRenderCommand::DrawObjects {
            max_render_order: None,
        });
    }
}

pub struct GraphicWorkflowRenderCommands {
    commands: Vec<GraphicWorkflowRenderCommand>,
}
impl GraphicWorkflowRenderCommands {
    fn new() -> Self {
        Self {
            commands: Vec::new(),
        }
    }

    pub fn push(&mut self, cmd: GraphicWorkflowRenderCommand) {
        self.commands.push(cmd);
    }
}

pub enum GraphicWorkflowRenderCommand {
    DrawObjects { max_render_order: Option<i32> },
}
