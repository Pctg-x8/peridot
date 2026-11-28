use bedrock::{
    self as br, CommandBufferMut, DescriptorPoolMut, DeviceMemoryMut, MemoryBound, RenderPass,
    VkHandle,
};
use br::Device;
use parking_lot::RwLock;
use peridot::audio::PreloadedPlayableWav;
use peridot::math::{Camera, Matrix4, One, ProjectionMethod, Quaternion, Vector3};
use peridot::{CBSubmissionType, CommandBundle, SubpassDependencyTemplates, align2};
use peridot_math::{Matrix4F32, QuaternionF32, Vector3F32, Zero};
use peridot_memory_manager::MemoryManager;
use peridot_runtime_asset_manager::RuntimeAssetManager;
use peridot_shader::engine_params::{CameraParameters, ObjectParameters};
use std::collections::{HashMap, HashSet};
use std::num::NonZeroUsize;
use std::sync::Arc;

use peridot_command_object::{
    BeginRenderPass, BindGraphicsDescriptorSets, BindGraphicsPipeline, BufferUsage, EndRenderPass,
    GraphicsCommand, GraphicsCommandCombiner, PipelineBarrier, RangedBuffer, StandardMesh,
};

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
    let screen_aspect = screen_size.0 as f32 / screen_size.1 as f32;

    let (bgm,): (PreloadedPlayableWav,) =
        futures_util::try_join!(e.load_async("bgm")).expect("asset loading");

    // TODO: streamingなassetが複数ある時に相性が悪い どうしたものか
    let bgm = Arc::new(RwLock::new(bgm));
    e.audio_mixer().write().add_process(bgm.clone());
    e.audio_mixer().write().set_master_volume(0.5);

    let mut memory_manager = MemoryManager::new(e.graphics());
    let mut runtime_asset_manager = RuntimeAssetManager::new();
    let mut object_data_storage = ObjectDataStorage::new(e.graphics());
    let mut staging_scratch_buffer = StagingScratchBuffer::new(e.graphics());

    let plane_mesh = peridot::Primitive::uv_plane_centric_xy(1.0, 0.0);
    let mut cam = Camera {
        projection: Some(ProjectionMethod::Physical {
            focal_length: 30.0,
            sensor_size: peridot::math::Vector2(35.0, 24.0),
            screen_fitting: peridot::math::PhysicalScreenFitting::Shrink,
            lens_shift: peridot::math::Vector2(0.0, 0.0),
        }),
        position: Vector3(-4.0, -1.0, -3.0),
        rotation: Quaternion::ONE,
        depth_range: 1.0..10.0,
    };
    cam.look_at(Vector3::ZERO, None);

    let plane_object = object_data_storage.create_entity();

    let mut prealloc = peridot::BufferPrealloc::new(e.graphics());
    let engine_uniform_camera_offset =
        prealloc.add(peridot::BufferContent::uniform::<CameraParameters>());
    let [vertex_buffer, engine_uniform_buffer] = memory_manager
        .allocate_device_local_buffer_array(
            e.graphics(),
            [
                br::BufferCreateInfo::new(
                    plane_mesh.byte_length() as _,
                    br::BufferUsage::VERTEX_BUFFER.transfer_dest(),
                ),
                prealloc
                    .build_desc()
                    .with_usage(br::BufferUsage::TRANSFER_DEST),
            ],
        )
        .expect("Failed to allocate buffers");
    let vertex_buffer = RangedBuffer::from(vertex_buffer);
    let engine_uniform_buffer = RangedBuffer::from(engine_uniform_buffer);
    #[cfg(feature = "debug")]
    e.graphics_device()
        .set_object_name(&vertex_buffer.0, c"Vertex Buffer")
        .expect("Failed to set object name");
    #[cfg(feature = "debug")]
    e.graphics_device()
        .set_object_name(&engine_uniform_buffer.0, c"Engine Uniform Buffer")
        .expect("Failed to set object name");

    let [vertex_buffer_stg, engine_uniform_buffer_stg] = memory_manager
        .allocate_upload_buffer_array(
            e.graphics(),
            [
                br::BufferCreateInfo::new(
                    vertex_buffer.byte_length() as _,
                    br::BufferUsage::TRANSFER_SRC,
                ),
                prealloc.build_desc_custom_usage(br::BufferUsage::TRANSFER_SRC),
            ],
        )
        .expect("Failed to allocate upload buffer");
    let mut vertex_buffer_stg = RangedBuffer::from(vertex_buffer_stg);
    let mut engine_uniform_buffer_stg = RangedBuffer::from(engine_uniform_buffer_stg);
    vertex_buffer_stg
        .0
        .clone_content_from_slice(&plane_mesh.vertices)
        .expect("Failed to set upload content");
    engine_uniform_buffer_stg
        .0
        .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| unsafe {
            p.ptr()
                .byte_add(engine_uniform_camera_offset as _)
                .cast()
                .write(CameraParameters {
                    view_projection_matrix: cam.view_projection_matrix(screen_aspect),
                });
        })
        .expect("Failed to write initial data");

    let pre_configure_awaiter = e
        .submit_commands_async(|r| {
            let [mut_uniform_in_barrier, mut_uniform_out_barrier] = engine_uniform_buffer_stg
                .make_ref()
                .usage_barrier3_switching(BufferUsage::HOST_RW, BufferUsage::TRANSFER_SRC);

            let in_barriers = PipelineBarrier::new()
                .with_barriers([
                    mut_uniform_in_barrier,
                    engine_uniform_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::UNUSED, BufferUsage::TRANSFER_DST),
                    vertex_buffer_stg
                        .make_ref()
                        .usage_barrier(BufferUsage::HOST_RW, BufferUsage::TRANSFER_SRC),
                    vertex_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::UNUSED, BufferUsage::TRANSFER_DST),
                ])
                .by_region();
            let out_barriers = PipelineBarrier::new()
                .with_barriers([
                    vertex_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::TRANSFER_DST, BufferUsage::VERTEX_BUFFER),
                    engine_uniform_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::TRANSFER_DST, BufferUsage::VERTEX_UNIFORM),
                    mut_uniform_out_barrier,
                ])
                .by_region();
            let init_vertex = vertex_buffer.byref_mirror_from(&vertex_buffer_stg);
            let init_engine_uniform =
                engine_uniform_buffer.byref_mirror_from(&engine_uniform_buffer_stg);
            let copies = (init_vertex, init_engine_uniform);

            copies.between(in_barriers, out_barriers).execute(r)
        })
        .expect("Failed to submit pre-configure commands");

    let mut update_cb =
        CommandBundle::new(&e.graphics(), CBSubmissionType::Graphics, 1).expect("Alloc UpdateCB");

    let back_buffer_attachment = e
        .back_buffer_attachment_desc()
        .color_memory_op(br::LoadOp::Clear, br::StoreOp::Store);
    let color_outputs = [br::AttachmentReference::new(
        0,
        br::ImageLayout::ColorAttachmentOpt,
    )];
    let color_render_subpass = br::SubpassDescription::new().color_attachments(&color_outputs, &[]);
    let renderpass = br::RenderPassObject::new(
        e.graphics().device().clone(),
        &br::RenderPassCreateInfo::new(
            &[back_buffer_attachment],
            &[color_render_subpass],
            &[SubpassDependencyTemplates::to_color_attachment_in(
                None, 0, true,
            )],
        ),
    )
    .expect("Create RenderPass");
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
                    &renderpass,
                    &[b.as_transparent_ref()],
                    screen_size.0,
                    screen_size.1,
                ),
            )
        })
        .collect::<Result<Vec<_>, _>>()
        .expect("Bind Framebuffer");

    pre_configure_awaiter
        .await
        .expect("Failed to pre-configure resources");

    let smp = br::SamplerObject::new(e.graphics().device().clone(), &br::SamplerCreateInfo::new())
        .expect("Creating Sampler");
    let mat = runtime_asset_manager
        .load::<peridot_material::MaterialAsset>("plane", e, &mut memory_manager)
        .expect("loading plane mat")
        .expect("missing plane mat");
    let mat_ref = runtime_asset_manager.get_typed(&mat).expect("invalid ref");
    println!(
        "{} {:?} {:?}",
        mat_ref.wireframed, mat_ref.culling, mat_ref.prim_order
    );
    let shader_ref = runtime_asset_manager
        .get_typed(&mat_ref.shader)
        .expect("invalid ref");

    let pl = br::PipelineLayoutObject::new(
        e.graphics().device().clone(),
        &br::PipelineLayoutCreateInfo::new(
            &shader_ref
                .descriptor_set_layouts
                .iter()
                .map(|x| x.as_transparent_ref())
                .collect::<Vec<_>>(),
            &[],
        ),
    )
    .expect("Create PipelineLayout");

    let sc = [br::Extent2D::from(screen_size).into_rect(br::Offset2D::ZERO)];
    let vp = [sc[0].make_viewport(0.0..1.0)];
    // depending shader and render-target form
    let attachment_color_blend_states = [shader_ref.pipeline_color_blend_attachment_state(0)];
    let pipeline_color_blend_state =
        shader_ref.pipeline_color_blend_state(&attachment_color_blend_states);

    let [gp] = e
        .graphics()
        .device()
        .new_graphics_pipeline_array(
            &[br::GraphicsPipelineCreateInfo::new(
                &pl,
                renderpass.subpass(0),
                &shader_ref.pipeline_shader_stages().collect::<Vec<_>>(),
                &br::PipelineVertexInputStateCreateInfo::new(
                    &[br::VertexInputBindingDescription::per_vertex_typed::<
                        peridot::VertexUV,
                    >(0)],
                    &[
                        br::VertexInputAttributeDescription(
                            br::vk::VkVertexInputAttributeDescription {
                                binding: 0,
                                location: shader_ref
                                    .vertex_input_semantic_to_location(
                                        &peridot::VertexInputSemantic::Position(0),
                                    )
                                    .expect("no position input"),
                                format: br::vk::VK_FORMAT_R32G32B32A32_SFLOAT,
                                offset: core::mem::offset_of!(peridot::VertexUV, pos) as _,
                            },
                        ),
                        br::VertexInputAttributeDescription(
                            br::vk::VkVertexInputAttributeDescription {
                                binding: 0,
                                location: shader_ref
                                    .vertex_input_semantic_to_location(
                                        &peridot::VertexInputSemantic::Texcoord(0),
                                    )
                                    .expect("no texcoord input"),
                                format: br::vk::VK_FORMAT_R32G32B32A32_SFLOAT,
                                offset: core::mem::offset_of!(peridot::VertexUV, uv) as _,
                            },
                        ),
                    ],
                ),
                &br::PipelineInputAssemblyStateCreateInfo::new(
                    br::PrimitiveTopology::TriangleStrip,
                ),
                &br::PipelineViewportStateCreateInfo::new_array(&vp, &sc),
                &mat_ref.vk_pipeline_rasterization_state(),
                &pipeline_color_blend_state,
            )
            .set_multisample_state(&br::PipelineMultisampleStateCreateInfo::new())],
            None::<&br::PipelineCacheObject<peridot::DeviceObject>>,
        )
        .expect("Create GraphicsPipeline");
    let gp = gp.clone_parent();
    #[cfg(feature = "debug")]
    e.graphics_device()
        .set_object_name(&gp, c"Main Pipeline")
        .expect("Failed to set pipeline name");

    let mut descriptor_pool = br::DescriptorPoolObject::new(
        e.graphics().device().clone(),
        &br::DescriptorPoolCreateInfo::new(
            shader_ref.descriptor_set_layouts.len() as _,
            &[
                br::DescriptorType::CombinedImageSampler.make_size(
                    shader_ref
                        .descriptor_pool_size_per_set
                        .iter()
                        .map(|x| x.combined_image_sampler)
                        .sum::<u32>(),
                ),
                br::DescriptorType::UniformBuffer.make_size(
                    shader_ref
                        .descriptor_pool_size_per_set
                        .iter()
                        .map(|x| x.uniform_buffer)
                        .sum::<u32>(),
                ),
                br::DescriptorType::UniformBufferDynamic.make_size(
                    shader_ref
                        .descriptor_pool_size_per_set
                        .iter()
                        .map(|x| x.uniform_buffer_dynamic)
                        .sum::<u32>(),
                ),
            ],
        ),
    )
    .expect("Create DescriptorPool");
    let descriptors = descriptor_pool
        .alloc(
            &shader_ref
                .descriptor_set_layouts
                .iter()
                .map(|x| x.as_transparent_ref())
                .collect::<Vec<_>>(),
        )
        .expect("Create main Descriptors");

    // TODO: manage in material resource
    let material_uniform_buffer = RangedBuffer::from(
        memory_manager
            .allocate_device_local_buffer(
                e.graphics(),
                br::BufferCreateInfo::new(
                    shader_ref.material_uniform_buffer_size,
                    br::BufferUsage::UNIFORM_BUFFER | br::BufferUsage::TRANSFER_DEST,
                ),
            )
            .expect("alloc material uniform buffer"),
    );
    let mut material_uniform_staging_buffer = RangedBuffer::from(
        memory_manager
            .allocate_upload_buffer(
                e.graphics(),
                br::BufferCreateInfo::new(
                    shader_ref.material_uniform_buffer_size,
                    br::BufferUsage::TRANSFER_SRC,
                ),
            )
            .expect("alloc material uniform staging buffer"),
    );

    // TODO: split material property setting
    material_uniform_staging_buffer
        .0
        .guard_map(peridot_memory_manager::BufferMapMode::Write, |p| unsafe {
            let value_offset = shader_ref
                .uniform_buffer_offset_for_material_property("materialProperties.colorTint")
                .expect("no buffer offset for property?");

            p.ptr().byte_add(value_offset as _).cast().write(
                match mat_ref.properties.map["material-properties.color-tint"] {
                    peridot_material::MaterialPropertySlot::Float4(v) => v,
                    _ => panic!("invalid slot registered"),
                },
            )
        })
        .expect("Failed to write material uniform initial value");
    let material_sync_awaiter = e
        .submit_commands_async(|r| {
            let [stg_in_barrier, stg_out_barrier] = material_uniform_staging_buffer
                .make_ref()
                .usage_barrier3_switching(BufferUsage::HOST_RW, BufferUsage::TRANSFER_SRC);

            let in_barriers = PipelineBarrier::new()
                .with_barriers([
                    stg_in_barrier,
                    material_uniform_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::UNUSED, BufferUsage::TRANSFER_DST),
                ])
                .by_region();
            let out_barriers = PipelineBarrier::new()
                .with_barriers([
                    material_uniform_buffer
                        .make_ref()
                        .usage_barrier(BufferUsage::TRANSFER_DST, BufferUsage::VERTEX_UNIFORM),
                    stg_out_barrier,
                ])
                .by_region();
            let copies =
                material_uniform_buffer.byref_mirror_from(&material_uniform_staging_buffer);

            copies.between(in_barriers, out_barriers).execute(r)
        })
        .expect("Failed to submit material sync commands");

    {
        let mut descriptor_writes = Vec::with_capacity(3);
        if let Some(dp) = shader_ref.asset.object_parameters_placement {
            descriptor_writes.push(descriptors[dp.set as usize].binding_at(dp.binding).write(
                br::DescriptorContents::UniformBufferDynamic(vec![br::DescriptorBufferInfo::new(
                    br::VkHandleRef::from_raw_ref(
                        &object_data_storage.object_uniform_buffer[0].buffer,
                    ),
                    0..ObjectUniformBufferPage::BYTE_LENGTH_PER_PAGE as _,
                )]),
            ));
        }
        if let Some(dp) = shader_ref.asset.camera_parameters_placement {
            descriptor_writes.push(descriptors[dp.set as usize].binding_at(dp.binding).write(
                br::DescriptorContents::UniformBuffer(vec![
                        engine_uniform_buffer
                            .subslice_ref(
                                engine_uniform_camera_offset
                                    ..engine_uniform_camera_offset
                                        + size_of::<CameraParameters>() as u64,
                            )
                            .into_descriptor_buffer_ref(),
                    ]),
            ));
        }
        shader_ref.write_descriptor_sets(
            &descriptors,
            &material_uniform_buffer.0,
            material_uniform_buffer.offset(),
            &mut descriptor_writes,
        );

        // TODO: split material property setting
        shader_ref.write_material_texture_property(
            "materialProperties.tex",
            br::DescriptorImageInfo::new(
                &runtime_asset_manager
                    .get_of::<peridot_runtime_asset_manager::RuntimeTexture2D>(
                        match mat_ref.properties.map["material-properties.tex"] {
                            peridot_material::MaterialPropertySlot::Texture2D(ref r) => r,
                            _ => panic!("invalid slot registered"),
                        },
                    )
                    .expect("invalid ref")
                    .gfx_resource,
                br::ImageLayout::ShaderReadOnlyOpt,
            )
            .with_sampler(&smp),
            &descriptors,
            &mut descriptor_writes,
        );

        e.graphics()
            .device()
            .update_descriptor_sets(&descriptor_writes, &[]);
    }

    let plane_mesh = StandardMesh {
        vertex_buffers: vec![vertex_buffer],
        vertex_count: 4,
    };

    let render_image_plane = plane_mesh
        .draw(1)
        .after_of(BindGraphicsDescriptorSets::with_offset(
            &pl,
            0,
            descriptors.clone(),
            &[0u32],
        ));
    let color_renders = BindGraphicsPipeline(&gp).then(render_image_plane);

    let mut render_cb = CommandBundle::new(
        e.graphics(),
        CBSubmissionType::Graphics,
        e.back_buffer_count(),
    )
    .expect("Alloc RenderCB");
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

        let begin_main_rp = BeginRenderPass::new(
            &renderpass,
            fb,
            br::Extent2D::from(screen_size).into_rect(br::vk::VkOffset2D::ZERO),
            br::SubpassContents::Inline,
        )
        .with_clear_values(vec![br::ClearValue::color([0.0; 4])]);

        (&color_renders)
            .between(begin_main_rp, EndRenderPass)
            .execute_and_finish(unsafe {
                cb.begin(&br::CommandBufferBeginInfo::new())
                    .expect("Failed to begin command recording")
            })
            .expect("Failed to record render commands");
    }

    material_sync_awaiter
        .await
        .expect("Failed to sync material params");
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

                        unsafe { render_cb.reset().expect("Resetting RenderCB") };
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
                                        &renderpass,
                                        &[b.as_transparent_ref()],
                                        new_size.0,
                                        new_size.1,
                                    ),
                                )
                            })
                            .collect::<Result<Vec<_>, _>>()
                            .expect("Bind Framebuffers");

                        for (mut cb, fb) in render_cb.iter_mut().zip(&framebuffers) {
                            let begin_main_rp = BeginRenderPass::new(
                                &renderpass,
                                fb,
                                br::vk::VkExtent2D::from(new_size)
                                    .into_rect(br::vk::VkOffset2D::ZERO),
                                br::SubpassContents::Inline,
                            )
                            .with_clear_values(vec![br::ClearValue::color([0.0; 4])]);

                            (&color_renders)
                                .between(begin_main_rp, EndRenderPass)
                                .execute_and_finish(unsafe {
                                    cb.begin(&br::CommandBufferBeginInfo::new())
                                        .expect("Failed to begin command recording")
                                })
                                .expect("Failed to record render commands");
                        }

                        continue;
                    }
                };

                let dtsec = fd.delta_time.as_secs_f32();
                object_data_storage.modify_transform(plane_object).rotation *=
                    Quaternion::new((dtsec * 90.0).to_radians(), Vector3::up());

                // sync transform
                let object_uniform_copies =
                    object_data_storage.sync_graphic_device_data(&mut staging_scratch_buffer);

                let should_update = !object_uniform_copies.is_empty();
                if should_update {
                    unsafe {
                        update_cb.reset().expect("update_cb.reset");
                    }
                    let mut update_cb = update_cb.synchronized_nth(0);
                    let mut rec = update_cb
                        .begin(&br::CommandBufferBeginInfo::new())
                        .expect("update_cb.begin");

                    if !object_uniform_copies.is_empty() {
                        rec = rec
                            .copy_buffer(
                                br::VkHandleRef::from_raw_ref(
                                    &staging_scratch_buffer.pages[0].buffer,
                                ),
                                br::VkHandleRef::from_raw_ref(
                                    &object_data_storage.object_uniform_buffer[0].buffer,
                                ),
                                &object_uniform_copies
                                    .into_iter()
                                    .map(|(r#do, so, size)| {
                                        br::BufferCopy(br::vk::VkBufferCopy {
                                            srcOffset: so as _,
                                            dstOffset: r#do as _,
                                            size: size as _,
                                        })
                                    })
                                    .collect::<Vec<_>>(),
                            )
                            .pipeline_barrier(
                                br::PipelineStageFlags::TRANSFER,
                                br::PipelineStageFlags::VERTEX_SHADER
                                    | br::PipelineStageFlags::FRAGMENT_SHADER,
                                0,
                                &[br::MemoryBarrier::new(
                                    br::AccessFlags::TRANSFER.write,
                                    br::AccessFlags::UNIFORM_READ,
                                )],
                                &[],
                                &[],
                            );
                    }

                    rec.end().expect("update_cb.end");
                }
                staging_scratch_buffer.clear();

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

                unsafe { render_cb.reset().expect("Resetting RenderCB") };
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
                                &renderpass,
                                &[b.as_transparent_ref()],
                                new_size.0,
                                new_size.1,
                            ),
                        )
                    })
                    .collect::<Result<Vec<_>, _>>()
                    .expect("Bind Framebuffers");

                for (mut cb, fb) in render_cb.iter_mut().zip(&framebuffers) {
                    let begin_main_rp = BeginRenderPass::new(
                        &renderpass,
                        fb,
                        br::vk::VkExtent2D::from(new_size).into_rect(br::vk::VkOffset2D::ZERO),
                        br::SubpassContents::Inline,
                    )
                    .with_clear_values(vec![br::ClearValue::color([0.0; 4])]);

                    (&color_renders)
                        .between(begin_main_rp, EndRenderPass)
                        .execute_and_finish(unsafe {
                            cb.begin(&br::CommandBufferBeginInfo::new())
                                .expect("Failed to begin command recording")
                        })
                        .expect("Failed to record render commands");
                }
            }
        }
    }

    unsafe {
        e.graphics_device().wait().expect("Failed to wait for work");
        staging_scratch_buffer.drop(e.graphics());
        object_data_storage.drop(e.graphics());
    }
}

pub struct EntityData {
    pub graphic_device_uniform_offset: Option<usize>,
    pub transform: TransformHandle,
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

pub struct ObjectDataStorage {
    pub entities: Vec<EntityData>,
    pub transforms: Vec<TransformData>,
    pub dirty_transform_handles: HashSet<TransformHandle>,
    pub object_uniform_buffer: Vec<ObjectUniformBufferPage>,
}
impl ObjectDataStorage {
    pub unsafe fn drop(self, gfx: &peridot::Graphics) {
        for x in self.object_uniform_buffer {
            unsafe {
                x.drop(gfx);
            }
        }
    }

    pub fn new(gfx: &peridot::Graphics) -> Self {
        let mut object_uniform_buffer = Vec::new();
        object_uniform_buffer.push(ObjectUniformBufferPage::new(gfx));

        Self {
            entities: Vec::with_capacity(1024),
            transforms: Vec::with_capacity(1024),
            dirty_transform_handles: HashSet::new(),
            object_uniform_buffer,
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

    pub fn sync_graphic_device_data(
        &mut self,
        staging_scratch_buffer: &mut StagingScratchBuffer,
    ) -> Vec<(usize, usize, usize)> {
        let mut uniform_copies = Vec::new();

        // TODO: 親子関係を洗い出して、親から処理する必要がある
        for t in self.dirty_transform_handles.drain() {
            let transform = &self.transforms[t.0.get() - 1];

            // TODO: 本来はRendererを持つかでUniformBufferを割り当てるか分岐する
            let uniform_offset = *self.entities[transform.bound_entity.0.get() - 1]
                .graphic_device_uniform_offset
                .get_or_insert_with(|| self.object_uniform_buffer[0].allocate());
            let staging_offset = staging_scratch_buffer.push_data(ObjectParameters {
                transform_matrix: transform.build_matrix(),
            });
            uniform_copies.push((
                uniform_offset,
                staging_offset,
                size_of::<ObjectParameters>(),
            ));
        }

        uniform_copies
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
pub struct GraphicWorkflowManager {
    texture_resources: Vec<TextureResourceDescriptor>,
    buffer_resources: Vec<BufferResourceDescriptor>,
    blocks: Vec<Box<dyn GraphicWorkflowBlock>>,
}
impl GraphicWorkflowManager {
    pub fn new() -> Self {
        Self {
            texture_resources: Vec::new(),
            buffer_resources: Vec::new(),
            blocks: Vec::new(),
        }
    }

    pub fn add_block<B: GraphicWorkflowBlock + 'static>(
        &mut self,
        mut b: Box<B>,
    ) -> GraphicWorkflowBlockHandle {
        let h = GraphicWorkflowBlockHandle(Box::as_mut_ptr(&mut b).cast());
        self.blocks.push(b);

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
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TextureResourceHandle(NonZeroUsize);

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

pub struct GraphicWorkflowIODescriptor {
    pub texture_usages: HashMap<TextureResourceHandle, TextureResourceUsageFlags>,
    pub buffer_usages: HashMap<BufferResourceHandle, BufferResourceUsageFlags>,
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct GraphicWorkflowBlockHandle(*mut core::ffi::c_void);

pub trait GraphicWorkflowBlock {
    fn build(&mut self) -> GraphicWorkflowIODescriptor;
}
