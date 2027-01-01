use bedrock::{
    self as br, CommandBufferMut, DescriptorPoolMut, Device, MemoryBound, QueueMut, RenderPass,
    ShaderModule, TypedVulkanStructure, VkHandle,
};
use peridot_math::{Matrix4, Matrix4F32, One, Vector3, Vector4};
use shared::{SafeF32, Size, rate_of_range};

use crate::{
    graphics::{
        BLEND_STATE_SINGLE_NONE, Graphics, IA_STATE_TRILIST, MS_STATE_EMPTY,
        RASTER_STATE_DEFAULT_FILL_NOCULL, VI_STATE_EMPTY,
    },
    rendering::{
        ColorTextureAtlasManager, MaskTextureAtlasManager,
        atlas::AtlasRect,
        composite::{
            AnimatableValue, ClipConfig, CompositeMode, CompositeRect, CompositeRectCache,
            CompositeRectScaleFactor, CompositeRectTextHorizontalAlignment,
            CompositeRectTextVerticalAlignment, CompositeRenderingData, CompositeStreamingData,
            CompositeTreeFloatParameterRef, CompositeTreeRef, CustomRenderContext,
            CustomRenderToken, DirtyFlagSet, Gradient, Lerp, Parameter, RGBAColor,
            TextureMappingMode, TextureType,
            rendering_insts::{
                CompositeRenderingInstruction, CompositeRenderingInstructionBuilder,
                RenderPassRequirements,
            },
            shader_data::{CompositeInstanceData, GradientData, PUSH_CONSTANT_RANGES},
        },
        text::{FontSet, TextLayout, TextRun},
        vg::VectorRasterizationState,
    },
};

pub const BLUR_SAMPLE_STEPS: usize = 4;

pub struct CompositeTreeRender<Event> {
    pub(super) rects: Vec<CompositeRect<Event>>,
    pub(super) gradients: Vec<Gradient>,
    pub(super) dirty_flags: Vec<DirtyFlagSet>,
    pub(super) gradient_dirty_flags: Vec<bool>,
    pub(super) caches: Vec<CompositeRectCache>,
    pub(super) parameter_store: CompositeTreeParameterStoreRender<Event>,
}
impl<Event> CompositeTreeRender<Event> {
    pub fn new() -> Self {
        Self {
            rects: Vec::new(),
            gradients: Vec::new(),
            dirty_flags: Vec::new(),
            gradient_dirty_flags: Vec::new(),
            caches: Vec::new(),
            parameter_store: CompositeTreeParameterStoreRender {
                float_parameters: Vec::new(),
                float_values: Vec::new(),
            },
        }
    }

    pub fn update_shared(&mut self, current_sec: f32) {
        self.parameter_store.evaluate_all(current_sec);
    }

    pub fn update_gradients(&mut self, gfx: &Graphics, shared_buffers: &CompositeSharedBuffers) {
        let flush_required = shared_buffers.stg_mem_requires_flush;
        let r = shared_buffers.range_all();
        let gradient_ptr = MappedStagingMemory(
            unsafe {
                br::vkfn_wrapper::map_memory(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(shared_buffers.gradient_data_memory_stg),
                    0..shared_buffers.available_byte_length() as _,
                    0,
                )
                .expect("comopsite.instances.gradient_stg.map")
            },
            shared_buffers.gradient_data_memory_stg,
            gfx,
        );

        for (n, g) in self.gradients.iter().enumerate() {
            if !core::mem::replace(&mut self.gradient_dirty_flags[n], false) {
                // not dirty
                continue;
            }

            tracing::debug!(n, ?g, "write gradient");
            unsafe {
                core::ptr::write(
                    gradient_ptr.ptr().cast::<GradientData>().add(n),
                    match g {
                        Gradient::Linear {
                            start_color,
                            end_color,
                            start_pos_relative,
                            end_pos_relative,
                        } => GradientData {
                            start_color: start_color.clone(),
                            end_color: end_color.clone(),
                            params: [
                                start_pos_relative[0],
                                start_pos_relative[1],
                                end_pos_relative[0],
                                end_pos_relative[1],
                            ],
                        },
                        Gradient::Radial {
                            start_color,
                            end_color,
                            center_relative,
                            radius,
                        } => GradientData {
                            start_color: start_color.clone(),
                            end_color: end_color.clone(),
                            params: [center_relative[0], center_relative[1], radius[0], radius[1]],
                        },
                        Gradient::Corner {
                            right_top,
                            left_bottom,
                            right_bottom,
                        } => GradientData {
                            start_color: right_top.clone(),
                            end_color: left_bottom.clone(),
                            params: right_bottom.clone(),
                        },
                    },
                );
            }
        }

        if flush_required {
            unsafe {
                gfx.flush_mapped_memory_ranges(&[br::MappedMemoryRange::new_raw(
                    shared_buffers.gradient_data_memory_stg,
                    r.start as _,
                    (r.end - r.start) as _,
                )])
                .expect("composite.gradient.stg.flush");
            }
        }
    }

    #[profiler::instrument("CompositeTree.Update")]
    unsafe fn update(
        &mut self,
        root: CompositeTreeRef,
        instance_emitter: &mut CompositeInstanceEmitter,
        inst_builder: &mut CompositeRenderingInstructionBuilder,
        size: br::Extent2D,
        ui_render_scale: f32,
        current_sec: f32,
        font_set: &FontSet,
        mask_atlas: &mut MaskTextureAtlasManager,
        color_atlas: &ColorTextureAtlasManager,
        mask_atlas_rects: &[AtlasRect],
        vector_raster_state: &mut VectorRasterizationState,
        mut on_event: impl FnMut(Event),
    ) {
        struct Process {
            r: CompositeTreeRef,
            effective_base_left: f32,
            effective_base_top: f32,
            effective_width: f32,
            effective_height: f32,
            parent_opacity: f32,
            parent_matrix: Matrix4F32,
            active_clip: Option<([SafeF32; 4], ClipConfig)>,
        }

        let mut instance_slot_index = 0;
        let mut processes = vec![Process {
            r: root,
            effective_base_left: 0.0,
            effective_base_top: 0.0,
            effective_width: size.width as f32,
            effective_height: size.height as f32,
            parent_opacity: 1.0,
            parent_matrix: Matrix4::ONE,
            active_clip: None::<([SafeF32; 4], ClipConfig)>,
        }];
        while let Some(p) = processes.pop() {
            let cache = &mut self.caches[p.r.0];
            let r = &mut self.rects[p.r.0];
            self.dirty_flags[p.r.0].dirty = false;

            if !r.active {
                // skip inactive rects and its children(=hide entire tree)
                continue;
            }

            let scale_factor = match r.scale_factor {
                CompositeRectScaleFactor::NoScale => 1.0,
                CompositeRectScaleFactor::UI => ui_render_scale,
            };

            let local_left = (p.effective_width * r.relative_offset_adjustment[0])
                + r.offset[0].evaluate(current_sec, &self.parameter_store) * scale_factor;
            let local_top = (p.effective_height * r.relative_offset_adjustment[1])
                + r.offset[1].evaluate(current_sec, &self.parameter_store) * scale_factor;
            let local_width = (p.effective_width * r.relative_size_adjustment[0])
                + r.size[0].evaluate(current_sec, &self.parameter_store) * scale_factor;
            let local_height = (p.effective_height * r.relative_size_adjustment[1])
                + r.size[1].evaluate(current_sec, &self.parameter_store) * scale_factor;

            let left = p.effective_base_left + local_left;
            let top = p.effective_base_top + local_top;
            let w = local_width;
            let h = local_height;

            let opacity = p.parent_opacity * r.opacity.evaluate(current_sec, &self.parameter_store);
            let matrix = p.parent_matrix
                * Matrix4::translation(Vector3(local_left, local_top, 0.0))
                * Matrix4::translation(Vector3(r.pivot[0] * w, r.pivot[1] * h, 0.0))
                * Matrix4::scale(Vector4(
                    r.scale_x.evaluate(current_sec, &self.parameter_store),
                    r.scale_y.evaluate(current_sec, &self.parameter_store),
                    1.0,
                    1.0,
                ))
                * Matrix4::translation(Vector3(-r.pivot[0] * w, -r.pivot[1] * h, 0.0));

            let border_color = match r.border {
                Some(ref b) => b.color.evaluate(current_sec, &self.parameter_store),
                None => RGBAColor::BLACK_TRANSPARENT,
            };

            r.perform_complete_event(current_sec, &mut on_event);

            if r.custom_render_token.is_some() {
                // Custom Renderではclipは強制無効化する（clipが必要ならCustomRenderのinject側でやる）
                inst_builder.clear_clip();
            } else {
                if let Some((clip_rect_px, clip_config)) = p.active_clip {
                    inst_builder.set_clip(&clip_rect_px, &clip_config);
                } else {
                    inst_builder.clear_clip();
                }
            }

            if let Some(t) = r.custom_render_token {
                // Custom Renderがある場合はそっちのみ
                inst_builder.insert_custom_render_commands(
                    t,
                    Size::new_pixels(w.ceil() as _, h.ceil() as _),
                    unsafe { core::mem::transmute(matrix.clone()) },
                );
            } else if r.has_bitmap {
                let (texatlas_rect, tex_type, tex_mapping_mode, slice_borders) = match r
                    .composite_mode
                    .texture()
                {
                    Some(t) => (
                        match mask_atlas_rects.get(t.id.rect_index()) {
                            Some(r) => r,
                            None => {
                                tracing::warn!(id = ?t.id, "no mask texture registered at this point");
                                &AtlasRect::EMPTY
                            }
                        },
                        t.r#type,
                        t.mapping,
                        t.slice_borders,
                    ),
                    None => (
                        &AtlasRect::EMPTY,
                        TextureType::Mask,
                        TextureMappingMode::Stretch,
                        [0.0; 4],
                    ),
                };
                let texatlas_size = match tex_type {
                    TextureType::Mask => mask_atlas.atlas().size(),
                    TextureType::Color => color_atlas.atlas().size(),
                };

                instance_emitter.write(
                    instance_slot_index,
                    CompositeInstanceData {
                        pos_st: [w, h, 0.0, 0.0],
                        uv_st: [
                            ((texatlas_rect.right as f32 - texatlas_rect.left as f32) - 1.0)
                                / texatlas_size.width as f32,
                            ((texatlas_rect.bottom as f32 - texatlas_rect.top as f32) - 1.0)
                                / texatlas_size.height as f32,
                            (texatlas_rect.left as f32 + 0.5) / texatlas_size.width as f32,
                            (texatlas_rect.top as f32 + 0.5) / texatlas_size.height as f32,
                        ],
                        position_modifier_matrix: matrix.clone().transpose(),
                        slice_borders,
                        tex_size_pixels: [texatlas_size.width as _, texatlas_size.height as _],
                        composite_mode: r.composite_mode.shader_mode_value(),
                        opacity,
                        color_tint: match r.composite_mode {
                            CompositeMode::ColorTint(ref t, _)
                            | CompositeMode::FillColor(ref t)
                            | CompositeMode::ColorTintBackdropBlur(ref t, _, _)
                            | CompositeMode::FillColorBackdropBlur(ref t, _)
                            | CompositeMode::FillCornerGradient(_, ref t)
                            | CompositeMode::ColorPickerGradientBox(ref t) => {
                                t.evaluate(current_sec, &self.parameter_store).0
                            }
                            CompositeMode::DirectSourceOver(_)
                            | CompositeMode::FillLinearGradient(_)
                            | CompositeMode::FillRadialGradient(_) => [0.0; 4],
                        },
                        corner_radius_x: [
                            r.corner_radius.left_top[0] * scale_factor,
                            r.corner_radius.right_top[0] * scale_factor,
                            r.corner_radius.left_bottom[0] * scale_factor,
                            r.corner_radius.right_bottom[0] * scale_factor,
                        ],
                        corner_radius_y: [
                            r.corner_radius.left_top[1] * scale_factor,
                            r.corner_radius.right_top[1] * scale_factor,
                            r.corner_radius.left_bottom[1] * scale_factor,
                            r.corner_radius.right_bottom[1] * scale_factor,
                        ],
                        border_color: border_color.0,
                        border_thickness: r
                            .border
                            .as_ref()
                            .map_or(0.0, |b| b.thickness * scale_factor),
                        softedge: r.softedge * scale_factor,
                        gradient_data_index: r.composite_mode.gradient_data_index() as _,
                        source_texture_index: tex_type.to_index() as _,
                        border_break_pattern: r.border.as_ref().map_or([0.0; 2], |b| {
                            [
                                b.break_pattern[0] * scale_factor,
                                b.break_pattern[1] * scale_factor,
                            ]
                        }),
                        texture_mapping_mode: tex_mapping_mode.shader_mode_value(),
                        _padding: 0.0,
                    },
                );

                let backdrop_buffer_index = match r.composite_mode {
                    CompositeMode::ColorTintBackdropBlur(_, ref stdev, _)
                    | CompositeMode::FillColorBackdropBlur(_, ref stdev) => {
                        let stdev = stdev.evaluate(current_sec, &self.parameter_store);

                        if stdev > 0.0 {
                            inst_builder.request_backdrop_blur(
                                unsafe { SafeF32::new_unchecked(stdev) },
                                br::Rect2D {
                                    offset: br::Offset2D {
                                        x: left as _,
                                        y: top as _,
                                    },
                                    extent: br::Extent2D {
                                        width: w as _,
                                        height: h as _,
                                    },
                                },
                            )
                        } else {
                            0
                        }
                    }
                    // とりあえず0
                    _ => 0,
                };

                inst_builder.draw_instance(instance_slot_index, backdrop_buffer_index);
                instance_slot_index += 1;
            }

            if let Some(ref mut t) = r.text {
                let wrap_width = t.allow_wrapping.then(|| w / scale_factor);
                if self.dirty_flags[p.r.0].text_layout_dirty
                    || cache.text_render_scale != scale_factor
                    || cache.text_max_width != wrap_width
                {
                    tracing::trace!(layout_max_width = ?wrap_width, "relayout text");

                    let text_layout = TextLayout::new(
                        t.runs.iter().map(|r| TextRun {
                            content: &r.content,
                            font: r.font_id,
                            spacing_inline_start: r.spacing_inline_start,
                        }),
                        font_set,
                        t.horizontal_alignment,
                        wrap_width,
                        t.max_lines,
                    );
                    cache.text_rects.clear();
                    cache
                        .text_rects
                        .extend(text_layout.rasterize_and_place_glyphs(
                            font_set,
                            vector_raster_state,
                            mask_atlas,
                            scale_factor,
                        ));
                    cache.text_width = text_layout.visual_width(font_set) * scale_factor;
                    cache.text_height = text_layout.height() * scale_factor;
                    cache.text_max_width = wrap_width;
                    cache.text_render_scale = scale_factor;
                    self.dirty_flags[p.r.0].text_layout_dirty = false;
                }

                let x_offset = match t.horizontal_alignment {
                    CompositeRectTextHorizontalAlignment::Start => 0.0,
                    CompositeRectTextHorizontalAlignment::End => w - cache.text_width,
                    CompositeRectTextHorizontalAlignment::Middle => (w - cache.text_width) * 0.5,
                } + t.offset[0] * scale_factor;
                let y_offset = match t.vertical_alignment {
                    CompositeRectTextVerticalAlignment::Start => 0.0,
                    CompositeRectTextVerticalAlignment::End => h - cache.text_height,
                    CompositeRectTextVerticalAlignment::Middle => (h - cache.text_height) * 0.5,
                } + t.offset[1] * scale_factor;
                for b in cache.text_rects.iter() {
                    instance_emitter.write(
                        instance_slot_index,
                        CompositeInstanceData {
                            pos_st: [
                                b.width as f32,
                                b.height as f32,
                                b.left + x_offset,
                                b.top + y_offset,
                            ],
                            uv_st: [
                                b.width as f32 / mask_atlas.atlas().size().width as f32,
                                b.height as f32 / mask_atlas.atlas().size().height as f32,
                                b.tex_left as f32 / mask_atlas.atlas().size().width as f32,
                                b.tex_top as f32 / mask_atlas.atlas().size().height as f32,
                            ],
                            position_modifier_matrix: matrix.clone().transpose(),
                            slice_borders: [0.0; 4],
                            tex_size_pixels: [
                                mask_atlas.atlas().size().width as _,
                                mask_atlas.atlas().size().height as _,
                            ],
                            composite_mode: 1.0,
                            opacity,
                            // TODO: color by run
                            color_tint: t.runs[0]
                                .color
                                .evaluate(current_sec, &self.parameter_store)
                                .0,
                            corner_radius_x: [0.0; 4],
                            corner_radius_y: [0.0; 4],
                            border_thickness: 0.0,
                            border_color: [0.0; 4],
                            softedge: 0.0,
                            gradient_data_index: 0.0,
                            source_texture_index: 0.0, // force mono
                            border_break_pattern: [0.0, 0.0],
                            texture_mapping_mode: TextureMappingMode::Stretch.shader_mode_value(),
                            _padding: 0.0,
                        },
                    );

                    inst_builder.draw_instance(instance_slot_index, 0);
                    instance_slot_index += 1;
                }
            }

            processes.extend(r.children.iter().rev().map(|&x| Process {
                r: CompositeTreeRef(x),
                effective_base_left: left,
                effective_base_top: top,
                effective_width: w,
                effective_height: h,
                parent_opacity: opacity,
                parent_matrix: matrix.clone(),
                active_clip: match (r.clip_child.as_ref(), p.active_clip.as_ref()) {
                    (None, None) => None,
                    (Some(c), None) => Some((
                        [
                            SafeF32::new(left).expect("invalid left"),
                            SafeF32::new(top).expect("invalid top"),
                            SafeF32::new(left + w).expect("invalid right"),
                            SafeF32::new(top + h).expect("invalid bottom"),
                        ],
                        c.clone(),
                    )),
                    (None, Some(a)) => Some(a.clone()),
                    (Some(c), Some(a)) => {
                        // TODO: softedgeの再クリップどうするか......
                        Some((
                            [
                                SafeF32::new(left).expect("invalid left").max(a.0[0]),
                                SafeF32::new(top).expect("invalid top").max(a.0[1]),
                                SafeF32::new(left + w).expect("invalid right").min(a.0[2]),
                                SafeF32::new(top + h).expect("invalid bottom").min(a.0[3]),
                            ],
                            c.clone(),
                        ))
                    }
                },
            }));
        }
    }
}

pub struct CompositeTreeParameterStoreRender<Event> {
    pub(super) float_parameters: Vec<Parameter<f32, Event>>,
    pub(super) float_values: Vec<f32>,
}
impl<Event> CompositeTreeParameterStoreRender<Event> {
    pub fn evaluate_float(&self, r: CompositeTreeFloatParameterRef, current_sec: f32) -> f32 {
        self.float_parameters[r.0].evaluate(current_sec)
    }

    pub fn float_value(&self, r: CompositeTreeFloatParameterRef) -> f32 {
        self.float_values[r.0]
    }

    fn evaluate_all(&mut self, current_sec: f32) {
        for (v, p) in self
            .float_values
            .iter_mut()
            .zip(self.float_parameters.iter())
        {
            *v = p.evaluate(current_sec);
        }
    }
}

impl<T: Lerp + Clone, Event> AnimatableValue<T, Event> {
    pub fn evaluate(
        &self,
        current_sec: f32,
        parameter_store: &CompositeTreeParameterStoreRender<Event>,
    ) -> T
    where
        T: Lerp + Clone,
    {
        match *self {
            Self::Value(ref x) => x.clone(),
            Self::Expression(ref x) => x(parameter_store),
            Self::Animated {
                ref from_value,
                ref to_value,
                ref sec_duration,
                ref curve,
                ..
            } => T::lerp(
                curve.interpolate(rate_of_range(sec_duration, current_sec)),
                from_value,
                to_value,
            ),
        }
    }
}

struct CompositeInstanceManager {
    buffer: br::vk::VkBuffer,
    memory: br::vk::VkDeviceMemory,
    streaming_buffer: br::vk::VkBuffer,
    streaming_memory: br::vk::VkDeviceMemory,
    streaming_memory_requires_flush: bool,
    buffer_stg: br::vk::VkBuffer,
    memory_stg: br::vk::VkDeviceMemory,
    stg_mem_requires_flush: bool,
    capacity: usize,
    count: usize,
}
impl CompositeInstanceManager {
    unsafe fn drop(&mut self, gfx: &Graphics) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer_stg),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.memory_stg),
                None,
            );

            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.streaming_buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.streaming_memory),
                None,
            );

            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.memory),
                None,
            );
        }
    }

    const INIT_CAP: usize = (4 * 1024 * 1024) / size_of::<CompositeInstanceData>();

    fn new(gfx: &Graphics) -> Self {
        let mut buffer = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                (core::mem::size_of::<CompositeInstanceData>() * Self::INIT_CAP) as _,
                br::BufferUsage::STORAGE_BUFFER | br::BufferUsage::TRANSFER_DEST,
            ),
        )
        .expect("Failed to create composite instance buffer");
        let req = buffer.requirements();
        let Some(memory_index) = gfx.find_device_local_memory_index(req.memoryTypeBits) else {
            tracing::error!(memory_index_mask = req.memoryTypeBits, "no suitable memory");
            std::process::exit(1);
        };
        let memory =
            br::DeviceMemoryObject::new(gfx, &br::MemoryAllocateInfo::new(req.size, memory_index))
                .expect("Failed to allocate composite instance data memory");
        buffer
            .bind(&memory, 0)
            .expect("Failed to bind buffer memory");

        let mut streaming_buffer = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new_for_type::<CompositeStreamingData>(
                br::BufferUsage::UNIFORM_BUFFER,
            ),
        )
        .unwrap();
        let mreq = streaming_buffer.requirements();
        let Some(memory_index) = gfx.find_direct_memory_index(mreq.memoryTypeBits) else {
            tracing::error!(
                memory_index_mask = mreq.memoryTypeBits,
                "no suitable memory for streaming"
            );
            std::process::exit(1);
        };
        let streaming_memory =
            br::DeviceMemoryObject::new(gfx, &br::MemoryAllocateInfo::new(mreq.size, memory_index))
                .unwrap();
        streaming_buffer
            .bind(&streaming_memory, 0)
            .expect("Failed to bind streaming buffer memory");
        let streaming_memory_requires_flush = !gfx.is_coherent_memory(memory_index);

        let mut buffer_stg = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                (core::mem::size_of::<CompositeInstanceData>() * Self::INIT_CAP) as _,
                br::BufferUsage::TRANSFER_SRC,
            ),
        )
        .expect("Failed to create composite instance staging buffer");
        let buffer_mreq = buffer.requirements();
        let memory_index = gfx
            .find_host_visible_memory_index(buffer_mreq.memoryTypeBits)
            .expect("no suitable memory");
        let memory_stg = br::DeviceMemoryObject::new(
            gfx,
            &br::MemoryAllocateInfo::new(buffer_mreq.size, memory_index),
        )
        .expect("Failed to allocate composite instance data staging memory");
        buffer_stg
            .bind(&memory_stg, 0)
            .expect("Failed to bind staging buffer memory");
        let stg_mem_requires_flush = !gfx.is_coherent_memory(memory_index);

        gfx.dbg_set_name(&buffer, c"Composite.InstanceData.Buffer");
        gfx.dbg_set_name(&memory, c"Composite.InstanceData.Memory");
        gfx.dbg_set_name(&buffer_stg, c"Composite.InstanceData.Staging.Buffer");
        gfx.dbg_set_name(&memory_stg, c"Composite.InstanceData.Staging.Memory");
        gfx.dbg_set_name(&streaming_buffer, c"Composite.StreamingData.Buffer");
        gfx.dbg_set_name(&streaming_memory, c"Composite.StreamingData.Memory");

        let (buffer, _) = buffer.unmanage();
        let (memory, _) = memory.unmanage();
        let (streaming_buffer, _) = streaming_buffer.unmanage();
        let (streaming_memory, _) = streaming_memory.unmanage();
        let (buffer_stg, _) = buffer_stg.unmanage();
        let (memory_stg, _) = memory_stg.unmanage();

        Self {
            buffer,
            memory,
            streaming_buffer,
            streaming_memory,
            streaming_memory_requires_flush,
            buffer_stg,
            memory_stg,
            stg_mem_requires_flush,
            capacity: Self::INIT_CAP,
            count: 0,
        }
    }

    fn sync_buffer<'cb>(&self, cr: br::CmdRecord<'cb>) -> br::CmdRecord<'cb> {
        cr.copy_buffer(
            &unsafe { br::VkHandleRef::dangling(self.buffer_stg) },
            &unsafe { br::VkHandleRef::dangling(self.buffer) },
            &[br::BufferCopy::mirror(
                0,
                (core::mem::size_of::<CompositeInstanceData>() * self.capacity) as _,
            )],
        )
    }

    const fn streaming_memory_requires_flush(&self) -> bool {
        self.streaming_memory_requires_flush
    }

    const fn memory_stg_requires_explicit_flush(&self) -> bool {
        self.stg_mem_requires_flush
    }

    const fn buffer_transparent_ref<'x>(&'x self) -> &'x br::VkHandleRef<'x, br::vk::VkBuffer> {
        br::VkHandleRef::from_raw_ref(&self.buffer)
    }

    const fn streaming_buffer_transparent_ref<'x>(
        &'x self,
    ) -> &'x br::VkHandleRef<'x, br::vk::VkBuffer> {
        br::VkHandleRef::from_raw_ref(&self.streaming_buffer)
    }

    const fn range_all(&self) -> core::ops::Range<usize> {
        0..core::mem::size_of::<CompositeInstanceData>() * self.count
    }

    const fn available_byte_length(&self) -> usize {
        core::mem::size_of::<CompositeInstanceData>() * self.capacity
    }

    const fn streaming_memory_raw_handle(&self) -> br::vk::VkDeviceMemory {
        self.streaming_memory
    }

    unsafe fn map_streaming<'s, 'g>(
        &'s mut self,
        gfx_device: &'g Graphics,
    ) -> br::Result<CompositeInstanceMappedStreamingMemory<'s, 'g>> {
        let ptr = unsafe {
            br::vkfn_wrapper::map_memory(
                gfx_device.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.streaming_memory),
                0..core::mem::size_of::<CompositeStreamingData>() as _,
                0,
            )?
        };

        Ok(CompositeInstanceMappedStreamingMemory(
            ptr, self, gfx_device,
        ))
    }
}

struct CompositeInstanceMappedStagingMemory<'m, 'g>(
    *mut core::ffi::c_void,
    &'m mut CompositeInstanceManager,
    &'g Graphics,
);
impl Drop for CompositeInstanceMappedStagingMemory<'_, '_> {
    fn drop(&mut self) {
        unsafe {
            br::vkfn_wrapper::unmap_memory(
                self.2.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.1.memory_stg),
            );
        }
    }
}
impl CompositeInstanceMappedStagingMemory<'_, '_> {
    pub const fn ptr(&self) -> *mut core::ffi::c_void {
        self.0
    }
}

struct CompositeInstanceMappedStreamingMemory<'m, 'g>(
    *mut core::ffi::c_void,
    &'m mut CompositeInstanceManager,
    &'g Graphics,
);
impl Drop for CompositeInstanceMappedStreamingMemory<'_, '_> {
    fn drop(&mut self) {
        unsafe {
            br::vkfn_wrapper::unmap_memory(
                self.2.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.1.streaming_memory),
            );
        }
    }
}
impl CompositeInstanceMappedStreamingMemory<'_, '_> {
    pub const fn ptr(&self) -> *mut CompositeStreamingData {
        self.0.cast()
    }
}

struct CompositeInstanceEmitter<'a> {
    manager: &'a mut CompositeInstanceManager,
    mapped_ptr: *mut core::ffi::c_void,
}
impl CompositeInstanceEmitter<'_> {
    #[inline(always)]
    fn write(&mut self, index: usize, x: CompositeInstanceData) {
        if index >= self.manager.capacity {
            todo!("allocate new page for instance buffer");
        }

        unsafe {
            self.mapped_ptr
                .cast::<CompositeInstanceData>()
                .add(index)
                .write(x);
        }
    }
}

pub struct MappedStagingMemory<'g>(*mut core::ffi::c_void, br::vk::VkDeviceMemory, &'g Graphics);
impl Drop for MappedStagingMemory<'_> {
    fn drop(&mut self) {
        unsafe {
            br::vkfn_wrapper::unmap_memory(
                self.2.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.1),
            );
        }
    }
}
impl MappedStagingMemory<'_> {
    pub const fn ptr(&self) -> *mut core::ffi::c_void {
        self.0
    }
}

pub struct CompositeSharedBuffers {
    gradient_data_buffer: br::vk::VkBuffer,
    gradient_data_memory: br::vk::VkDeviceMemory,
    gradient_data_buffer_stg: br::vk::VkBuffer,
    gradient_data_memory_stg: br::vk::VkDeviceMemory,
    stg_mem_requires_flush: bool,
    capacity_gradient: usize,
    count_gradient: usize,
}
impl CompositeSharedBuffers {
    pub unsafe fn drop(self, gfx: &Graphics) {
        unsafe {
            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.gradient_data_buffer_stg),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.gradient_data_memory_stg),
                None,
            );

            br::vkfn_wrapper::destroy_buffer(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.gradient_data_buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.gradient_data_memory),
                None,
            );
        }
    }

    const INIT_CAP_GRADIENT: usize = 256;

    pub fn new(gfx: &Graphics) -> Self {
        let mut gradient_data_buffer = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                (core::mem::size_of::<GradientData>() * Self::INIT_CAP_GRADIENT) as _,
                br::BufferUsage::STORAGE_BUFFER | br::BufferUsage::TRANSFER_DEST,
            ),
        )
        .expect("gradient_data_buffer.create");
        let req = gradient_data_buffer.requirements();
        let Some(memory_index) = gfx.find_device_local_memory_index(req.memoryTypeBits) else {
            tracing::error!(memory_index_mask = req.memoryTypeBits, "no suitable memory");
            std::process::exit(1);
        };
        let gradient_data_memory =
            br::DeviceMemoryObject::new(gfx, &br::MemoryAllocateInfo::new(req.size, memory_index))
                .expect("gradient_data_memory.create");
        gradient_data_buffer
            .bind(&gradient_data_memory, 0)
            .expect("gradient_data_buffer.bind");

        let mut gradient_data_buffer_stg = br::BufferObject::new(
            gfx,
            &br::BufferCreateInfo::new(
                (core::mem::size_of::<GradientData>() * Self::INIT_CAP_GRADIENT) as _,
                br::BufferUsage::TRANSFER_SRC,
            ),
        )
        .expect("gradient_data_buffer_stg.create");
        let req = gradient_data_buffer_stg.requirements();
        let memory_index = gfx
            .find_host_visible_memory_index(req.memoryTypeBits)
            .expect("no suitable memory");
        let stg_mem_requires_flush = !gfx.is_coherent_memory(memory_index);
        let gradient_data_memory_stg =
            br::DeviceMemoryObject::new(gfx, &br::MemoryAllocateInfo::new(req.size, memory_index))
                .expect("gradient_data_memory_stg.create");
        gradient_data_buffer_stg
            .bind(&gradient_data_memory_stg, 0)
            .expect("gradient_data_memory_stg.bind");

        gfx.dbg_set_name(&gradient_data_buffer, c"Composite.GradientData.Buffer");
        gfx.dbg_set_name(&gradient_data_memory, c"Composite.GradientData.Memory");
        gfx.dbg_set_name(
            &gradient_data_buffer_stg,
            c"Composite.GradientData.Staging.Buffer",
        );
        gfx.dbg_set_name(
            &gradient_data_memory_stg,
            c"Composite.GradientData.Staging.Memory",
        );

        let (gradient_data_buffer, _) = gradient_data_buffer.unmanage();
        let (gradient_data_memory, _) = gradient_data_memory.unmanage();
        let (gradient_data_buffer_stg, _) = gradient_data_buffer_stg.unmanage();
        let (gradient_data_memory_stg, _) = gradient_data_memory_stg.unmanage();

        Self {
            gradient_data_buffer,
            gradient_data_memory,
            gradient_data_buffer_stg,
            gradient_data_memory_stg,
            stg_mem_requires_flush,
            capacity_gradient: Self::INIT_CAP_GRADIENT,
            count_gradient: 0,
        }
    }

    pub fn sync_buffer<'cb>(&self, cr: br::CmdRecord<'cb>) -> br::CmdRecord<'cb> {
        cr.copy_buffer(
            &unsafe { br::VkHandleRef::dangling(self.gradient_data_buffer_stg) },
            &unsafe { br::VkHandleRef::dangling(self.gradient_data_buffer) },
            &[br::BufferCopy::mirror(
                0,
                (core::mem::size_of::<GradientData>() * self.capacity_gradient) as _,
            )],
        )
    }

    const fn range_all(&self) -> core::ops::Range<usize> {
        0..core::mem::size_of::<GradientData>() * self.count_gradient
    }

    const fn available_byte_length(&self) -> usize {
        core::mem::size_of::<GradientData>() * self.capacity_gradient
    }
}

pub struct CompositeRenderer {
    rp_grabbed: br::vk::VkRenderPass,
    rp_final: br::vk::VkRenderPass,
    rp_continue_grabbed: br::vk::VkRenderPass,
    rp_continue_final: br::vk::VkRenderPass,
    fbs_grabbed: Vec<br::vk::VkFramebuffer>,
    fbs_final: Vec<br::vk::VkFramebuffer>,
    fbs_continue_grabbed: Vec<br::vk::VkFramebuffer>,
    fbs_continue_final: Vec<br::vk::VkFramebuffer>,
    sampler: br::vk::VkSampler,
    dsl_input: br::vk::VkDescriptorSetLayout,
    dsl_input_backdrop: br::vk::VkDescriptorSetLayout,
    pub(super) pipeline_layout: br::vk::VkPipelineLayout,
    shader: br::vk::VkShaderModule,
    pipeline_grabbed: br::vk::VkPipeline,
    pipeline_final: br::vk::VkPipeline,
    pipeline_continue_grabbed: br::vk::VkPipeline,
    pipeline_continue_final: br::vk::VkPipeline,
    pub(super) grab_buffer: br::vk::VkImage,
    grab_buffer_view: br::vk::VkImageView,
    grab_buffer_memory: br::vk::VkDeviceMemory,
    backdrop_buffers: Vec<(br::vk::VkImage, br::vk::VkImageView)>,
    backdrop_buffer_memory: br::vk::VkDeviceMemory,
    pub(super) backdrop_blur_destination_fbs: Vec<br::vk::VkFramebuffer>,
    backdrop_buffers_invalidated: bool,
    input_backdrop_descriptor_pool: br::vk::VkDescriptorPool,
    pub(super) input_backdrop_descriptor_sets: Vec<br::DescriptorSet>,
    input_backdrop_descriptor_pool_capacity: usize,
    pub(super) backdrop_fx_blur_processor: BackdropEffectBlurProcessor,
    fixed_descriptor_pool: br::vk::VkDescriptorPool,
    pub(super) alphamask_group_input_descriptor_set: br::DescriptorSet,
    pub(super) blur_fixed_descriptor_sets: Vec<br::DescriptorSet>,
    instance_manager: CompositeInstanceManager,
}
impl CompositeRenderer {
    unsafe fn drop(&mut self, gfx: &Graphics) {
        Self::release_all_framebuffers(gfx, &mut self.fbs_grabbed);
        Self::release_all_framebuffers(gfx, &mut self.fbs_final);
        Self::release_all_framebuffers(gfx, &mut self.fbs_continue_grabbed);
        Self::release_all_framebuffers(gfx, &mut self.fbs_continue_final);
        Self::release_all_framebuffers(gfx, &mut self.backdrop_blur_destination_fbs);

        unsafe {
            br::vkfn_wrapper::destroy_descriptor_pool(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.fixed_descriptor_pool),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_pool(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.input_backdrop_descriptor_pool),
                None,
            );

            for &(r, v) in self.backdrop_buffers.iter() {
                br::vkfn_wrapper::destroy_image_view(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(v),
                    None,
                );
                br::vkfn_wrapper::destroy_image(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(r),
                    None,
                );
            }
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.backdrop_buffer_memory),
                None,
            );

            br::vkfn_wrapper::destroy_image_view(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer_view),
                None,
            );
            br::vkfn_wrapper::destroy_image(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer_memory),
                None,
            );

            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_continue_final),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_continue_grabbed),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_final),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_grabbed),
                None,
            );
            br::vkfn_wrapper::destroy_shader_module(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.shader),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_layout),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.dsl_input_backdrop),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.dsl_input),
                None,
            );
            br::vkfn_wrapper::destroy_sampler(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.sampler),
                None,
            );

            br::vkfn_wrapper::destroy_render_pass(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.rp_continue_final),
                None,
            );
            br::vkfn_wrapper::destroy_render_pass(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.rp_continue_grabbed),
                None,
            );
            br::vkfn_wrapper::destroy_render_pass(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.rp_final),
                None,
            );
            br::vkfn_wrapper::destroy_render_pass(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.rp_grabbed),
                None,
            );

            self.backdrop_fx_blur_processor.drop(gfx);
            self.instance_manager.drop(gfx);
        }
    }

    const INITIAL_BACKDROP_BUFFER_COUNT: usize = 16;
    const PIPELINE_VI_STATE: &'static br::PipelineVertexInputStateCreateInfo<'static> =
        &br::PipelineVertexInputStateCreateInfo::new(&[], &[]);
    const PIPELINE_IA_STATE: &'static br::PipelineInputAssemblyStateCreateInfo =
        &br::PipelineInputAssemblyStateCreateInfo::new(br::PrimitiveTopology::TriangleStrip);
    const PIPELINE_RASTER_STATE: &'static br::PipelineRasterizationStateCreateInfo<'static> =
        &br::PipelineRasterizationStateCreateInfo::new(
            br::PolygonMode::Fill,
            br::CullModeFlags::NONE,
            br::FrontFace::CounterClockwise,
        );
    const PIPELINE_BLEND_STATE: &'static br::PipelineColorBlendStateCreateInfo<'static> =
        &br::PipelineColorBlendStateCreateInfo::new(&[
            br::PipelineColorBlendAttachmentState::PREMULTIPLIED,
        ]);

    pub fn new<'b>(
        gfx: &Graphics,
        shared_buffers: &CompositeSharedBuffers,
        mask_atlas: br::VkHandleRef<br::vk::VkImageView>,
        color_atlas: br::VkHandleRef<br::vk::VkImageView>,
        rt_format: br::Format,
        rt_buffers: impl Iterator<Item = br::VkHandleRef<'b, br::vk::VkImageView>>,
        rt_size: br::Extent2D,
    ) -> Self {
        let rp_grabbed = gfx
            .create_render_pass(&br::RenderPassCreateInfo2::new(
                &[br::AttachmentDescription2::new(rt_format)
                    .with_layout_to(br::ImageLayout::TransferSrcOpt.from_undefined())
                    .color_memory_op(br::LoadOp::Clear, br::StoreOp::Store)],
                &[br::SubpassDescription2::new()
                    .colors(&[br::AttachmentReference2::color_attachment_opt(0)])],
                &[br::SubpassDependency2::new(
                    br::SubpassIndex::Internal(0),
                    br::SubpassIndex::External,
                )
                .of_execution(
                    br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    br::PipelineStageFlags::TRANSFER,
                )
                .of_memory(
                    br::AccessFlags::COLOR_ATTACHMENT.write,
                    br::AccessFlags::TRANSFER.read,
                )],
            ))
            .unwrap();
        gfx.dbg_set_name(&rp_grabbed, c"CompositeRenderer::rp[grabbed]");
        let rp_final = gfx
            .create_render_pass(&br::RenderPassCreateInfo2::new(
                &[br::AttachmentDescription2::new(rt_format)
                    .with_layout_to(br::ImageLayout::PresentSrc.from_undefined())
                    .color_memory_op(br::LoadOp::Clear, br::StoreOp::Store)],
                &[br::SubpassDescription2::new()
                    .colors(&[br::AttachmentReference2::color_attachment_opt(0)])],
                &[br::SubpassDependency2::new(
                    br::SubpassIndex::Internal(0),
                    br::SubpassIndex::External,
                )
                .of_execution(
                    br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    br::PipelineStageFlags(0),
                )
                .of_memory(
                    br::AccessFlags::COLOR_ATTACHMENT.write,
                    br::AccessFlags::MEMORY.read,
                )
                .by_region()],
            ))
            .unwrap();
        gfx.dbg_set_name(&rp_final, c"CompositeRenderer::rp[final]");
        let rp_continue_grabbed = gfx
            .create_render_pass(&br::RenderPassCreateInfo2::new(
                &[br::AttachmentDescription2::new(rt_format)
                    .with_layout_to(
                        br::ImageLayout::TransferSrcOpt.from(br::ImageLayout::TransferSrcOpt),
                    )
                    .color_memory_op(br::LoadOp::Load, br::StoreOp::Store)],
                &[br::SubpassDescription2::new()
                    .colors(&[br::AttachmentReference2::color_attachment_opt(0)])],
                &[br::SubpassDependency2::new(
                    br::SubpassIndex::Internal(0),
                    br::SubpassIndex::External,
                )
                .of_execution(
                    br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    br::PipelineStageFlags::TRANSFER,
                )
                .of_memory(
                    br::AccessFlags::COLOR_ATTACHMENT.write,
                    br::AccessFlags::TRANSFER.read,
                )],
            ))
            .unwrap();
        gfx.dbg_set_name(&rp_continue_grabbed, c"CompositeRenderer::rp[grabbed,cont]");
        let rp_continue_final = gfx
            .create_render_pass(&br::RenderPassCreateInfo2::new(
                &[br::AttachmentDescription2::new(rt_format)
                    .with_layout_to(
                        br::ImageLayout::PresentSrc.from(br::ImageLayout::TransferSrcOpt),
                    )
                    .color_memory_op(br::LoadOp::Load, br::StoreOp::Store)],
                &[br::SubpassDescription2::new()
                    .colors(&[br::AttachmentReference2::color_attachment_opt(0)])],
                &[br::SubpassDependency2::new(
                    br::SubpassIndex::Internal(0),
                    br::SubpassIndex::External,
                )
                .of_execution(
                    br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    br::PipelineStageFlags(0),
                )
                .of_memory(
                    br::AccessFlags::COLOR_ATTACHMENT.write,
                    br::AccessFlags::MEMORY.read,
                )
                .by_region()],
            ))
            .unwrap();
        gfx.dbg_set_name(&rp_continue_final, c"CompositeRenderer::rp[final,cont]");

        let buffer_size_hint = rt_buffers.size_hint();
        let buffer_size_hint = buffer_size_hint.1.unwrap_or(buffer_size_hint.0);
        let mut fbs_grabbed = Vec::with_capacity(buffer_size_hint);
        let mut fbs_final = Vec::with_capacity(buffer_size_hint);
        let mut fbs_continue_grabbed = Vec::with_capacity(buffer_size_hint);
        let mut fbs_continue_final = Vec::with_capacity(buffer_size_hint);
        for bb in rt_buffers {
            fbs_grabbed.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &rp_grabbed,
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_final.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &rp_final,
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_continue_grabbed.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &rp_continue_grabbed,
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_continue_final.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &rp_continue_final,
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
        }

        let sampler = br::SamplerObject::new(gfx, &br::SamplerCreateInfo::new()).unwrap();

        let dsl_input = br::DescriptorSetLayoutObject::new(
            gfx,
            &br::DescriptorSetLayoutCreateInfo::new(CompositeDescriptorSet::BINDINGS),
        )
        .unwrap();
        let dsl_input_backdrop = br::DescriptorSetLayoutObject::new(
            gfx,
            &br::DescriptorSetLayoutCreateInfo::new(&[br::DescriptorType::CombinedImageSampler
                .make_binding(0, 1)
                .only_for_fragment()]),
        )
        .unwrap();
        let pipeline_layout = br::PipelineLayoutObject::new(
            gfx,
            &br::PipelineLayoutCreateInfo::new(
                &[
                    dsl_input.as_transparent_ref(),
                    dsl_input_backdrop.as_transparent_ref(),
                ],
                PUSH_CONSTANT_RANGES,
            ),
        )
        .unwrap();

        let shader = gfx.require_shader("composite.spv");
        let shader_stages = [
            shader.on_stage(br::ShaderStage::Vertex, c"vertMain"),
            shader.on_stage(br::ShaderStage::Fragment, c"fragMain"),
        ];
        let viewports = [rt_size
            .into_rect(br::Offset2D::ZERO)
            .make_viewport(0.0..1.0)];
        let scissors = [rt_size.into_rect(br::Offset2D::ZERO)];
        let vp_state = br::PipelineViewportStateCreateInfo::new_array(&viewports, &scissors);
        let dyn_state =
            br::PipelineDynamicStateCreateInfo::new(&[br::vk::VK_DYNAMIC_STATE_SCISSOR]);
        let [
            pipeline_grabbed,
            pipeline_final,
            pipeline_continue_grabbed,
            pipeline_continue_final,
        ] = gfx
            .create_graphics_pipelines_array(&[
                br::GraphicsPipelineCreateInfo::new(
                    &pipeline_layout,
                    rp_grabbed.subpass(0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &pipeline_layout,
                    rp_final.subpass(0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &pipeline_layout,
                    rp_continue_grabbed.subpass(0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &pipeline_layout,
                    rp_continue_final.subpass(0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
            ])
            .unwrap();
        gfx.dbg_set_name(&pipeline_grabbed, c"Composite Pipeline[grabbed]");
        gfx.dbg_set_name(&pipeline_final, c"Composite Pipeline[to final]");
        gfx.dbg_set_name(
            &pipeline_continue_grabbed,
            c"Composite Pipeline[grabbed, continue]",
        );
        gfx.dbg_set_name(
            &pipeline_continue_final,
            c"Composite Pipeline[final, continue]",
        );

        let backdrop_buffers =
            Vec::<br::ImageViewObject<br::ImageObject<&Graphics>>>::with_capacity(
                Self::INITIAL_BACKDROP_BUFFER_COUNT,
            );
        let backdrop_buffer_memory = br::DeviceMemoryObject::new(
            gfx,
            &br::MemoryAllocateInfo::new(10, gfx.find_device_local_memory_index(!0).unwrap()),
        )
        .unwrap();
        let backdrop_blur_destination_fbs = Vec::with_capacity(Self::INITIAL_BACKDROP_BUFFER_COUNT);

        let mut grab_buffer = br::ImageObject::new(
            gfx,
            &br::ImageCreateInfo::new(rt_size, rt_format)
                .with_usage(br::ImageUsageFlags::SAMPLED | br::ImageUsageFlags::TRANSFER_DEST),
        )
        .unwrap();
        let grab_buffer_memory =
            gfx.alloc_device_local_memory_for_requirements(&grab_buffer.requirements());
        grab_buffer.bind(&grab_buffer_memory, 0).unwrap();
        let grab_buffer = br::ImageViewBuilder::new(
            grab_buffer,
            br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
        )
        .create()
        .unwrap();

        let input_backdrop_descriptor_pool = br::DescriptorPoolObject::new(
            gfx,
            &br::DescriptorPoolCreateInfo::new(
                16,
                &[br::DescriptorType::CombinedImageSampler
                    .make_size(Self::INITIAL_BACKDROP_BUFFER_COUNT as _)],
            ),
        )
        .unwrap();
        let input_backdrop_descriptor_sets =
            Vec::<br::DescriptorSet>::with_capacity(Self::INITIAL_BACKDROP_BUFFER_COUNT);

        let instance_manager = CompositeInstanceManager::new(gfx);
        let backdrop_fx_blur_processor = BackdropEffectBlurProcessor::new(gfx, rt_size, rt_format);

        let mut fixed_descriptor_pool = br::DescriptorPoolObject::new(
            gfx,
            &br::DescriptorPoolCreateInfo::new(
                (1 + backdrop_fx_blur_processor.fixed_descriptor_set_count()) as _,
                &[
                    br::DescriptorType::CombinedImageSampler.make_size(
                        (2 + backdrop_fx_blur_processor.fixed_descriptor_set_count()) as _,
                    ),
                    br::DescriptorType::UniformBuffer.make_size(1),
                    br::DescriptorType::StorageBuffer.make_size(2),
                ],
            ),
        )
        .unwrap();
        let [alphamask_group_input_descriptor_set] = fixed_descriptor_pool
            .alloc_array(&[dsl_input.as_transparent_ref()])
            .unwrap();
        let blur_fixed_descriptor_sets =
            backdrop_fx_blur_processor.alloc_fixed_descriptor_sets(&mut fixed_descriptor_pool);

        let mut descriptor_writes = vec![
            CompositeDescriptorSet::set_instance_buffer(
                alphamask_group_input_descriptor_set,
                br::DescriptorBufferInfo::new(
                    instance_manager.buffer_transparent_ref(),
                    0..(core::mem::size_of::<CompositeInstanceData>() * instance_manager.capacity)
                        as _,
                ),
            ),
            CompositeDescriptorSet::set_gradient_buffer(
                alphamask_group_input_descriptor_set,
                br::DescriptorBufferInfo::new(
                    br::VkHandleRef::from_raw_ref(&shared_buffers.gradient_data_buffer),
                    0..(core::mem::size_of::<GradientData>() * shared_buffers.capacity_gradient)
                        as _,
                ),
            ),
            CompositeDescriptorSet::set_streaming_buffer(
                alphamask_group_input_descriptor_set,
                br::DescriptorBufferInfo::new(
                    instance_manager.streaming_buffer_transparent_ref(),
                    0..core::mem::size_of::<CompositeStreamingData>() as _,
                ),
            ),
            CompositeDescriptorSet::set_texture_atlas(
                alphamask_group_input_descriptor_set,
                br::DescriptorImageInfo::new(&mask_atlas, br::ImageLayout::ShaderReadOnlyOpt)
                    .with_sampler(&sampler),
                br::DescriptorImageInfo::new(&color_atlas, br::ImageLayout::ShaderReadOnlyOpt)
                    .with_sampler(&sampler),
            ),
        ];
        backdrop_fx_blur_processor.write_input_descriptor_sets(
            &mut descriptor_writes,
            &grab_buffer,
            &blur_fixed_descriptor_sets,
        );
        gfx.update_descriptor_sets(&descriptor_writes, &[]);

        let (grab_buffer_view, grab_buffer) = grab_buffer.unmanage();

        Self {
            rp_grabbed: rp_grabbed.unmanage().0,
            rp_final: rp_final.unmanage().0,
            rp_continue_grabbed: rp_continue_grabbed.unmanage().0,
            rp_continue_final: rp_continue_final.unmanage().0,
            fbs_grabbed: fbs_grabbed.into_iter().map(|x| x.unmanage().0).collect(),
            fbs_final: fbs_final.into_iter().map(|x| x.unmanage().0).collect(),
            fbs_continue_grabbed: fbs_continue_grabbed
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
            fbs_continue_final: fbs_continue_final
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
            sampler: sampler.unmanage().0,
            dsl_input: dsl_input.unmanage().0,
            dsl_input_backdrop: dsl_input_backdrop.unmanage().0,
            pipeline_layout: pipeline_layout.unmanage().0,
            shader: shader.unmanage().0,
            pipeline_grabbed: pipeline_grabbed.unmanage().0,
            pipeline_final: pipeline_final.unmanage().0,
            pipeline_continue_grabbed: pipeline_continue_grabbed.unmanage().0,
            pipeline_continue_final: pipeline_continue_final.unmanage().0,
            grab_buffer: grab_buffer.unmanage().0,
            grab_buffer_view,
            grab_buffer_memory: grab_buffer_memory.unmanage().0,
            backdrop_buffers: backdrop_buffers
                .into_iter()
                .map(|x| {
                    let (v, r) = x.unmanage();
                    let r = r.unmanage().0;

                    (r, v)
                })
                .collect(),
            backdrop_buffer_memory: backdrop_buffer_memory.unmanage().0,
            backdrop_blur_destination_fbs,
            backdrop_buffers_invalidated: true,
            input_backdrop_descriptor_pool: input_backdrop_descriptor_pool.unmanage().0,
            input_backdrop_descriptor_sets,
            input_backdrop_descriptor_pool_capacity: Self::INITIAL_BACKDROP_BUFFER_COUNT,
            backdrop_fx_blur_processor,
            fixed_descriptor_pool: fixed_descriptor_pool.unmanage().0,
            alphamask_group_input_descriptor_set,
            blur_fixed_descriptor_sets,
            instance_manager,
        }
    }

    pub fn update<Event>(
        &mut self,
        gfx: &Graphics,
        tree: &mut CompositeTreeRender<Event>,
        root: CompositeTreeRef,
        rt_size: br::Extent2D,
        ui_render_scale: f32,
        font_set: &FontSet,
        mask_atlas: &mut MaskTextureAtlasManager,
        color_atlas: &ColorTextureAtlasManager,
        mask_atlas_rects: &[AtlasRect],
        vector_raster_state: &mut VectorRasterizationState,
        on_event: impl FnMut(Event),
        current_sec: f32,
    ) -> CompositeRenderingData {
        let r = self.instance_manager.range_all();
        let flush_required = self.instance_manager.memory_stg_requires_explicit_flush();
        let ptr = MappedStagingMemory(
            unsafe {
                br::vkfn_wrapper::map_memory(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(self.instance_manager.memory_stg),
                    0..self.instance_manager.available_byte_length() as _,
                    0,
                )
                .expect("comopsite.instances.stg.map")
            },
            self.instance_manager.memory_stg,
            gfx,
        );

        let mut inst_builder = CompositeRenderingInstructionBuilder::new(rt_size);
        unsafe {
            tree.update(
                root,
                &mut CompositeInstanceEmitter {
                    manager: &mut self.instance_manager,
                    mapped_ptr: ptr.ptr(),
                },
                &mut inst_builder,
                rt_size,
                ui_render_scale,
                current_sec,
                font_set,
                mask_atlas,
                color_atlas,
                mask_atlas_rects,
                vector_raster_state,
                on_event,
            )
        };

        if flush_required {
            unsafe {
                gfx.flush_mapped_memory_ranges(&[br::MappedMemoryRange::new_raw(
                    self.instance_manager.memory_stg,
                    r.start as _,
                    (r.end - r.start) as _,
                )])
                .expect("composite.instance.stg.flush");
            }
        }

        inst_builder.build()
    }

    pub fn update_streaming_data(&mut self, gfx: &Graphics, data: CompositeStreamingData) {
        let h = self.instance_manager.streaming_memory_raw_handle();
        let flush_required = self.instance_manager.streaming_memory_requires_flush();
        let ptr = unsafe {
            self.instance_manager
                .map_streaming(gfx)
                .expect("composite.streaming,map")
        };
        unsafe {
            core::ptr::write(ptr.ptr().cast::<CompositeStreamingData>(), data);
        }
        if flush_required {
            unsafe {
                gfx.flush_mapped_memory_ranges(&[br::MappedMemoryRange::new_raw(
                    h,
                    0,
                    core::mem::size_of::<CompositeStreamingData>() as _,
                )])
                .expect("composite.streaming.flush");
            }
        }
        drop(ptr);
    }

    pub fn sync_buffer<'r>(&self, r: br::CmdRecord<'r>) -> br::CmdRecord<'r> {
        self.instance_manager.sync_buffer(r)
    }

    #[inline]
    fn release_all_framebuffers(
        gfx_device: &(impl br::VkHandle<Handle = br::vk::VkDevice> + ?Sized),
        fbs: &mut Vec<br::vk::VkFramebuffer>,
    ) {
        for x in fbs.drain(..) {
            unsafe {
                br::vkfn_wrapper::destroy_framebuffer(
                    gfx_device.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
        }
    }

    pub fn recreate_rt_resources<'s, 'b>(
        &'s mut self,
        gfx: &Graphics,
        rt_format: br::Format,
        rt_buffers: impl Iterator<Item = br::VkHandleRef<'b, br::vk::VkImageView>>,
        rt_size: br::Extent2D,
        descriptor_writes: &mut Vec<br::DescriptorSetWriteInfo<'s>>,
    ) {
        let buffer_size_hint = rt_buffers.size_hint();
        let buffer_size_hint = buffer_size_hint.1.unwrap_or(buffer_size_hint.0);

        Self::release_all_framebuffers(gfx, &mut self.fbs_grabbed);
        Self::release_all_framebuffers(gfx, &mut self.fbs_final);
        Self::release_all_framebuffers(gfx, &mut self.fbs_continue_grabbed);
        Self::release_all_framebuffers(gfx, &mut self.fbs_continue_final);
        let mut fbs_grabbed = Vec::with_capacity(buffer_size_hint);
        let mut fbs_final = Vec::with_capacity(buffer_size_hint);
        let mut fbs_continue_grabbed = Vec::with_capacity(buffer_size_hint);
        let mut fbs_continue_final = Vec::with_capacity(buffer_size_hint);
        for bb in rt_buffers {
            fbs_grabbed.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &unsafe { br::VkHandleRef::dangling(self.rp_grabbed) },
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_final.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &unsafe { br::VkHandleRef::dangling(self.rp_final) },
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_continue_grabbed.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &unsafe { br::VkHandleRef::dangling(self.rp_continue_grabbed) },
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
            fbs_continue_final.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &unsafe { br::VkHandleRef::dangling(self.rp_continue_final) },
                        &[bb.as_transparent_ref()],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap(),
            );
        }

        self.backdrop_buffers_invalidated = true;

        unsafe {
            // release first
            br::vkfn_wrapper::destroy_image_view(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer_view),
                None,
            );
            br::vkfn_wrapper::destroy_image(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer),
                None,
            );
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.grab_buffer_memory),
                None,
            );
        }
        let mut grab_buffer = br::ImageObject::new(
            gfx,
            &br::ImageCreateInfo::new(rt_size, rt_format)
                .with_usage(br::ImageUsageFlags::SAMPLED | br::ImageUsageFlags::TRANSFER_DEST),
        )
        .unwrap();
        let grab_buffer_memory =
            gfx.alloc_device_local_memory_for_requirements(&grab_buffer.requirements());
        grab_buffer.bind(&grab_buffer_memory, 0).unwrap();
        let grab_buffer = br::ImageViewBuilder::new(
            grab_buffer,
            br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
        )
        .create()
        .unwrap();
        let (v, r) = grab_buffer.unmanage();
        self.grab_buffer_view = v;
        self.grab_buffer = r.unmanage().0;
        self.grab_buffer_memory = grab_buffer_memory.unmanage().0;

        unsafe {
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_grabbed),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_final),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_continue_grabbed),
                None,
            );
            br::vkfn_wrapper::destroy_pipeline(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_continue_final),
                None,
            );
        }
        let shader_stages = [
            br::PipelineShaderStage::new(
                br::ShaderStage::Vertex,
                br::VkHandleRef::from_raw_ref(&self.shader),
                c"vertMain",
            ),
            br::PipelineShaderStage::new(
                br::ShaderStage::Fragment,
                br::VkHandleRef::from_raw_ref(&self.shader),
                c"fragMain",
            ),
        ];
        let viewports = [rt_size
            .into_rect(br::Offset2D::ZERO)
            .make_viewport(0.0..1.0)];
        let scissors = [rt_size.into_rect(br::Offset2D::ZERO)];
        let vp_state = br::PipelineViewportStateCreateInfo::new_array(&viewports, &scissors);
        let dyn_state =
            br::PipelineDynamicStateCreateInfo::new(&[br::vk::VK_DYNAMIC_STATE_SCISSOR]);
        let [
            pipeline_grabbed,
            pipeline_final,
            pipeline_continue_grabbed,
            pipeline_continue_final,
        ] = gfx
            .create_graphics_pipelines_array(&[
                br::GraphicsPipelineCreateInfo::new(
                    &unsafe { br::VkHandleRef::dangling(self.pipeline_layout) },
                    br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_grabbed), 0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &unsafe { br::VkHandleRef::dangling(self.pipeline_layout) },
                    br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_final), 0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &unsafe { br::VkHandleRef::dangling(self.pipeline_layout) },
                    br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_continue_grabbed), 0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
                br::GraphicsPipelineCreateInfo::new(
                    &unsafe { br::VkHandleRef::dangling(self.pipeline_layout) },
                    br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_continue_final), 0),
                    &shader_stages,
                    Self::PIPELINE_VI_STATE,
                    Self::PIPELINE_IA_STATE,
                    &vp_state,
                    Self::PIPELINE_RASTER_STATE,
                    Self::PIPELINE_BLEND_STATE,
                )
                .set_multisample_state(MS_STATE_EMPTY)
                .set_dynamic_state(&dyn_state),
            ])
            .unwrap();
        gfx.dbg_set_name(&pipeline_grabbed, c"Composite Pipeline[grabbed]");
        gfx.dbg_set_name(&pipeline_final, c"Composite Pipeline[to final]");
        gfx.dbg_set_name(
            &pipeline_continue_grabbed,
            c"Composite Pipeline[grabbed, continue]",
        );
        gfx.dbg_set_name(
            &pipeline_continue_final,
            c"Composite Pipeline[final, continue]",
        );
        self.pipeline_grabbed = pipeline_grabbed.unmanage().0;
        self.pipeline_final = pipeline_final.unmanage().0;
        self.pipeline_continue_grabbed = pipeline_continue_grabbed.unmanage().0;
        self.pipeline_continue_final = pipeline_continue_final.unmanage().0;

        self.backdrop_fx_blur_processor
            .recreate_rt_resources(gfx, rt_size, rt_format);
        self.backdrop_fx_blur_processor.write_input_descriptor_sets(
            descriptor_writes,
            br::VkHandleRef::from_raw_ref(&self.grab_buffer_view),
            &self.blur_fixed_descriptor_sets,
        );

        self.fbs_grabbed
            .extend(fbs_grabbed.into_iter().map(|x| x.unmanage().0));
        self.fbs_final
            .extend(fbs_final.into_iter().map(|x| x.unmanage().0));
        self.fbs_continue_grabbed
            .extend(fbs_continue_grabbed.into_iter().map(|x| x.unmanage().0));
        self.fbs_continue_final
            .extend(fbs_continue_final.into_iter().map(|x| x.unmanage().0));
    }

    pub fn prepare_input_backdrop_descriptor_sets(
        &mut self,
        gfx: &Graphics,
        required_count: usize,
    ) {
        let object_count = required_count.max(1);

        if object_count == self.input_backdrop_descriptor_sets.len() {
            // no changes
            return;
        }

        if object_count > self.input_backdrop_descriptor_pool_capacity {
            // resize pool

            self.input_backdrop_descriptor_pool = br::DescriptorPoolObject::new(
                gfx,
                &br::DescriptorPoolCreateInfo::new(
                    object_count as _,
                    &[br::DescriptorType::CombinedImageSampler.make_size(object_count as _)],
                ),
            )
            .unwrap()
            .unmanage()
            .0;
            self.input_backdrop_descriptor_pool_capacity = object_count;
        } else {
            // just reset
            unsafe {
                br::vkfn_wrapper::reset_descriptor_pool(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(self.input_backdrop_descriptor_pool),
                    0,
                )
                .unwrap();
            }
        }

        let mut input_backdrop_descriptor_sets =
            Vec::<br::DescriptorSet>::with_capacity(object_count);
        unsafe {
            br::vkfn_wrapper::allocate_descriptor_sets(
                gfx.as_transparent_ref(),
                &br::vk::VkDescriptorSetAllocateInfo {
                    sType: br::vk::VkDescriptorSetAllocateInfo::TYPE,
                    pNext: core::ptr::null(),
                    descriptorPool: self.input_backdrop_descriptor_pool,
                    descriptorSetCount: object_count as _,
                    pSetLayouts: core::iter::repeat_n(self.dsl_input_backdrop, object_count)
                        .collect::<Vec<_>>()
                        .as_ptr(),
                },
                input_backdrop_descriptor_sets.spare_capacity_mut(),
            )
            .expect("input_backdrop_descriptor_sets.realloc");
            input_backdrop_descriptor_sets.set_len(object_count);
        }

        self.input_backdrop_descriptor_sets.clear();
        self.input_backdrop_descriptor_sets
            .extend(input_backdrop_descriptor_sets);
        self.backdrop_buffers_invalidated = true;
    }

    pub fn update_backdrop_resources(
        &mut self,
        gfx: &Graphics,
        rt_format: br::Format,
        rt_size: br::Extent2D,
        unused: bool,
    ) -> bool {
        if !self.backdrop_buffers_invalidated {
            // no changes
            return false;
        }

        Self::release_all_framebuffers(gfx, &mut self.backdrop_blur_destination_fbs);
        unsafe {
            for (r, v) in self.backdrop_buffers.drain(..) {
                br::vkfn_wrapper::destroy_image_view(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(v),
                    None,
                );
                br::vkfn_wrapper::destroy_image(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(r),
                    None,
                );
            }

            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.backdrop_buffer_memory),
                None,
            );
        }

        let backdrop_count = self.input_backdrop_descriptor_sets.len();
        let mut image_objects = Vec::with_capacity(backdrop_count);
        let mut offsets = Vec::with_capacity(backdrop_count);
        let mut top = 0u64;
        let mut memory_index_mask = !0u32;
        for _ in 0..backdrop_count {
            let image = br::ImageObject::new(
                gfx,
                &br::ImageCreateInfo::new(rt_size, rt_format).with_usage(
                    br::ImageUsageFlags::SAMPLED
                        | br::ImageUsageFlags::COLOR_ATTACHMENT
                        | br::ImageUsageFlags::TRANSFER_DEST,
                ),
            )
            .unwrap();
            let req = image.requirements();
            assert!(req.alignment.is_power_of_two());
            let offset = (top + req.alignment - 1) & !(req.alignment - 1);
            top = offset + req.size;
            memory_index_mask &= req.memoryTypeBits;

            offsets.push(offset);
            image_objects.push(image);
        }
        let Some(memindex) = gfx.find_device_local_memory_index(memory_index_mask) else {
            tracing::error!(
                memory_index_mask,
                "no suitable memory for composition backdrop buffers"
            );
            std::process::exit(1);
        };
        let backdrop_buffer_memory =
            br::DeviceMemoryObject::new(gfx, &br::MemoryAllocateInfo::new(top.max(64), memindex))
                .unwrap();
        for (n, (mut r, o)) in image_objects
            .into_iter()
            .zip(offsets.into_iter())
            .enumerate()
        {
            r.bind(&backdrop_buffer_memory, o as _).unwrap();
            gfx.dbg_set_name(&r, &unsafe {
                std::ffi::CString::from_vec_unchecked(format!("backdrop buffer #{n}").into_bytes())
            });
            let o = br::ImageViewBuilder::new(
                r,
                br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
            )
            .create()
            .unwrap();

            let (v, r) = o.unmanage();
            self.backdrop_buffers.push((r.unmanage().0, v));
        }
        unsafe {
            core::ptr::write(
                &mut self.backdrop_buffer_memory,
                backdrop_buffer_memory.unmanage().0,
            );
        }

        self.backdrop_blur_destination_fbs
            .extend(self.backdrop_buffers.iter().map(|b| {
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        &self.backdrop_fx_blur_processor.final_render_pass(),
                        &[unsafe { br::VkHandleRef::dangling(b.1) }],
                        rt_size.width,
                        rt_size.height,
                    ),
                )
                .unwrap()
                .unmanage()
                .0
            }));

        gfx.update_descriptor_sets(
            &self
                .backdrop_buffers
                .iter()
                .zip(self.input_backdrop_descriptor_sets.iter())
                .map(|(v, d)| {
                    d.binding_at(0)
                        .write(br::DescriptorContents::CombinedImageSampler(vec![
                            br::DescriptorImageInfo::new(
                                br::VkHandleRef::from_raw_ref(&v.1),
                                br::ImageLayout::ShaderReadOnlyOpt,
                            )
                            .with_sampler(br::VkHandleRef::from_raw_ref(&self.sampler)),
                        ]))
                })
                .collect::<Vec<_>>(),
            &[],
        );

        if unused {
            // backdrop bufferを結局つかわない場合は0番目のImageLayoutだけ変えておく(Warning対策)
            let mut cp = br::CommandPoolObject::new(
                gfx,
                &br::CommandPoolCreateInfo::new(gfx.present_queue_family_index()).transient(),
            )
            .expect("cp.create");
            let mut cb = br::CommandBufferObject::alloc(
                gfx,
                &br::CommandBufferAllocateInfo::new(&mut cp, 1, br::CommandBufferLevel::Primary),
            )
            .expect("cb.create");
            unsafe {
                cb[0]
                    .begin(&br::CommandBufferBeginInfo::new())
                    .expect("cb.begin")
            }
            .inject(|r| {
                gfx.cmd_pipeline_barrier(
                    r,
                    &br::DependencyInfo::new(
                        &[],
                        &[],
                        &[br::ImageMemoryBarrier2::new(
                            br::VkHandleRef::from_raw_ref(&self.backdrop_buffers[0].0),
                            br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
                        )
                        .transit_to(br::ImageLayout::ShaderReadOnlyOpt.from_undefined())],
                    ),
                )
            })
            .end()
            .expect("cb.end");
            let mut q = gfx.queue(gfx.present_queue_family_index(), 0);
            q.submit(
                &[br::SubmitInfo::new(
                    &[],
                    &[],
                    &[cb[0].as_transparent_ref()],
                    &[],
                )],
                None,
            )
            .expect("cb.submit");
            q.wait().expect("cb.submit.wait");
        }

        self.backdrop_buffers_invalidated = false;
        true
    }

    pub fn rebind_glyph_atlas<'r>(
        &'r self,
        new_atlas: &'r (impl br::VkHandle<Handle = br::vk::VkImageView> + ?Sized),
        new_color_atlas: &'r (impl br::VkHandle<Handle = br::vk::VkImageView> + ?Sized),
        descriptor_writes: &mut Vec<br::DescriptorSetWriteInfo<'r>>,
    ) {
        descriptor_writes.push(CompositeDescriptorSet::set_texture_atlas(
            self.alphamask_group_input_descriptor_set,
            br::DescriptorImageInfo::new(new_atlas, br::ImageLayout::ShaderReadOnlyOpt)
                .with_sampler(br::VkHandleRef::from_raw_ref(&self.sampler)),
            br::DescriptorImageInfo::new(new_color_atlas, br::ImageLayout::ShaderReadOnlyOpt)
                .with_sampler(br::VkHandleRef::from_raw_ref(&self.sampler)),
        ));
    }

    pub fn select_pipeline<'r>(
        &'r self,
        requirements: &RenderPassRequirements,
    ) -> &'r br::VkHandleRef<'r, br::vk::VkPipeline> {
        let continued = requirements.contains(RenderPassRequirements::CONTINUTED);
        let after_grab = requirements.contains(RenderPassRequirements::AFTER_GRAB);

        match (continued, after_grab) {
            (false, false) => br::VkHandleRef::from_raw_ref(&self.pipeline_final),
            (true, false) => br::VkHandleRef::from_raw_ref(&self.pipeline_continue_final),
            (false, true) => br::VkHandleRef::from_raw_ref(&self.pipeline_grabbed),
            (true, true) => br::VkHandleRef::from_raw_ref(&self.pipeline_continue_grabbed),
        }
    }

    pub fn select_subpass<'r>(
        &'r self,
        requirements: &RenderPassRequirements,
    ) -> br::SubpassRef<'r, impl br::VkHandle<Handle = br::vk::VkRenderPass> + ?Sized> {
        let continued = requirements.contains(RenderPassRequirements::CONTINUTED);
        let after_grab = requirements.contains(RenderPassRequirements::AFTER_GRAB);

        match (continued, after_grab) {
            (false, false) => br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_final), 0),
            (true, false) => {
                br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_continue_final), 0)
            }
            (false, true) => br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_grabbed), 0),
            (true, true) => {
                br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_continue_grabbed), 0)
            }
        }
    }

    pub fn select_render_pass_and_frame_buffer<'r>(
        &'r self,
        requirements: &RenderPassRequirements,
        backbuffer_index: usize,
    ) -> (
        &'r br::VkHandleRef<'r, br::vk::VkRenderPass>,
        &'r br::VkHandleRef<'r, br::vk::VkFramebuffer>,
    ) {
        let continued = requirements.contains(RenderPassRequirements::CONTINUTED);
        let after_grab = requirements.contains(RenderPassRequirements::AFTER_GRAB);

        match (continued, after_grab) {
            (false, false) => (
                br::VkHandleRef::from_raw_ref(&self.rp_final),
                br::VkHandleRef::from_raw_ref(&self.fbs_final[backbuffer_index]),
            ),
            (true, false) => (
                br::VkHandleRef::from_raw_ref(&self.rp_continue_final),
                br::VkHandleRef::from_raw_ref(&self.fbs_continue_final[backbuffer_index]),
            ),
            (false, true) => (
                br::VkHandleRef::from_raw_ref(&self.rp_grabbed),
                br::VkHandleRef::from_raw_ref(&self.fbs_grabbed[backbuffer_index]),
            ),
            (true, true) => (
                br::VkHandleRef::from_raw_ref(&self.rp_continue_grabbed),
                br::VkHandleRef::from_raw_ref(&self.fbs_continue_grabbed[backbuffer_index]),
            ),
        }
    }

    #[inline]
    pub fn subpass_final<'r>(
        &'r self,
    ) -> br::SubpassRef<'r, impl br::VkHandle<Handle = br::vk::VkRenderPass> + ?Sized> {
        br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_final), 0)
    }

    #[inline]
    pub fn subpass_continue_final<'r>(
        &'r self,
    ) -> br::SubpassRef<'r, impl br::VkHandle<Handle = br::vk::VkRenderPass> + ?Sized> {
        br::SubpassRef(br::VkHandleRef::from_raw_ref(&self.rp_continue_final), 0)
    }

    pub fn prepare_custom_render(
        &self,
        render_data: &CompositeRenderingData,
        rt_size: br::Extent2D,
        mut callback: impl FnMut(CustomRenderToken, CustomRenderContext),
    ) {
        let mut rpt_pointer = 0;

        for x in render_data.instructions.iter() {
            match *x {
                CompositeRenderingInstruction::DrawInstanceRange { .. } => {}
                CompositeRenderingInstruction::InsertCustomRenderCommands(token, _, _) => {
                    let active_pass = self.select_subpass(&render_data.render_passes[rpt_pointer]);
                    callback(
                        token,
                        CustomRenderContext {
                            rt_size,
                            active_render_pass: active_pass.0.native_ptr(),
                            active_subpass_index: active_pass.1,
                        },
                    );
                }
                CompositeRenderingInstruction::SetClip { .. } => {}
                CompositeRenderingInstruction::ClearClip(_) => {}
                CompositeRenderingInstruction::GrabBackdrop => {
                    rpt_pointer += 1;
                }
                CompositeRenderingInstruction::GenerateBackdropBlur { .. } => {}
            };
        }
    }
}

pub struct BoundCompositeRenderer<'d> {
    core: CompositeRenderer,
    device: &'d Graphics,
}
impl Drop for BoundCompositeRenderer<'_> {
    fn drop(&mut self) {
        unsafe {
            self.core.drop(self.device);
        }
    }
}
impl core::ops::Deref for BoundCompositeRenderer<'_> {
    type Target = CompositeRenderer;

    fn deref(&self) -> &Self::Target {
        &self.core
    }
}
impl core::ops::DerefMut for BoundCompositeRenderer<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.core
    }
}
impl<'d> BoundCompositeRenderer<'d> {
    pub fn new<'b>(
        device: &'d Graphics,
        shared_buffers: &CompositeSharedBuffers,
        mask_atlas: br::VkHandleRef<br::vk::VkImageView>,
        color_atlas: br::VkHandleRef<br::vk::VkImageView>,
        rt_format: br::Format,
        rt_size: br::Extent2D,
        back_buffer_views: impl Iterator<Item = br::VkHandleRef<'b, br::vk::VkImageView>>,
    ) -> Self {
        Self {
            core: CompositeRenderer::new(
                device,
                shared_buffers,
                mask_atlas,
                color_atlas,
                rt_format,
                back_buffer_views,
                rt_size,
            ),
            device,
        }
    }
}

struct CompositeDescriptorSet {}
impl CompositeDescriptorSet {
    pub const BINDINGS: &[br::DescriptorSetLayoutBinding<'static>] = &[
        // instance data
        br::DescriptorType::StorageBuffer
            .make_binding(0, 1)
            .for_shader_stage(
                br::vk::VK_SHADER_STAGE_VERTEX_BIT | br::vk::VK_SHADER_STAGE_FRAGMENT_BIT,
            ),
        // gradient data
        br::DescriptorType::StorageBuffer
            .make_binding(1, 1)
            .for_shader_stage(
                br::vk::VK_SHADER_STAGE_VERTEX_BIT | br::vk::VK_SHADER_STAGE_FRAGMENT_BIT,
            ),
        // streaming data
        br::DescriptorType::UniformBuffer
            .make_binding(2, 1)
            .only_for_vertex(),
        // texture atlas(mono/color)
        br::DescriptorType::CombinedImageSampler
            .make_binding(3, 2)
            .only_for_fragment(),
    ];

    #[inline(always)]
    pub fn set_instance_buffer<'s>(
        set: br::DescriptorSet,
        info: br::DescriptorBufferInfo<'s>,
    ) -> br::DescriptorSetWriteInfo<'s> {
        set.binding_at(0)
            .write(br::DescriptorContents::StorageBuffer(vec![info]))
    }

    #[inline(always)]
    pub fn set_gradient_buffer<'s>(
        set: br::DescriptorSet,
        info: br::DescriptorBufferInfo<'s>,
    ) -> br::DescriptorSetWriteInfo<'s> {
        set.binding_at(1)
            .write(br::DescriptorContents::StorageBuffer(vec![info]))
    }

    #[inline(always)]
    pub fn set_streaming_buffer<'s>(
        set: br::DescriptorSet,
        info: br::DescriptorBufferInfo<'s>,
    ) -> br::DescriptorSetWriteInfo<'s> {
        set.binding_at(2)
            .write(br::DescriptorContents::UniformBuffer(vec![info]))
    }

    #[inline(always)]
    pub fn set_texture_atlas<'s>(
        set: br::DescriptorSet,
        info_mono: br::DescriptorImageInfo<'s>,
        info_color: br::DescriptorImageInfo<'s>,
    ) -> br::DescriptorSetWriteInfo<'s> {
        set.binding_at(3)
            .write(br::DescriptorContents::CombinedImageSampler(vec![
                info_mono, info_color,
            ]))
    }
}

pub(super) struct BackdropEffectBlurProcessor {
    render_pass: br::vk::VkRenderPass,
    temporal_buffers: Vec<(br::vk::VkImage, br::vk::VkImageView)>,
    temporal_buffer_memory: br::vk::VkDeviceMemory,
    downsample_pass_fbs: Vec<br::vk::VkFramebuffer>,
    upsample_pass_fixed_fbs: Vec<br::vk::VkFramebuffer>,
    sampler: br::vk::VkSampler,
    input_dsl: br::vk::VkDescriptorSetLayout,
    pipeline_layout: br::vk::VkPipelineLayout,
    downsample_pipelines: Vec<br::vk::VkPipeline>,
    upsample_pipelines: Vec<br::vk::VkPipeline>,
}
impl BackdropEffectBlurProcessor {
    unsafe fn drop(&mut self, gfx: &Graphics) {
        unsafe {
            self.destroy_framebuffers(gfx);

            for x in self.upsample_pipelines.drain(..) {
                br::vkfn_wrapper::destroy_pipeline(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
            for x in self.downsample_pipelines.drain(..) {
                br::vkfn_wrapper::destroy_pipeline(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
            br::vkfn_wrapper::destroy_pipeline_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.pipeline_layout),
                None,
            );
            br::vkfn_wrapper::destroy_descriptor_set_layout(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.input_dsl),
                None,
            );
            br::vkfn_wrapper::destroy_sampler(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.sampler),
                None,
            );

            for (r, v) in self.temporal_buffers.drain(..) {
                br::vkfn_wrapper::destroy_image_view(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(v),
                    None,
                );
                br::vkfn_wrapper::destroy_image(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(r),
                    None,
                );
            }
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.temporal_buffer_memory),
                None,
            );

            br::vkfn_wrapper::destroy_render_pass(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.render_pass),
                None,
            );
        }
    }

    #[tracing::instrument(name = "BackdropEffectBlurProcessor::new", skip(gfx))]
    fn new(gfx: &Graphics, rt_size: br::Extent2D, rt_format: br::Format) -> Self {
        let render_pass = gfx
            .create_render_pass(&br::RenderPassCreateInfo2::new(
                &[br::AttachmentDescription2::new(rt_format)
                    .with_layout_to(br::ImageLayout::ShaderReadOnlyOpt.from_undefined())
                    .color_memory_op(br::LoadOp::DontCare, br::StoreOp::Store)],
                &[br::SubpassDescription2::new()
                    .colors(&[br::AttachmentReference2::color_attachment_opt(0)])],
                &[br::SubpassDependency2::new(
                    br::SubpassIndex::Internal(0),
                    br::SubpassIndex::External,
                )
                .of_memory(
                    br::AccessFlags::COLOR_ATTACHMENT.write,
                    br::AccessFlags::SHADER.read,
                )
                .of_execution(
                    br::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    br::PipelineStageFlags::FRAGMENT_SHADER,
                )],
            ))
            .unwrap();
        gfx.dbg_set_name(
            &render_pass,
            c"Composite BackdropFx(Blur) ProcessRenderPass",
        );

        let mut temporal_buffers = Vec::with_capacity(BLUR_SAMPLE_STEPS);
        let temporal_buffer_memory =
            Self::create_temporal_buffers(gfx, rt_size, rt_format, &mut temporal_buffers);

        let (downsample_pass_fbs, upsample_pass_fixed_fbs) =
            Self::create_framebuffers(gfx, &temporal_buffers, &render_pass, rt_size);

        let sampler = match br::SamplerObject::new(
            gfx,
            &br::SamplerCreateInfo::new()
                .filter(br::FilterMode::Linear, br::FilterMode::Linear)
                .addressing(
                    br::AddressingMode::MirroredRepeat,
                    br::AddressingMode::MirroredRepeat,
                    br::AddressingMode::MirroredRepeat,
                ),
        ) {
            Ok(x) => x,
            Err(e) => {
                tracing::error!(reason = ?e, "blur sampler creation failed");
                std::process::abort();
            }
        };
        let input_dsl = match br::DescriptorSetLayoutObject::new(
            gfx,
            &br::DescriptorSetLayoutCreateInfo::new(&[br::DescriptorType::CombinedImageSampler
                .make_binding(0, 1)
                .only_for_fragment()
                .with_immutable_samplers(&[sampler.as_transparent_ref()])]),
        ) {
            Ok(x) => x,
            Err(e) => {
                tracing::error!(reason = ?e, "blur input dsl creation failed");
                std::process::abort();
            }
        };

        let pipeline_layout = match br::PipelineLayoutObject::new(
            gfx,
            &br::PipelineLayoutCreateInfo::new(
                &[input_dsl.as_transparent_ref()],
                &[br::PushConstantRange::for_type::<[f32; 3]>(
                    br::vk::VK_SHADER_STAGE_VERTEX_BIT,
                    0,
                )],
            ),
        ) {
            Ok(x) => x,
            Err(e) => {
                tracing::error!(reason = ?e, "pipeline layout creation failed");
                std::process::abort();
            }
        };

        let (downsample_pipelines, upsample_pipelines) =
            Self::create_pipelines(gfx, rt_size, &pipeline_layout, &render_pass);

        Self {
            downsample_pass_fbs: downsample_pass_fbs
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
            upsample_pass_fixed_fbs: upsample_pass_fixed_fbs
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
            render_pass: render_pass.unmanage().0,
            temporal_buffers: temporal_buffers
                .into_iter()
                .map(|x| {
                    let (v, r) = x.unmanage();
                    (r.unmanage().0, v)
                })
                .collect(),
            temporal_buffer_memory: temporal_buffer_memory.unmanage().0,
            sampler: sampler.unmanage().0,
            input_dsl: input_dsl.unmanage().0,
            pipeline_layout: pipeline_layout.unmanage().0,
            downsample_pipelines: downsample_pipelines
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
            upsample_pipelines: upsample_pipelines
                .into_iter()
                .map(|x| x.unmanage().0)
                .collect(),
        }
    }

    fn create_pipelines<'x>(
        gfx: &'x Graphics,
        rt_size: br::Extent2D,
        pipeline_layout: &(impl br::VkHandle<Handle = br::vk::VkPipelineLayout> + ?Sized),
        render_pass: &(impl br::VkHandle<Handle = br::vk::VkRenderPass> + ?Sized),
    ) -> (
        Vec<br::PipelineObject<&'x Graphics>>,
        Vec<br::PipelineObject<&'x Graphics>>,
    ) {
        let downsample_shader = gfx.require_shader("dual_kawase_filter/downsample.spv");
        let upsample_shader = gfx.require_shader("dual_kawase_filter/upsample.spv");
        let downsample_stages = [
            downsample_shader.on_stage(br::ShaderStage::Vertex, c"vertMain"),
            downsample_shader.on_stage(br::ShaderStage::Fragment, c"fragMain"),
        ];
        let upsample_stages = [
            upsample_shader.on_stage(br::ShaderStage::Vertex, c"vertMain"),
            upsample_shader.on_stage(br::ShaderStage::Fragment, c"fragMain"),
        ];

        let viewport_scissors = (0..=BLUR_SAMPLE_STEPS)
            .map(|lv| {
                let size = br::Extent2D {
                    width: rt_size.width >> lv,
                    height: rt_size.height >> lv,
                };

                (
                    [size.into_rect(br::Offset2D::ZERO).make_viewport(0.0..1.0)],
                    [size.into_rect(br::Offset2D::ZERO)],
                )
            })
            .collect::<Vec<_>>();
        let viewport_states = viewport_scissors
            .iter()
            .map(|(vp, sc)| br::PipelineViewportStateCreateInfo::new(vp, sc))
            .collect::<Vec<_>>();
        let downsample_pipelines = gfx
            .create_graphics_pipelines(
                &viewport_states[1..]
                    .iter()
                    .map(|vp_state| {
                        br::GraphicsPipelineCreateInfo::new(
                            &pipeline_layout,
                            br::SubpassRef(render_pass, 0),
                            &downsample_stages,
                            VI_STATE_EMPTY,
                            IA_STATE_TRILIST,
                            vp_state,
                            RASTER_STATE_DEFAULT_FILL_NOCULL,
                            BLEND_STATE_SINGLE_NONE,
                        )
                        .set_multisample_state(MS_STATE_EMPTY)
                    })
                    .collect::<Vec<_>>(),
            )
            .unwrap();
        let upsample_pipelines = gfx
            .create_graphics_pipelines(
                &viewport_states[..viewport_states.len() - 1]
                    .iter()
                    .map(|vp_state| {
                        br::GraphicsPipelineCreateInfo::new(
                            &pipeline_layout,
                            br::SubpassRef(render_pass, 0),
                            &upsample_stages,
                            VI_STATE_EMPTY,
                            IA_STATE_TRILIST,
                            vp_state,
                            RASTER_STATE_DEFAULT_FILL_NOCULL,
                            BLEND_STATE_SINGLE_NONE,
                        )
                        .set_multisample_state(MS_STATE_EMPTY)
                    })
                    .collect::<Vec<_>>(),
            )
            .unwrap();

        (downsample_pipelines, upsample_pipelines)
    }

    fn create_temporal_buffers<'x>(
        gfx: &'x Graphics,
        rt_size: br::Extent2D,
        rt_format: br::Format,
        object_sink: &mut Vec<br::ImageViewObject<br::ImageObject<&'x Graphics>>>,
    ) -> br::DeviceMemoryObject<&'x Graphics> {
        let mut resources_offsets = Vec::with_capacity(BLUR_SAMPLE_STEPS);
        let mut top = 0;
        let mut memory_index_mask = !0u32;
        for lv in 1..=BLUR_SAMPLE_STEPS {
            let r = br::ImageObject::new(
                gfx,
                &br::ImageCreateInfo::new(
                    br::Extent2D {
                        width: rt_size.width >> lv,
                        height: rt_size.height >> lv,
                    },
                    rt_format,
                )
                .with_usage(br::ImageUsageFlags::SAMPLED | br::ImageUsageFlags::COLOR_ATTACHMENT),
            )
            .unwrap();
            let req = r.requirements();
            assert!(req.alignment.is_power_of_two());
            let offset = (top + req.alignment - 1) & !(req.alignment - 1);

            top = offset + req.size;
            memory_index_mask &= req.memoryTypeBits;
            resources_offsets.push((r, offset));
        }
        let memory_object = gfx.alloc_device_local_memory(top, memory_index_mask);
        for (mut r, o) in resources_offsets {
            r.bind(&memory_object, o as _).unwrap();

            object_sink.push(
                br::ImageViewBuilder::new(
                    r,
                    br::ImageSubresourceRange::new(br::AspectMask::COLOR, 0..1, 0..1),
                )
                .create()
                .unwrap(),
            );
        }

        memory_object
    }

    /// returns: (downsample, upsample_fixed(only for temporal buffers))
    fn create_framebuffers<'r, 'x>(
        gfx: &'x Graphics,
        temporal_buffers: &'r [br::ImageViewObject<br::ImageObject<&'x Graphics>>],
        render_pass: &(impl br::VkHandle<Handle = br::vk::VkRenderPass> + ?Sized),
        rt_size: br::Extent2D,
    ) -> (
        Vec<br::FramebufferObject<'r, &'x Graphics>>,
        Vec<br::FramebufferObject<'r, &'x Graphics>>,
    ) {
        let mut downsample_pass_fbs = Vec::with_capacity(temporal_buffers.len());
        let mut upsample_pass_fixed_fbs = Vec::with_capacity(temporal_buffers.len() - 1);
        for (n, b) in temporal_buffers.iter().enumerate() {
            let lv = n + 1;
            let bufsize = br::Extent2D {
                width: rt_size.width >> lv,
                height: rt_size.height >> lv,
            };

            downsample_pass_fbs.push(
                br::FramebufferObject::new(
                    gfx,
                    &br::FramebufferCreateInfo::new(
                        render_pass,
                        &[b.as_transparent_ref()],
                        bufsize.width,
                        bufsize.height,
                    ),
                )
                .unwrap(),
            );
            if lv != temporal_buffers.len() {
                upsample_pass_fixed_fbs.push(
                    br::FramebufferObject::new(
                        gfx,
                        &br::FramebufferCreateInfo::new(
                            render_pass,
                            &[b.as_transparent_ref()],
                            bufsize.width,
                            bufsize.height,
                        ),
                    )
                    .unwrap(),
                );
            }
        }

        (downsample_pass_fbs, upsample_pass_fixed_fbs)
    }

    unsafe fn destroy_framebuffers(&self, gfx: &Graphics) {
        for &x in self.downsample_pass_fbs.iter() {
            unsafe {
                br::vkfn_wrapper::destroy_framebuffer(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
        }
        for &x in self.upsample_pass_fixed_fbs.iter() {
            unsafe {
                br::vkfn_wrapper::destroy_framebuffer(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
        }
    }

    pub const fn fixed_descriptor_set_count(&self) -> usize {
        BLUR_SAMPLE_STEPS + 1
    }

    pub fn alloc_fixed_descriptor_sets(
        &self,
        dp: &mut (impl br::DescriptorPoolMut + ?Sized),
    ) -> Vec<br::DescriptorSet> {
        dp.alloc(
            &core::iter::repeat_n(
                unsafe { br::VkHandleRef::dangling(self.input_dsl) },
                self.fixed_descriptor_set_count(),
            )
            .collect::<Vec<_>>(),
        )
        .unwrap()
    }

    pub fn write_input_descriptor_sets<'s>(
        &'s self,
        writes: &mut Vec<br::DescriptorSetWriteInfo<'s>>,
        first_input: &'s (impl br::VkHandle<Handle = br::vk::VkImageView> + ?Sized),
        descriptor_sets: &[br::DescriptorSet],
    ) {
        writes.reserve(1 + BLUR_SAMPLE_STEPS);
        self.write_first_input_descriptor_set(writes, first_input, descriptor_sets[0]);
        writes.extend((0..BLUR_SAMPLE_STEPS).map(|n| {
            descriptor_sets[n + 1].binding_at(0).write(
                br::DescriptorContents::CombinedImageSampler(vec![br::DescriptorImageInfo::new(
                    br::VkHandleRef::from_raw_ref(&self.temporal_buffers[n].1),
                    br::ImageLayout::ShaderReadOnlyOpt,
                )]),
            )
        }));
    }

    pub fn write_first_input_descriptor_set<'s>(
        &'s self,
        writes: &mut Vec<br::DescriptorSetWriteInfo<'s>>,
        first_input: &'s (impl br::VkHandle<Handle = br::vk::VkImageView> + ?Sized),
        descriptor_set: br::DescriptorSet,
    ) {
        writes.push(descriptor_set.binding_at(0).write(
            br::DescriptorContents::CombinedImageSampler(vec![br::DescriptorImageInfo::new(
                first_input,
                br::ImageLayout::ShaderReadOnlyOpt,
            )]),
        ));
    }

    pub const fn final_render_pass<'a>(&'a self) -> br::VkHandleRef<'a, br::vk::VkRenderPass> {
        unsafe { br::VkHandleRef::dangling(self.render_pass) }
    }

    pub fn populate_commands<'x>(
        &self,
        mut rec: br::CmdRecord<'x>,
        mut stdev: SafeF32,
        dest_fb: &(impl br::VkHandle<Handle = br::vk::VkFramebuffer> + ?Sized),
        gfx: &Graphics,
        rt_size: br::Extent2D,
        input_descriptor_sets: &[br::DescriptorSet],
    ) -> br::CmdRecord<'x> {
        let mut step_count = 0;
        // downsample
        for lv in 1..=BLUR_SAMPLE_STEPS {
            rec = rec
                .inject(|r| {
                    gfx.cmd_begin_render_pass(
                        r,
                        &br::RenderPassBeginInfo::new(
                            br::VkHandleRef::from_raw_ref(&self.render_pass),
                            &unsafe { br::VkHandleRef::dangling(self.downsample_pass_fbs[lv - 1]) },
                            br::Extent2D {
                                width: rt_size.width >> lv,
                                height: rt_size.height >> lv,
                            }
                            .into_rect(br::Offset2D::ZERO),
                            &[br::ClearValue::color_f32([0.0, 0.0, 0.0, 0.0])],
                        ),
                    )
                })
                .bind_pipeline(
                    br::PipelineBindPoint::Graphics,
                    br::VkHandleRef::from_raw_ref(&self.downsample_pipelines[lv - 1]),
                )
                .push_constant(
                    br::VkHandleRef::from_raw_ref(&self.pipeline_layout),
                    br::vk::VK_SHADER_STAGE_VERTEX_BIT,
                    0,
                    &[
                        ((rt_size.width >> (lv - 1)) as f32).recip(),
                        ((rt_size.height >> (lv - 1)) as f32).recip(),
                        stdev.value(),
                    ],
                )
                .bind_descriptor_sets(
                    br::PipelineBindPoint::Graphics,
                    br::VkHandleRef::from_raw_ref(&self.pipeline_layout),
                    0,
                    &[input_descriptor_sets[lv - 1]],
                    &[],
                )
                .draw(3, 1, 0, 0)
                .inject(|r| gfx.cmd_end_render_pass(r));

            step_count += 1;
            stdev = unsafe { SafeF32::new_unchecked(stdev.value() / 2.0) };
            if stdev.value() < 0.5 {
                break;
            }
        }
        // upsample
        for lv in (0..step_count).rev() {
            rec = rec
                .inject(|r| {
                    gfx.cmd_begin_render_pass(
                        r,
                        &br::RenderPassBeginInfo::new(
                            br::VkHandleRef::from_raw_ref(&self.render_pass),
                            &if lv == 0 {
                                // final upsample
                                dest_fb.as_transparent_ref()
                            } else {
                                unsafe {
                                    br::VkHandleRef::dangling(self.upsample_pass_fixed_fbs[lv - 1])
                                }
                            },
                            br::Extent2D {
                                width: rt_size.width >> lv,
                                height: rt_size.height >> lv,
                            }
                            .into_rect(br::Offset2D::ZERO),
                            &[br::ClearValue::color_f32([0.0, 0.0, 0.0, 0.0])],
                        ),
                    )
                })
                .bind_pipeline(
                    br::PipelineBindPoint::Graphics,
                    br::VkHandleRef::from_raw_ref(&self.upsample_pipelines[lv]),
                )
                .push_constant(
                    br::VkHandleRef::from_raw_ref(&self.pipeline_layout),
                    br::vk::VK_SHADER_STAGE_VERTEX_BIT,
                    0,
                    &[
                        ((rt_size.width >> (lv + 1)) as f32).recip(),
                        ((rt_size.height >> (lv + 1)) as f32).recip(),
                        stdev.value(),
                    ],
                )
                .bind_descriptor_sets(
                    br::PipelineBindPoint::Graphics,
                    br::VkHandleRef::from_raw_ref(&self.pipeline_layout),
                    0,
                    &[input_descriptor_sets[lv + 1]],
                    &[],
                )
                .draw(3, 1, 0, 0)
                .inject(|r| gfx.cmd_end_render_pass(r));

            stdev = unsafe { SafeF32::new_unchecked(stdev.value() * 2.0) };
        }

        rec
    }

    #[tracing::instrument(
        name = "BackdropEffectBlurProcessor::recreate_rt_resources",
        skip(self, gfx)
    )]
    pub fn recreate_rt_resources(
        &mut self,
        gfx: &Graphics,
        rt_size: br::Extent2D,
        rt_format: br::Format,
    ) {
        unsafe {
            for x in self.downsample_pipelines.drain(..) {
                br::vkfn_wrapper::destroy_pipeline(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
            for x in self.upsample_pipelines.drain(..) {
                br::vkfn_wrapper::destroy_pipeline(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
        }
        let (downsample_pipelines, upsample_pipelines) = Self::create_pipelines(
            gfx,
            rt_size,
            br::VkHandleRef::from_raw_ref(&self.pipeline_layout),
            br::VkHandleRef::from_raw_ref(&self.render_pass),
        );

        unsafe {
            for x in self.downsample_pass_fbs.drain(..) {
                br::vkfn_wrapper::destroy_framebuffer(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }
            for x in self.upsample_pass_fixed_fbs.drain(..) {
                br::vkfn_wrapper::destroy_framebuffer(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(x),
                    None,
                );
            }

            for (r, v) in self.temporal_buffers.drain(..) {
                br::vkfn_wrapper::destroy_image_view(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(v),
                    None,
                );
                br::vkfn_wrapper::destroy_image(
                    gfx.as_transparent_ref(),
                    br::VkHandleRefMut::dangling(r),
                    None,
                );
            }
            br::vkfn_wrapper::free_memory(
                gfx.as_transparent_ref(),
                br::VkHandleRefMut::dangling(self.temporal_buffer_memory),
                None,
            );
        }
        let mut temporal_buffers = Vec::with_capacity(self.temporal_buffers.capacity());
        let temporal_buffer_memory =
            Self::create_temporal_buffers(gfx, rt_size, rt_format, &mut temporal_buffers);
        let (downsample_pass_fbs, upsample_pass_fixed_fbs) = Self::create_framebuffers(
            gfx,
            &temporal_buffers,
            br::VkHandleRef::from_raw_ref(&self.render_pass),
            rt_size,
        );

        self.downsample_pass_fbs
            .extend(downsample_pass_fbs.into_iter().map(|x| x.unmanage().0));
        self.upsample_pass_fixed_fbs
            .extend(upsample_pass_fixed_fbs.into_iter().map(|x| x.unmanage().0));
        self.downsample_pipelines
            .extend(downsample_pipelines.into_iter().map(|x| x.unmanage().0));
        self.upsample_pipelines
            .extend(upsample_pipelines.into_iter().map(|x| x.unmanage().0));
        self.temporal_buffer_memory = temporal_buffer_memory.unmanage().0;
        self.temporal_buffers
            .extend(temporal_buffers.into_iter().map(|x| {
                let (v, r) = x.unmanage();
                (r.unmanage().0, v)
            }));
    }
}
