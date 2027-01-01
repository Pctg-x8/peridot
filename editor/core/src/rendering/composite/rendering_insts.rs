use std::collections::HashMap;

use bedrock::{self as br, VkHandle};
use bitflags::bitflags;
use peridot_math::Matrix4;
use shared::{PixelsUnit, SafeF32, Size};

use crate::{
    graphics::Graphics,
    rendering::composite::{
        ClipConfig, CompositeRenderer, CustomRenderContext, CustomRenderHandler, CustomRenderToken,
        shader_data::{ClipUVRect, CompositePushConstants},
    },
};

#[derive(Debug, PartialEq, Eq)]
pub struct CompositeRenderingData {
    pub instructions: Vec<CompositeRenderingInstruction>,
    pub render_passes: Vec<RenderPassRequirements>,
    pub required_backdrop_buffer_count: usize,
}
impl CompositeRenderingData {
    pub const EMPTY: Self = Self {
        instructions: Vec::new(),
        render_passes: Vec::new(),
        required_backdrop_buffer_count: 0,
    };

    #[inline(always)]
    pub fn render_pass_last_continued(&self) -> bool {
        self.render_passes
            .last()
            .is_some_and(|x| x.contains(RenderPassRequirements::CONTINUTED))
    }
}

pub struct CompositeRenderingInstructionBuilder {
    insts: Vec<CompositeRenderingInstruction>,
    render_passes: Vec<RenderPassRequirements>,
    last_free_backdrop_buffer: usize,
    active_backdrop_blur_index_for_stdev: HashMap<SafeF32, usize>,
    current_backdrop_overlap_rects: Vec<br::Rect2D>,
    backdrop_active: bool,
    max_backdrop_buffer_count: usize,
    screen_rect: br::Rect2D,
    active_clip_parameters: Option<[SafeF32; 8]>,
    clip_invalidated: bool,
}
impl CompositeRenderingInstructionBuilder {
    pub fn new(screen_size: br::Extent2D) -> Self {
        Self {
            // clear initially(sets dynamic state)
            insts: vec![CompositeRenderingInstruction::ClearClip(
                screen_size.into_rect(br::Offset2D::ZERO),
            )],
            render_passes: Vec::new(),
            last_free_backdrop_buffer: 0,
            active_backdrop_blur_index_for_stdev: HashMap::new(),
            current_backdrop_overlap_rects: Vec::new(),
            backdrop_active: false,
            max_backdrop_buffer_count: 0,
            screen_rect: screen_size.into_rect(br::Offset2D::ZERO),
            active_clip_parameters: None,
            clip_invalidated: true,
        }
    }

    pub fn build(mut self) -> CompositeRenderingData {
        // process for last backdrop layer
        self.max_backdrop_buffer_count = self
            .max_backdrop_buffer_count
            .max(self.last_free_backdrop_buffer);
        let rpr = if self.render_pass_needs_continue() {
            RenderPassRequirements::CONTINUTED
        } else {
            RenderPassRequirements::empty()
        };
        self.render_passes.push(rpr);

        CompositeRenderingData {
            instructions: self.insts,
            render_passes: self.render_passes,
            required_backdrop_buffer_count: self.max_backdrop_buffer_count,
        }
    }

    #[inline(always)]
    const fn render_pass_needs_continue(&self) -> bool {
        !self.render_passes.is_empty()
    }

    pub fn draw_instance(&mut self, index: usize, backdrop_buffer_index: usize) {
        match self.insts.last_mut() {
            Some(&mut CompositeRenderingInstruction::DrawInstanceRange {
                ref mut index_range,
                backdrop_buffer,
            }) if index_range.end == index && backdrop_buffer == backdrop_buffer_index => {
                // optimal pass: fuse
                index_range.end += 1;
            }
            _ => self
                .insts
                .push(CompositeRenderingInstruction::DrawInstanceRange {
                    index_range: index..index + 1,
                    backdrop_buffer: backdrop_buffer_index,
                }),
        }
    }

    pub fn insert_custom_render_commands(
        &mut self,
        token: CustomRenderToken,
        size: Size<PixelsUnit>,
        position_modifier_matrix: Matrix4<SafeF32>,
    ) {
        // no dependency check
        self.insts
            .push(CompositeRenderingInstruction::InsertCustomRenderCommands(
                token,
                size,
                position_modifier_matrix,
            ));
    }

    pub fn set_clip(&mut self, rect: &[SafeF32; 4], config: &ClipConfig) {
        let clip_parameters = [
            rect[0],
            rect[1],
            rect[2],
            rect[3],
            config.left_softness,
            config.top_softness,
            config.right_softness,
            config.bottom_softness,
        ];
        if !self.clip_invalidated
            && self
                .active_clip_parameters
                .as_ref()
                .is_some_and(|x| x == &clip_parameters)
        {
            // same clip already active
            return;
        }

        let new_hard_clip_scissor_rect = br::Rect2D {
            offset: br::Offset2D {
                x: rect[0].value() as _,
                y: rect[1].value() as _,
            },
            extent: br::Extent2D {
                width: (rect[2].value() - rect[0].value()) as _,
                height: (rect[3].value() - rect[1].value()) as _,
            },
        };

        // needs to change clip state...
        match self.insts.last_mut() {
            Some(x @ &mut CompositeRenderingInstruction::ClearClip(_)) => {
                // replace clearclip
                *x = CompositeRenderingInstruction::SetClip {
                    hard_clip_scissor_rect: new_hard_clip_scissor_rect,
                    shader_parameters: clip_parameters,
                };
            }
            Some(&mut CompositeRenderingInstruction::SetClip {
                ref mut shader_parameters,
                ref mut hard_clip_scissor_rect,
            }) => {
                if &clip_parameters != shader_parameters {
                    // overtake contiguous setclip
                    *shader_parameters = clip_parameters;
                    *hard_clip_scissor_rect = new_hard_clip_scissor_rect;
                }
            }
            _ => {
                // insert new setclip instruction
                self.insts.push(CompositeRenderingInstruction::SetClip {
                    hard_clip_scissor_rect: new_hard_clip_scissor_rect,
                    shader_parameters: clip_parameters,
                });
            }
        }

        self.clip_invalidated = false;
        self.active_clip_parameters = Some(clip_parameters);
    }

    pub fn clear_clip(&mut self) {
        if self.clip_invalidated && self.active_clip_parameters.is_none() {
            // nothing clip activated
            return;
        }

        match self.insts.last_mut() {
            Some(&mut CompositeRenderingInstruction::ClearClip(_)) => {
                // fuse, do nothing
            }
            Some(x @ &mut CompositeRenderingInstruction::SetClip { .. }) => {
                // clip set but no rendering occured, overtake
                *x = CompositeRenderingInstruction::ClearClip(self.screen_rect);
            }
            _ => {
                self.insts
                    .push(CompositeRenderingInstruction::ClearClip(self.screen_rect));
            }
        }

        self.clip_invalidated = true;
        self.active_clip_parameters = None;
    }

    /// return: backdrop buffer index
    pub fn request_backdrop_blur(&mut self, stdev: SafeF32, rect: br::Rect2D) -> usize {
        if !rect_overlaps(&rect, &self.screen_rect) {
            // perfectly culled
            return 0;
        }

        if !self.backdrop_active {
            // first time layer
            self.backdrop_active = true;
            self.insts.extend([
                CompositeRenderingInstruction::GrabBackdrop,
                CompositeRenderingInstruction::GenerateBackdropBlur {
                    stdev,
                    dest_backdrop_buffer: 0,
                    rects: vec![rect],
                },
            ]);
            let rpr = RenderPassRequirements::AFTER_GRAB
                | if self.render_pass_needs_continue() {
                    RenderPassRequirements::CONTINUTED
                } else {
                    RenderPassRequirements::empty()
                };
            self.render_passes.push(rpr);
            self.clip_invalidated = true;
            self.max_backdrop_buffer_count = self
                .max_backdrop_buffer_count
                .max(self.last_free_backdrop_buffer);
            self.last_free_backdrop_buffer = 1;
            self.current_backdrop_overlap_rects.clear();
            self.active_backdrop_blur_index_for_stdev.clear();
            self.current_backdrop_overlap_rects.push(rect);
            self.active_backdrop_blur_index_for_stdev
                .insert(stdev, self.insts.len() - 1);

            return 0;
        }

        let overlaps = self
            .current_backdrop_overlap_rects
            .iter()
            .any(|x| rect_overlaps(&rect, x));

        if overlaps {
            // non-optimal pass: split to new layer
            self.insts.extend([
                CompositeRenderingInstruction::GrabBackdrop,
                CompositeRenderingInstruction::GenerateBackdropBlur {
                    stdev,
                    dest_backdrop_buffer: 0,
                    rects: vec![rect],
                },
            ]);
            let rpr = RenderPassRequirements::AFTER_GRAB
                | if self.render_pass_needs_continue() {
                    RenderPassRequirements::CONTINUTED
                } else {
                    RenderPassRequirements::empty()
                };
            self.render_passes.push(rpr);
            self.clip_invalidated = true;
            self.max_backdrop_buffer_count = self
                .max_backdrop_buffer_count
                .max(self.last_free_backdrop_buffer);
            self.last_free_backdrop_buffer = 1;
            self.current_backdrop_overlap_rects.clear();
            self.active_backdrop_blur_index_for_stdev.clear();
            self.current_backdrop_overlap_rects.push(rect);
            self.active_backdrop_blur_index_for_stdev
                .insert(stdev, self.insts.len() - 1);

            return 0;
        }

        // optimal pass: no overlapping layer: fuse or generate
        self.current_backdrop_overlap_rects.push(rect);

        if let Some(&ix) = self.active_backdrop_blur_index_for_stdev.get(&stdev) {
            // fuse
            let &mut CompositeRenderingInstruction::GenerateBackdropBlur {
                ref mut rects,
                dest_backdrop_buffer,
                ..
            } = &mut self.insts[ix]
            else {
                unreachable!();
            };

            rects.push(rect);
            dest_backdrop_buffer
        } else {
            // generate
            self.insts
                .push(CompositeRenderingInstruction::GenerateBackdropBlur {
                    rects: vec![rect],
                    dest_backdrop_buffer: self.last_free_backdrop_buffer,
                    stdev,
                });
            self.last_free_backdrop_buffer += 1;
            self.current_backdrop_overlap_rects.push(rect);
            self.active_backdrop_blur_index_for_stdev
                .insert(stdev, self.insts.len() - 1);

            self.last_free_backdrop_buffer - 1
        }
    }
}

pub fn populate_render_commands<'x>(
    renderer: &CompositeRenderer,
    mut rec: br::CmdRecord<'x>,
    gfx: &Graphics,
    render_data: &CompositeRenderingData,
    rt_size: br::Extent2D,
    rt_image: &(impl br::VkHandle<Handle = br::vk::VkImage> + ?Sized),
    backbuffer_index: usize,
    custom_render: &mut (impl CustomRenderHandler + ?Sized),
) -> br::CmdRecord<'x> {
    let render_region = rt_size.into_rect(br::Offset2D::ZERO);

    let mut in_render_pass = false;
    let mut rpt_pointer = 0;
    let mut pipeline_bound = false;
    let mut active_clip = ClipUVRect::CLEAR;

    #[inline]
    fn ensure_in_render_pass<'r>(
        this: &CompositeRenderer,
        gfx: &Graphics,
        in_render_pass: &mut bool,
        render_data: &CompositeRenderingData,
        rpt_pointer: usize,
        backbuffer_index: usize,
        render_region: br::Rect2D,
        rec: br::CmdRecord<'r>,
    ) -> br::CmdRecord<'r> {
        if *in_render_pass {
            return rec;
        }

        *in_render_pass = true;

        let (rp, fb);
        let rp_cont =
            render_data.render_passes[rpt_pointer].contains(RenderPassRequirements::CONTINUTED);
        let rp_after_grab =
            render_data.render_passes[rpt_pointer].contains(RenderPassRequirements::AFTER_GRAB);
        match (rp_cont, rp_after_grab) {
            (false, true) => {
                rp = br::VkHandleRef::from_raw_ref(&this.rp_grabbed);
                fb = this.fbs_grabbed[backbuffer_index];
            }
            (false, false) => {
                rp = br::VkHandleRef::from_raw_ref(&this.rp_final);
                fb = this.fbs_final[backbuffer_index];
            }
            (true, true) => {
                rp = br::VkHandleRef::from_raw_ref(&this.rp_continue_grabbed);
                fb = this.fbs_continue_grabbed[backbuffer_index];
            }
            (true, false) => {
                rp = br::VkHandleRef::from_raw_ref(&this.rp_continue_final);
                fb = this.fbs_continue_final[backbuffer_index];
            }
        };

        rec.inject(|r| {
            gfx.cmd_begin_render_pass(
                r,
                &br::RenderPassBeginInfo::new(
                    rp,
                    br::VkHandleRef::from_raw_ref(&fb),
                    render_region,
                    &[br::ClearValue::color_f32([0.0; 4])],
                ),
            )
        })
    }

    #[inline]
    fn ensure_pipeline_bound<'r>(
        this: &CompositeRenderer,
        pipeline_bound: &mut bool,
        render_data: &CompositeRenderingData,
        rpt_pointer: usize,
        rt_size: br::Extent2D,
        active_clip: &ClipUVRect,
        rec: br::CmdRecord<'r>,
    ) -> br::CmdRecord<'r> {
        if *pipeline_bound {
            return rec;
        }

        *pipeline_bound = true;

        rec.bind_pipeline(
            br::PipelineBindPoint::Graphics,
            this.select_pipeline(&render_data.render_passes[rpt_pointer]),
        )
        .push_constant(
            br::VkHandleRef::from_raw_ref(&this.pipeline_layout),
            br::vk::VK_SHADER_STAGE_ALL_GRAPHICS,
            0,
            &CompositePushConstants {
                screen_x_pixels: rt_size.width as _,
                screen_y_pixels: rt_size.height as _,
                _padding: [0.0; 2],
                rect_mask: active_clip.clone(),
            },
        )
        .bind_descriptor_sets(
            br::PipelineBindPoint::Graphics,
            br::VkHandleRef::from_raw_ref(&this.pipeline_layout),
            0,
            &[this.alphamask_group_input_descriptor_set],
            &[],
        )
    }

    for x in render_data.instructions.iter() {
        match *x {
            CompositeRenderingInstruction::DrawInstanceRange {
                ref index_range,
                backdrop_buffer,
            } => {
                rec = ensure_in_render_pass(
                    renderer,
                    gfx,
                    &mut in_render_pass,
                    render_data,
                    rpt_pointer,
                    backbuffer_index,
                    render_region,
                    rec,
                )
                .inject(|rec| {
                    ensure_pipeline_bound(
                        renderer,
                        &mut pipeline_bound,
                        render_data,
                        rpt_pointer,
                        rt_size,
                        &active_clip,
                        rec,
                    )
                })
                .bind_descriptor_sets(
                    br::PipelineBindPoint::Graphics,
                    br::VkHandleRef::from_raw_ref(&renderer.pipeline_layout),
                    1,
                    &[renderer.input_backdrop_descriptor_sets[backdrop_buffer]],
                    &[],
                )
                .draw(4, index_range.len() as _, 0, index_range.start as _)
            }
            CompositeRenderingInstruction::InsertCustomRenderCommands(
                token,
                size,
                ref position_modifier_matrix,
            ) => {
                rec = ensure_in_render_pass(
                    renderer,
                    gfx,
                    &mut in_render_pass,
                    render_data,
                    rpt_pointer,
                    backbuffer_index,
                    render_region,
                    rec,
                );

                let active_pass = renderer.select_subpass(&render_data.render_passes[rpt_pointer]);
                rec = custom_render.inject(
                    token,
                    size,
                    position_modifier_matrix,
                    CustomRenderContext {
                        rt_size,
                        active_render_pass: active_pass.0.native_ptr(),
                        active_subpass_index: active_pass.1,
                    },
                    rec,
                );

                // 別のパイプラインをつかっている可能性があるのでいったん紐づいているのを無効化する
                pipeline_bound = false;
            }
            CompositeRenderingInstruction::SetClip {
                ref shader_parameters,
                hard_clip_scissor_rect,
            } => {
                active_clip.left = shader_parameters[0].value() / rt_size.width as f32;
                active_clip.top = shader_parameters[1].value() / rt_size.height as f32;
                active_clip.right = shader_parameters[2].value() / rt_size.width as f32;
                active_clip.bottom = shader_parameters[3].value() / rt_size.height as f32;
                active_clip.left_softness = shader_parameters[4].value() / rt_size.width as f32;
                active_clip.top_softness = shader_parameters[5].value() / rt_size.height as f32;
                active_clip.right_softness = shader_parameters[6].value() / rt_size.width as f32;
                active_clip.bottom_softness = shader_parameters[7].value() / rt_size.height as f32;

                rec = ensure_in_render_pass(
                    renderer,
                    gfx,
                    &mut in_render_pass,
                    render_data,
                    rpt_pointer,
                    backbuffer_index,
                    render_region,
                    rec,
                )
                .inject(|rec| {
                    ensure_pipeline_bound(
                        renderer,
                        &mut pipeline_bound,
                        render_data,
                        rpt_pointer,
                        rt_size,
                        &active_clip,
                        rec,
                    )
                })
                .set_scissor(0, &[hard_clip_scissor_rect])
                .push_constant(
                    br::VkHandleRef::from_raw_ref(&renderer.pipeline_layout),
                    br::vk::VK_SHADER_STAGE_ALL_GRAPHICS,
                    core::mem::offset_of!(CompositePushConstants, rect_mask) as _,
                    &active_clip,
                );
            }
            CompositeRenderingInstruction::ClearClip(hard_clip_scissor_rect) => {
                active_clip = ClipUVRect::CLEAR;

                rec = ensure_in_render_pass(
                    renderer,
                    gfx,
                    &mut in_render_pass,
                    render_data,
                    rpt_pointer,
                    backbuffer_index,
                    render_region,
                    rec,
                )
                .inject(|rec| {
                    ensure_pipeline_bound(
                        renderer,
                        &mut pipeline_bound,
                        render_data,
                        rpt_pointer,
                        rt_size,
                        &active_clip,
                        rec,
                    )
                })
                .set_scissor(0, &[hard_clip_scissor_rect])
                .push_constant(
                    br::VkHandleRef::from_raw_ref(&renderer.pipeline_layout),
                    br::vk::VK_SHADER_STAGE_ALL_GRAPHICS,
                    core::mem::offset_of!(CompositePushConstants, rect_mask) as _,
                    &active_clip,
                );
            }
            CompositeRenderingInstruction::GrabBackdrop => {
                rec = rec
                    .inject(|r| gfx.cmd_end_render_pass(r))
                    .inject(|r| {
                        gfx.cmd_pipeline_barrier(
                            r,
                            &br::DependencyInfo::new(
                                &[],
                                &[],
                                &[br::ImageMemoryBarrier2::new(
                                    br::VkHandleRef::from_raw_ref(&renderer.grab_buffer),
                                    br::ImageSubresourceRange::new(
                                        br::AspectMask::COLOR,
                                        0..1,
                                        0..1,
                                    ),
                                )
                                .transit_to(br::ImageLayout::TransferDestOpt.from_undefined())],
                            ),
                        )
                    })
                    .copy_image(
                        rt_image,
                        br::ImageLayout::TransferSrcOpt,
                        br::VkHandleRef::from_raw_ref(&renderer.grab_buffer),
                        br::ImageLayout::TransferDestOpt,
                        &[br::ImageCopy(br::vk::VkImageCopy {
                            srcSubresource: br::ImageSubresourceLayers::new(
                                br::AspectMask::COLOR,
                                0,
                                0..1,
                            )
                            .0,
                            dstSubresource: br::ImageSubresourceLayers::new(
                                br::AspectMask::COLOR,
                                0,
                                0..1,
                            )
                            .0,
                            srcOffset: br::Offset3D::ZERO,
                            dstOffset: br::Offset3D::ZERO,
                            extent: rt_size.with_depth(1),
                        })],
                    )
                    .inject(|r| {
                        gfx.cmd_pipeline_barrier(
                            r,
                            &br::DependencyInfo::new(
                                &[],
                                &[],
                                &[br::ImageMemoryBarrier2::new(
                                    br::VkHandleRef::from_raw_ref(&renderer.grab_buffer),
                                    br::ImageSubresourceRange::new(
                                        br::AspectMask::COLOR,
                                        0..1,
                                        0..1,
                                    ),
                                )
                                .transit_from(
                                    br::ImageLayout::TransferDestOpt
                                        .to(br::ImageLayout::ShaderReadOnlyOpt),
                                )
                                .from(
                                    br::PipelineStageFlags2::COPY,
                                    br::AccessFlags2::TRANSFER.write,
                                )
                                .to(
                                    br::PipelineStageFlags2::FRAGMENT_SHADER,
                                    br::AccessFlags2::SHADER.read,
                                )],
                            ),
                        )
                    });
                rpt_pointer += 1;
                in_render_pass = false;
                pipeline_bound = false;
            }
            CompositeRenderingInstruction::GenerateBackdropBlur {
                stdev,
                dest_backdrop_buffer,
                // 本来は必要な範囲だけ処理できれば効率いいんだけど面倒なので全面処理しちゃう
                ..
            } => {
                rec = renderer.backdrop_fx_blur_processor.populate_commands(
                    rec,
                    stdev,
                    br::VkHandleRef::from_raw_ref(
                        &renderer.backdrop_blur_destination_fbs[dest_backdrop_buffer],
                    ),
                    gfx,
                    rt_size,
                    &renderer.blur_fixed_descriptor_sets,
                );
            }
        };
    }

    rec
}

#[derive(Debug, PartialEq, Eq)]
pub enum CompositeRenderingInstruction {
    DrawInstanceRange {
        index_range: core::ops::Range<usize>,
        backdrop_buffer: usize,
    },
    InsertCustomRenderCommands(CustomRenderToken, Size<PixelsUnit>, Matrix4<SafeF32>),
    SetClip {
        hard_clip_scissor_rect: br::Rect2D,
        shader_parameters: [SafeF32; 8],
    },
    ClearClip(br::Rect2D),
    GrabBackdrop,
    GenerateBackdropBlur {
        stdev: SafeF32,
        dest_backdrop_buffer: usize,
        rects: Vec<br::Rect2D>,
    },
}

bitflags! {
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub struct RenderPassRequirements : u8 {
        const AFTER_GRAB = 0x01;
        const CONTINUTED = 0x02;
    }
}

const fn rect_overlaps(a: &br::Rect2D, b: &br::Rect2D) -> bool {
    b.offset.x - (a.extent.width as i32) < a.offset.x
        && a.offset.x < b.offset.x + (b.extent.width as i32)
        && b.offset.y - (a.extent.height as i32) < a.offset.y
        && a.offset.y < b.offset.y + (b.extent.height as i32)
}
