use bedrock as br;
use peridot_math::Matrix4F32;

#[repr(C)]
pub struct CompositeInstanceData {
    /// scale_x(width), scale_y(height), translate_x(left), translate_y(top)
    pub pos_st: [f32; 4],
    pub uv_st: [f32; 4],
    pub position_modifier_matrix: Matrix4F32,
    /// left, top, right, bottom (pixels from edge)
    pub slice_borders: [f32; 4],
    // float param1: float4 packed
    pub tex_size_pixels: [f32; 2],
    pub composite_mode: f32,
    pub opacity: f32,
    // float param1 end
    pub color_tint: [f32; 4],
    /// lt, rt, lb, rb (in pixels)
    pub corner_radius_x: [f32; 4],
    /// lt, rt, lb, rb (in pixels)
    pub corner_radius_y: [f32; 4],
    pub border_color: [f32; 4],
    pub border_thickness: f32,
    pub softedge: f32,
    pub gradient_data_index: f32,
    pub source_texture_index: f32,
    pub border_break_pattern: [f32; 2],
    pub texture_mapping_mode: f32,
    pub _padding: f32,
}

#[repr(C)]
pub struct GradientData {
    pub start_color: [f32; 4],
    pub end_color: [f32; 4],
    pub params: [f32; 4],
}

#[repr(C)]
pub struct CompositePushConstants {
    pub screen_x_pixels: f32,
    pub screen_y_pixels: f32,
    pub _padding: [f32; 2],
    pub rect_mask: ClipUVRect,
}

#[repr(C)]
#[derive(Clone)]
pub struct ClipUVRect {
    pub left: f32,
    pub top: f32,
    pub right: f32,
    pub bottom: f32,
    pub left_softness: f32,
    pub top_softness: f32,
    pub right_softness: f32,
    pub bottom_softness: f32,
}
impl ClipUVRect {
    pub const CLEAR: Self = Self {
        left: 0.0,
        top: 0.0,
        right: 1.0,
        bottom: 1.0,
        left_softness: 0.0,
        top_softness: 0.0,
        right_softness: 0.0,
        bottom_softness: 0.0,
    };
}

#[repr(C)]
pub struct CompositeStreamingData {
    pub current_sec: f32,
}

pub const PUSH_CONSTANT_RANGES: &'static [br::PushConstantRange] =
    &[br::PushConstantRange::for_type::<CompositePushConstants>(
        br::vk::VK_SHADER_STAGE_ALL_GRAPHICS,
        0,
    )];
