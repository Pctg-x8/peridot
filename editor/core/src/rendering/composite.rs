//! UI Rect Compositioning

use std::collections::{BTreeSet, HashMap, HashSet};

use bedrock::{self as br};
use peridot_math::{Matrix4, Zero};
use shared::{LogicalUnit, PixelsUnit, Rect, SafeF32, Size};

use crate::rendering::{
    TextureID,
    composite::render_thread::{CompositeTreeParameterStoreRender, CompositeTreeRender},
    text::{FontID, GlyphPlacementBox},
};

pub mod animation;
pub use self::animation::*;
mod shader_data;
pub use self::shader_data::CompositeStreamingData;
mod rendering_insts;
pub use self::rendering_insts::{CompositeRenderingData, populate_render_commands};
pub mod render_thread;

impl Lerp for f32 {
    #[inline(always)]
    fn lerp(x: f32, &a: &Self, &b: &Self) -> Self {
        a + (b - a) * x
    }
}

/// Represents RGBA Color: `RGBAColor([r, g, b, a])`
#[repr(transparent)]
#[derive(Clone, Debug, PartialEq)]
pub struct RGBAColor(pub [f32; 4]);
impl Lerp for RGBAColor {
    #[inline(always)]
    fn lerp(x: f32, a: &Self, b: &Self) -> Self {
        let &Self([r1, g1, b1, a1]) = a;
        let &Self([r2, g2, b2, a2]) = b;

        Self([
            f32::lerp(x, &r1, &r2),
            f32::lerp(x, &g1, &g2),
            f32::lerp(x, &b1, &b2),
            f32::lerp(x, &a1, &a2),
        ])
    }
}
impl RGBAColor {
    pub const BLACK_OPAQUE: Self = Self([0.0, 0.0, 0.0, 1.0]);
    pub const BLACK_TRANSPARENT: Self = Self([0.0; 4]);

    pub const WHITE_OPAQUE: Self = Self([1.0; 4]);
    pub const WHITE_TRANSPARENT: Self = Self([1.0, 1.0, 1.0, 0.0]);
}

#[derive(Debug, Clone, Copy)]
pub struct ClipConfig {
    pub left_softness: SafeF32,
    pub top_softness: SafeF32,
    pub right_softness: SafeF32,
    pub bottom_softness: SafeF32,
}
impl ClipConfig {
    pub const HARD: Self = Self {
        left_softness: SafeF32::ZERO,
        top_softness: SafeF32::ZERO,
        right_softness: SafeF32::ZERO,
        bottom_softness: SafeF32::ZERO,
    };
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CustomRenderToken(pub usize);

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum CompositeRectTextHorizontalAlignment {
    #[default]
    Start,
    Middle,
    End,
}

#[derive(Debug, Clone, Copy, Default)]
pub enum CompositeRectTextVerticalAlignment {
    #[default]
    Start,
    Middle,
    End,
}

#[derive(Debug, Clone)]
pub struct CompositeRectTextRun<Event> {
    pub font_id: FontID,
    pub content: String,
    pub color: AnimatableValue<RGBAColor, Event>,
    pub spacing_inline_start: f32,
}
impl<Event> Default for CompositeRectTextRun<Event> {
    fn default() -> Self {
        Self {
            font_id: Default::default(),
            content: Default::default(),
            color: AnimatableValue::Value(RGBAColor::BLACK_OPAQUE),
            spacing_inline_start: 0.0,
        }
    }
}
impl<Event> CompositeRectTextRun<Event> {
    #[inline(always)]
    pub fn build(content: String) -> CompositeRectTextRunBuilder<Event> {
        CompositeRectTextRunBuilder(CompositeRectTextRun {
            content,
            ..Default::default()
        })
    }

    fn perform_complete_event(
        &mut self,
        current_sec: f32,
        on_event: &mut (impl FnMut(Event) + ?Sized),
    ) {
        self.color.process_on_complete(current_sec, on_event);
    }
}

#[must_use]
pub struct CompositeRectTextRunBuilder<Event>(CompositeRectTextRun<Event>);
impl<Event> From<CompositeRectTextRunBuilder<Event>> for CompositeRectTextRun<Event> {
    #[inline(always)]
    fn from(value: CompositeRectTextRunBuilder<Event>) -> Self {
        value.0
    }
}
impl<Event> CompositeRectTextRunBuilder<Event> {
    pub fn color_imm(mut self, color: RGBAColor) -> Self {
        self.0.color = AnimatableValue::Value(color);
        self
    }

    pub fn font(mut self, font: FontID) -> Self {
        self.0.font_id = font;
        self
    }
}

#[derive(Debug, Clone)]
pub struct CompositeRectText<Event> {
    pub runs: Vec<CompositeRectTextRun<Event>>,
    pub horizontal_alignment: CompositeRectTextHorizontalAlignment,
    pub vertical_alignment: CompositeRectTextVerticalAlignment,
    pub offset: [f32; 2],
    pub allow_wrapping: bool,
    pub max_lines: Option<usize>,
}
impl<Event> Default for CompositeRectText<Event> {
    fn default() -> Self {
        Self {
            runs: Vec::new(),
            horizontal_alignment: Default::default(),
            vertical_alignment: Default::default(),
            offset: [0.0, 0.0],
            allow_wrapping: false,
            max_lines: None,
        }
    }
}
impl<Event> CompositeRectText<Event> {
    #[inline(always)]
    pub fn build() -> CompositeRectTextBuilder<Event> {
        CompositeRectTextBuilder(Default::default())
    }

    fn perform_complete_event(
        &mut self,
        current_sec: f32,
        mut on_event: &mut (impl FnMut(Event) + ?Sized),
    ) {
        for r in self.runs.iter_mut() {
            r.perform_complete_event(current_sec, &mut on_event);
        }
    }
}

#[must_use]
pub struct CompositeRectTextBuilder<Event>(CompositeRectText<Event>);
impl<Event> From<CompositeRectTextBuilder<Event>> for CompositeRectText<Event> {
    #[inline(always)]
    fn from(value: CompositeRectTextBuilder<Event>) -> Self {
        value.0
    }
}
impl<Event> CompositeRectTextBuilder<Event> {
    pub fn runs(mut self, runs: Vec<CompositeRectTextRun<Event>>) -> Self {
        self.0.runs = runs;
        self
    }

    pub fn run(mut self, run: impl Into<CompositeRectTextRun<Event>>) -> Self {
        self.0.runs = vec![run.into()];
        self
    }

    pub fn vertical_middle(mut self) -> Self {
        self.0.vertical_alignment = CompositeRectTextVerticalAlignment::Middle;
        self
    }

    pub fn horizontal_middle(mut self) -> Self {
        self.0.horizontal_alignment = CompositeRectTextHorizontalAlignment::Middle;
        self
    }

    pub fn shift_left(mut self, amount: f32) -> Self {
        self.0.offset[0] += amount;
        self
    }

    pub const fn allow_wrapping(mut self) -> Self {
        self.0.allow_wrapping = true;
        self
    }

    pub const fn limit_lines(mut self, max_lines: usize) -> Self {
        self.0.max_lines = Some(max_lines);
        self
    }
}

#[derive(Debug, Clone)]
pub struct CornerRadius {
    pub left_top: [f32; 2],
    pub right_top: [f32; 2],
    pub left_bottom: [f32; 2],
    pub right_bottom: [f32; 2],
}
impl Default for CornerRadius {
    #[inline(always)]
    fn default() -> Self {
        Self {
            left_top: [0.0, 0.0],
            right_top: [0.0, 0.0],
            left_bottom: [0.0, 0.0],
            right_bottom: [0.0, 0.0],
        }
    }
}
impl CornerRadius {
    pub const fn all(radius: f32) -> Self {
        Self {
            left_top: [radius, radius],
            right_top: [radius, radius],
            left_bottom: [radius, radius],
            right_bottom: [radius, radius],
        }
    }
}

#[derive(Debug, Clone)]
pub struct Border<Event> {
    pub thickness: f32,
    pub color: AnimatableValue<RGBAColor, Event>,
    pub break_pattern: [f32; 2],
}
impl<Event> Default for Border<Event> {
    fn default() -> Self {
        Self {
            thickness: 0.0,
            color: AnimatableValue::Value(RGBAColor::BLACK_TRANSPARENT),
            break_pattern: [0.0, 0.0],
        }
    }
}
impl<Event> Border<Event> {
    fn perform_complete_event(
        &mut self,
        current_sec: f32,
        on_event: &mut (impl FnMut(Event) + ?Sized),
    ) {
        self.color.process_on_complete(current_sec, on_event);
    }
}

#[derive(Debug, Clone)]
pub enum CompositeMode<Event> {
    /// テクスチャの内容を直接描画
    DirectSourceOver(CompositeTexture),
    /// マスクテクスチャに色を付けて描画
    ColorTint(AnimatableValue<RGBAColor, Event>, CompositeTexture),
    /// 矩形を塗りつぶし
    FillColor(AnimatableValue<RGBAColor, Event>),
    /// マスクテクスチャに色を付けて描画 背景ブラーと合成
    ColorTintBackdropBlur(
        AnimatableValue<RGBAColor, Event>,
        AnimatableValue<f32, Event>,
        CompositeTexture,
    ),
    /// 矩形を塗りつぶし 背景ブラーと合成
    FillColorBackdropBlur(
        AnimatableValue<RGBAColor, Event>,
        AnimatableValue<f32, Event>,
    ),
    /// 直線グラデーションで矩形を塗りつぶし
    FillLinearGradient(GradientRef),
    /// 円形グラデーションで矩形を塗りつぶし
    FillRadialGradient(GradientRef),
    /// 角グラデーションで矩形を塗りつぶし 引数に指定する色は左上のもの
    FillCornerGradient(GradientRef, AnimatableValue<RGBAColor, Event>),
    // TODO: このへんの特殊対応はなんか汎用化したい シェーダ指定できるようにするか......？
    /// 特殊対応: ColorPicker用 内部のグラデーションボックス
    /// 引数には右上の色（ベースカラー）を入れる
    ColorPickerGradientBox(AnimatableValue<RGBAColor, Event>),
}
impl<Event> CompositeMode<Event> {
    const fn shader_mode_value(&self) -> f32 {
        match self {
            Self::DirectSourceOver(_) => 0.0,
            Self::ColorTint(_, _) => 1.0,
            Self::FillColor(_) => 2.0,
            Self::ColorTintBackdropBlur(_, _, _) => 3.0,
            Self::FillColorBackdropBlur(_, _) => 4.0,
            Self::FillLinearGradient(_) => 5.0,
            Self::FillRadialGradient(_) => 6.0,
            Self::FillCornerGradient(_, _) => 7.0,
            Self::ColorPickerGradientBox(_) => 8.0,
        }
    }

    const fn texture(&self) -> Option<&CompositeTexture> {
        match self {
            Self::DirectSourceOver(t)
            | Self::ColorTint(_, t)
            | Self::ColorTintBackdropBlur(_, _, t) => Some(t),
            Self::FillColor(_)
            | Self::FillColorBackdropBlur(_, _)
            | Self::FillLinearGradient(_)
            | Self::FillRadialGradient(_)
            | Self::FillCornerGradient(_, _)
            | Self::ColorPickerGradientBox(_) => None,
        }
    }

    const fn gradient_data_index(&self) -> u32 {
        match self {
            CompositeMode::FillLinearGradient(x)
            | CompositeMode::FillRadialGradient(x)
            | CompositeMode::FillCornerGradient(x, _) => x.0,
            _ => 0,
        }
    }

    fn perform_complete_event(
        &mut self,
        current_sec: f32,
        mut on_event: &mut (impl FnMut(Event) + ?Sized),
    ) {
        match self {
            Self::DirectSourceOver(_) => (),
            Self::ColorTint(t, _) => t.process_on_complete(current_sec, on_event),
            Self::FillColor(t) => t.process_on_complete(current_sec, on_event),
            Self::ColorTintBackdropBlur(t, stdev, _) => {
                t.process_on_complete(current_sec, &mut on_event);
                stdev.process_on_complete(current_sec, &mut on_event);
            }
            Self::FillColorBackdropBlur(t, stdev) => {
                t.process_on_complete(current_sec, &mut on_event);
                stdev.process_on_complete(current_sec, &mut on_event);
            }
            Self::FillLinearGradient(_) => {}
            Self::FillRadialGradient(_) => {}
            Self::FillCornerGradient(_, c) => c.process_on_complete(current_sec, on_event),
            Self::ColorPickerGradientBox(t) => {
                t.process_on_complete(current_sec, on_event);
            }
        }
    }
}

#[derive(Debug, Clone)]
pub struct CompositeTexture {
    pub id: TextureID,
    pub r#type: TextureType,
    pub mapping: TextureMappingMode,
    pub slice_borders: [f32; 4],
}

#[derive(Debug, Clone, Copy)]
pub enum TextureType {
    Mask,
    Color,
}
impl TextureType {
    #[inline(always)]
    const fn to_index(&self) -> u32 {
        match self {
            Self::Mask => 0,
            Self::Color => 1,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum TextureMappingMode {
    Stretch,
    Repeat,
}
impl TextureMappingMode {
    const fn shader_mode_value(&self) -> f32 {
        match self {
            Self::Stretch => 0.0,
            Self::Repeat => 1.0,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum CompositeRectScaleFactor {
    NoScale,
    UI,
}

#[derive(Debug, Clone)]
pub struct CompositeRect<Event> {
    pub active: bool,
    // transform
    pub scale_factor: CompositeRectScaleFactor,
    pub offset: [AnimatableValue<f32, Event>; 2],
    pub size: [AnimatableValue<f32, Event>; 2],
    pub relative_offset_adjustment: [f32; 2],
    pub relative_size_adjustment: [f32; 2],
    pub pivot: [f32; 2],
    pub scale_x: AnimatableValue<f32, Event>,
    pub scale_y: AnimatableValue<f32, Event>,
    pub parent: Option<usize>,
    pub children: Vec<usize>,
    // visual
    pub has_bitmap: bool,
    pub composite_mode: CompositeMode<Event>,
    pub custom_render_token: Option<CustomRenderToken>,
    pub corner_radius: CornerRadius,
    pub border: Option<Border<Event>>,
    pub softedge: f32,
    pub opacity: AnimatableValue<f32, Event>,
    // text
    pub text: Option<CompositeRectText<Event>>,
    // clip
    pub clip_child: Option<ClipConfig>,
}
impl<Event> Default for CompositeRect<Event> {
    fn default() -> Self {
        Self {
            active: true,
            has_bitmap: false,
            scale_factor: CompositeRectScaleFactor::UI,
            corner_radius: CornerRadius::default(),
            border: None,
            softedge: 0.0,
            offset: [const { AnimatableValue::Value(0.0) }; 2],
            size: [const { AnimatableValue::Value(0.0) }; 2],
            relative_offset_adjustment: [0.0, 0.0],
            relative_size_adjustment: [0.0, 0.0],
            clip_child: None,
            composite_mode: CompositeMode::FillColor(AnimatableValue::Value(
                RGBAColor::BLACK_TRANSPARENT,
            )),
            custom_render_token: None,
            opacity: AnimatableValue::Value(1.0),
            pivot: [0.5; 2],
            scale_x: AnimatableValue::Value(1.0),
            scale_y: AnimatableValue::Value(1.0),
            text: None,
            parent: None,
            children: Vec::new(),
        }
    }
}
impl<Event> CompositeRect<Event> {
    #[inline(always)]
    pub fn build() -> CompositeRectBuilder<Event> {
        CompositeRectBuilder {
            temp: CompositeRect::default(),
        }
    }

    fn perform_complete_event(
        &mut self,
        current_sec: f32,
        mut on_event: &mut (impl FnMut(Event) + ?Sized),
    ) {
        self.offset[0].process_on_complete(current_sec, &mut on_event);
        self.offset[1].process_on_complete(current_sec, &mut on_event);
        self.size[0].process_on_complete(current_sec, &mut on_event);
        self.size[1].process_on_complete(current_sec, &mut on_event);
        self.opacity.process_on_complete(current_sec, &mut on_event);
        self.scale_x.process_on_complete(current_sec, &mut on_event);
        self.scale_y.process_on_complete(current_sec, &mut on_event);
        self.composite_mode
            .perform_complete_event(current_sec, &mut on_event);
        if let Some(ref mut b) = self.border {
            b.perform_complete_event(current_sec, &mut on_event);
        }
        if let Some(ref mut t) = self.text {
            t.perform_complete_event(current_sec, &mut on_event);
        }
    }
}

#[must_use]
pub struct CompositeRectBuilder<Event> {
    temp: CompositeRect<Event>,
}
impl<Event> CompositeRectBuilder<Event> {
    #[inline(always)]
    pub fn create(self, registry: &mut CompositeTree<Event>) -> CompositeTreeRef {
        registry.create(self.temp)
    }

    pub const fn unscaled(mut self) -> Self {
        self.temp.scale_factor = CompositeRectScaleFactor::NoScale;
        self
    }

    pub fn offset(
        mut self,
        x: AnimatableValue<f32, Event>,
        y: AnimatableValue<f32, Event>,
    ) -> Self {
        self.temp.offset = [x, y];
        self
    }

    #[inline(always)]
    pub fn offset_imm(self, x: f32, y: f32) -> Self {
        self.offset(AnimatableValue::Value(x), AnimatableValue::Value(y))
    }

    pub fn size_imm(mut self, w: f32, h: f32) -> Self {
        self.temp.size = [AnimatableValue::Value(w), AnimatableValue::Value(h)];
        self
    }

    pub fn rect_imm(mut self, r: Rect<LogicalUnit>) -> Self {
        self.temp.offset = [
            AnimatableValue::Value(r.left),
            AnimatableValue::Value(r.top),
        ];
        self.temp.size = [
            AnimatableValue::Value(r.width),
            AnimatableValue::Value(r.height),
        ];
        self
    }

    pub const fn relative_offset_adjustment(mut self, x: f32, y: f32) -> Self {
        self.temp.relative_offset_adjustment = [x, y];
        self
    }

    pub const fn relative_size_adjustment(mut self, w: f32, h: f32) -> Self {
        self.temp.relative_size_adjustment = [w, h];
        self
    }

    pub const fn expand_full(mut self) -> Self {
        self.temp.relative_size_adjustment = [1.0, 1.0];
        self
    }

    pub const fn expand_width(mut self) -> Self {
        self.temp.relative_size_adjustment[0] = 1.0;
        self
    }

    pub const fn expand_height(mut self) -> Self {
        self.temp.relative_size_adjustment[1] = 1.0;
        self
    }

    pub const fn anchor_parent_bottom(mut self) -> Self {
        self.temp.relative_offset_adjustment[1] = 1.0;
        self
    }

    pub const fn anchor_parent_right(mut self) -> Self {
        self.temp.relative_offset_adjustment[0] = 1.0;
        self
    }

    #[inline(always)]
    pub fn centering(mut self) -> Self {
        let [AnimatableValue::Value(w), AnimatableValue::Value(h)] = self.temp.size else {
            panic!("cannot compute centering for animated size");
        };

        self.temp.relative_offset_adjustment = [0.5, 0.5];
        self.temp.offset = [
            AnimatableValue::Value(-w * 0.5),
            AnimatableValue::Value(-h * 0.5),
        ];
        self
    }

    pub fn composite(mut self, mode: CompositeMode<Event>) -> Self {
        self.temp.has_bitmap = true;
        self.temp.composite_mode = mode;
        self
    }

    #[inline(always)]
    pub fn composite_fill_color_imm(self, color: RGBAColor) -> Self {
        self.composite(CompositeMode::FillColor(AnimatableValue::Value(color)))
    }

    pub fn opacity(mut self, opacity: AnimatableValue<f32, Event>) -> Self {
        self.temp.opacity = opacity;
        self
    }

    #[inline(always)]
    pub fn opacity_imm(self, opacity: f32) -> Self {
        self.opacity(AnimatableValue::Value(opacity))
    }

    #[inline(always)]
    pub fn opacity_anim(self, template: AnimationTemplate<f32>, start_sec: f32) -> Self {
        self.opacity(AnimatableValue::from_template(template, start_sec))
    }

    #[inline(always)]
    pub fn scale_x_imm(mut self, x: f32) -> Self {
        self.temp.scale_x = AnimatableValue::Value(x);
        self
    }

    pub fn border(mut self, border: Border<Event>) -> Self {
        self.temp.has_bitmap = true; // Borderはbitmap生成しないと描画されない
        self.temp.border = Some(border);
        self
    }

    pub fn corner_radius(mut self, corner_radius: CornerRadius) -> Self {
        self.temp.corner_radius = corner_radius;
        self
    }

    #[inline(always)]
    pub const fn clip_child_hard(mut self) -> Self {
        self.temp.clip_child = Some(ClipConfig::HARD);
        self
    }

    #[inline(always)]
    pub fn clip_child_soft_all(mut self, softness: SafeF32) -> Self {
        self.temp.clip_child = Some(ClipConfig {
            left_softness: softness,
            top_softness: softness,
            right_softness: softness,
            bottom_softness: softness,
        });

        self
    }

    pub fn text(mut self, text: impl Into<CompositeRectText<Event>>) -> Self {
        // UI Scaleにしないと表示がおかしくなる
        self.temp.scale_factor = CompositeRectScaleFactor::UI;
        self.temp.text = Some(text.into());
        self
    }
}

#[must_use]
pub struct CompositeRectModificationChain<'r, Event> {
    storage: &'r mut CompositeTree<Event>,
    target: *mut CompositeRect<Event>,
    r: CompositeTreeRef,
    dirty: bool,
    text_layout_dirty: bool,
}
impl<'r, Event> Drop for CompositeRectModificationChain<'r, Event> {
    #[inline(always)]
    fn drop(&mut self) {
        tracing::warn!("CompositeRectModificationChain does not finished correctly!");
    }
}
impl<'r, Event> CompositeRectModificationChain<'r, Event> {
    pub fn apply(self) {
        if self.dirty {
            self.storage.mark_dirty(self.r);
        }
        if self.text_layout_dirty {
            self.storage.mark_text_layout_dirty(self.r);
        }

        core::mem::forget(self);
    }

    pub fn set_active(mut self, a: bool) -> Self {
        self.dirty = core::mem::replace(&mut unsafe { &mut *self.target }.active, a) != a;
        self
    }

    pub fn activate(mut self) -> Self {
        unsafe { &mut *self.target }.active = true;
        self.dirty = true;
        self
    }

    pub fn deactivate(mut self) -> Self {
        unsafe { &mut *self.target }.active = false;
        self.dirty = true;
        self
    }

    pub fn offset(mut self, x: AnimatableValue<f32, Event>, y: AnimatableValue<f32, Event>) -> Self
    where
        Event: PartialEq,
    {
        let t = unsafe { &mut *self.target };
        self.dirty = t.offset[0] != x || t.offset[1] != y || self.dirty;
        t.offset = [x, y];
        self
    }

    #[inline(always)]
    pub fn offset_imm(self, x: f32, y: f32) -> Self
    where
        Event: PartialEq,
    {
        self.offset(AnimatableValue::Value(x), AnimatableValue::Value(y))
    }

    #[inline(always)]
    pub fn rect_imm(self, rect: Rect<LogicalUnit>) -> Self
    where
        Event: PartialEq,
    {
        self.offset_imm(rect.left, rect.top)
            .size_imm(rect.width, rect.height)
    }

    pub fn y(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.offset[1] = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn y_imm(self, v: f32) -> Self {
        self.y(AnimatableValue::Value(v))
    }

    pub fn x(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.offset[0] = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn x_imm(self, v: f32) -> Self {
        self.x(AnimatableValue::Value(v))
    }

    pub fn size(mut self, w: AnimatableValue<f32, Event>, h: AnimatableValue<f32, Event>) -> Self
    where
        Event: PartialEq,
    {
        let t = unsafe { &mut *self.target };
        self.dirty = t.size[0] != w || t.size[1] != h || self.dirty;
        t.size = [w, h];
        self
    }

    #[inline(always)]
    pub fn size_imm(self, w: f32, h: f32) -> Self
    where
        Event: PartialEq,
    {
        self.size(AnimatableValue::Value(w), AnimatableValue::Value(h))
    }

    pub fn width(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.size[0] = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn width_imm(self, v: f32) -> Self {
        self.width(AnimatableValue::Value(v))
    }

    pub fn height(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.size[1] = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn height_imm(self, v: f32) -> Self {
        self.height(AnimatableValue::Value(v))
    }

    pub fn scale_x(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.scale_x = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn scale_x_imm(self, v: f32) -> Self {
        self.scale_x(AnimatableValue::Value(v))
    }

    pub fn scale_y(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.scale_y = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn scale_y_imm(self, v: f32) -> Self {
        self.scale_y(AnimatableValue::Value(v))
    }

    pub fn scale(mut self, v: AnimatableValue<f32, Event>) -> Self
    where
        Event: Clone,
    {
        unsafe { &mut *self.target }.scale_x = v.clone();
        unsafe { &mut *self.target }.scale_y = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn scale_imm(self, v: f32) -> Self
    where
        Event: Clone,
    {
        self.scale(AnimatableValue::Value(v))
    }

    pub fn opacity(mut self, v: AnimatableValue<f32, Event>) -> Self {
        unsafe { &mut *self.target }.opacity = v;
        self.dirty = true;
        self
    }

    #[inline(always)]
    pub fn opacity_imm(self, v: f32) -> Self {
        self.opacity(AnimatableValue::Value(v))
    }

    pub fn has_bitmap(mut self, has: bool) -> Self {
        unsafe { &mut *self.target }.has_bitmap = has;
        self.dirty = true;
        self
    }

    pub fn composite_mode(mut self, v: CompositeMode<Event>) -> Self {
        unsafe { &mut *self.target }.composite_mode = v;
        self.dirty = true;
        self
    }

    pub fn corner_radius(mut self, v: CornerRadius) -> Self {
        unsafe { &mut *self.target }.corner_radius = v;
        self.dirty = true;
        self
    }

    pub fn border(mut self, v: Border<Event>) -> Self {
        unsafe { &mut *self.target }.border = Some(v);
        self.dirty = true;
        self
    }

    pub fn border_color(mut self, v: AnimatableValue<RGBAColor, Event>) -> Self {
        unsafe { &mut *self.target }
            .border
            .get_or_insert_default()
            .color = v;
        self.dirty = true;
        self
    }

    pub fn rm_text(mut self) -> Self {
        unsafe { &mut *self.target }.text = None;
        self.dirty = true;
        self
    }

    pub fn text(mut self, t: impl Into<CompositeRectText<Event>>) -> Self {
        unsafe { &mut *self.target }.text = Some(t.into());
        self.dirty = true;
        self.text_layout_dirty = true;
        self
    }

    pub fn text_runs(mut self, xs: Vec<CompositeRectTextRun<Event>>) -> Self {
        unsafe { &mut *self.target }
            .text
            .get_or_insert_default()
            .runs = xs;
        self.dirty = true;
        self.text_layout_dirty = true;
        self
    }

    pub fn text_run(self, xs: impl Into<CompositeRectTextRun<Event>>) -> Self {
        self.text_runs(vec![xs.into()])
    }
}

#[derive(Debug, Clone)]
pub enum Gradient {
    Linear {
        start_color: [f32; 4],
        end_color: [f32; 4],
        start_pos_relative: [f32; 2],
        end_pos_relative: [f32; 2],
    },
    Radial {
        start_color: [f32; 4],
        end_color: [f32; 4],
        center_relative: [f32; 2],
        radius: [f32; 2],
    },
    Corner {
        right_top: [f32; 4],
        left_bottom: [f32; 4],
        right_bottom: [f32; 4],
    },
}

#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CompositeTreeRef(usize);
impl CompositeTreeRef {
    #[inline(always)]
    pub fn entity<'c, Event>(&self, mgr: &'c CompositeTree<Event>) -> &'c CompositeRect<Event> {
        mgr.get(*self)
    }

    #[inline(always)]
    pub fn entity_mut<'c, Event>(
        &self,
        mgr: &'c mut CompositeTree<Event>,
    ) -> &'c mut CompositeRect<Event> {
        mgr.get_mut(*self)
    }

    #[inline(always)]
    pub fn entity_mut_dirtified<'c, Event>(
        &self,
        mgr: &'c mut CompositeTree<Event>,
    ) -> &'c mut CompositeRect<Event> {
        mgr.mark_dirty(*self);
        mgr.get_mut(*self)
    }

    #[inline(always)]
    pub fn mark_dirty<Event>(&self, mgr: &mut CompositeTree<Event>) {
        mgr.mark_dirty(*self);
    }
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct GradientRef(u32);

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct CompositeTreeFloatParameterRef(usize);

enum DirtyFloatParameter<Event> {
    Modified(Parameter<f32, Event>),
    Deleted,
}

struct CompositeTreeParameterStoreSyncBuffer<Event> {
    dirty_float_parameters: Vec<(usize, DirtyFloatParameter<Event>)>,
    push_float_parameters: Vec<Parameter<f32, Event>>,
}
impl<Event> CompositeTreeParameterStoreSyncBuffer<Event> {
    pub fn clean(&mut self, render: &mut CompositeTreeParameterStoreRender<Event>) {
        for x in self.push_float_parameters.drain(..) {
            render.float_parameters.push(x);
            render.float_values.push(0.0);
        }

        for (n, x) in self.dirty_float_parameters.drain(..) {
            match x {
                DirtyFloatParameter::Modified(x) => {
                    render.float_parameters[n] = x;
                    render.float_values[n] = 0.0;
                }
                DirtyFloatParameter::Deleted => {
                    // TODO: 削除が明示的に必要になったら書く
                }
            }
        }
    }
}

pub struct CompositeTreeParameterStore<Event> {
    dirty_float_parameters: HashMap<usize, DirtyFloatParameter<Event>>,
    push_float_parameters: Vec<Parameter<f32, Event>>,
    unused_float_parameters: BTreeSet<usize>,
    float_parameter_store_size: usize,
}
impl<Event> CompositeTreeParameterStore<Event> {
    pub fn alloc_float(&mut self, init: Parameter<f32, Event>) -> CompositeTreeFloatParameterRef {
        if let Some(x) = self.unused_float_parameters.pop_first() {
            self.dirty_float_parameters
                .insert(x, DirtyFloatParameter::Modified(init));
            return CompositeTreeFloatParameterRef(x);
        }

        let id = CompositeTreeFloatParameterRef(self.float_parameter_store_size);
        self.float_parameter_store_size += 1;
        self.push_float_parameters.push(init);
        id
    }

    pub fn free_float(&mut self, r: CompositeTreeFloatParameterRef) {
        self.unused_float_parameters.insert(r.0);
        self.dirty_float_parameters
            .insert(r.0, DirtyFloatParameter::Deleted);
    }

    pub fn set_float(&mut self, r: CompositeTreeFloatParameterRef, a: Parameter<f32, Event>) {
        self.dirty_float_parameters
            .insert(r.0, DirtyFloatParameter::Modified(a));
    }

    fn commit(&mut self, sync: &mut CompositeTreeParameterStoreSyncBuffer<Event>) {
        sync.push_float_parameters
            .extend(self.push_float_parameters.drain(..));
        sync.dirty_float_parameters
            .extend(self.dirty_float_parameters.drain());
    }
}

struct CompositeRectCache {
    text_render_scale: f32,
    text_rects: Vec<GlyphPlacementBox>,
    text_width: f32,
    text_height: f32,
    text_max_width: Option<f32>,
}
impl CompositeRectCache {
    fn new() -> Self {
        Self {
            text_render_scale: 1.0,
            text_rects: Vec::new(),
            text_width: 0.0,
            text_height: 0.0,
            text_max_width: None,
        }
    }
}

enum DirtyRect {
    Modified,
    Deleted,
}

enum DirtyRectSync<Event> {
    Modified(CompositeRect<Event>, DirtyFlagSet),
    Deleted,
}

#[derive(Clone)]
struct DirtyFlagSet {
    dirty: bool,
    text_layout_dirty: bool,
}

pub struct CompositeTreeSyncBuffer<Event> {
    pushed_rects: Vec<CompositeRect<Event>>,
    dirty_rects: Vec<(usize, DirtyRectSync<Event>)>,
    pushed_gradients: Vec<Gradient>,
    dirty_gradients: Vec<(u32, Gradient)>,
    parameter_store: CompositeTreeParameterStoreSyncBuffer<Event>,
}
impl<Event> CompositeTreeSyncBuffer<Event> {
    pub fn new() -> Self {
        Self {
            pushed_rects: Vec::new(),
            dirty_rects: Vec::new(),
            pushed_gradients: Vec::new(),
            dirty_gradients: Vec::new(),
            parameter_store: CompositeTreeParameterStoreSyncBuffer {
                push_float_parameters: Vec::new(),
                dirty_float_parameters: Vec::new(),
            },
        }
    }

    pub fn clean(&mut self, render: &mut CompositeTreeRender<Event>) {
        let _ = render.rects.try_reserve(self.pushed_rects.len());
        let _ = render.caches.try_reserve(self.pushed_rects.len());
        let _ = render.dirty_flags.try_reserve(self.pushed_rects.len());
        for x in self.pushed_rects.drain(..) {
            render.rects.push(x);
            render.dirty_flags.push(DirtyFlagSet {
                dirty: true,
                text_layout_dirty: true,
            });
            render.caches.push(CompositeRectCache::new());
        }

        for (n, x) in self.dirty_rects.drain(..) {
            match x {
                DirtyRectSync::Modified(new, df) => {
                    render.rects[n] = new;
                    // Host側でtrueになってるやつだけtrueにする
                    render.dirty_flags[n].dirty = render.dirty_flags[n].dirty || df.dirty;
                    render.dirty_flags[n].text_layout_dirty =
                        render.dirty_flags[n].text_layout_dirty || df.text_layout_dirty;
                }
                DirtyRectSync::Deleted => {
                    render.rects[n].active = false;
                }
            }
        }

        let _ = render.gradients.try_reserve(self.pushed_gradients.len());
        let _ = render
            .gradient_dirty_flags
            .try_reserve(self.pushed_gradients.len());
        for x in self.pushed_gradients.drain(..) {
            render.gradients.push(x);
            render.gradient_dirty_flags.push(true);
        }
        for (id, data) in self.dirty_gradients.drain(..) {
            render.gradients[id as usize] = data;
            render.gradient_dirty_flags[id as usize] = true;
        }

        self.parameter_store.clean(&mut render.parameter_store);
    }
}

pub struct CompositeTree<Event> {
    rects: Vec<CompositeRect<Event>>,
    dirty_flags: Vec<DirtyFlagSet>,
    pushed_rects: Vec<usize>,
    dirty_rects: HashMap<usize, DirtyRect>,
    unused: BTreeSet<usize>,
    gradients: Vec<Gradient>,
    pushed_gradients: Vec<u32>,
    dirty_gradients: HashSet<u32>,
    unused_gradients: BTreeSet<u32>,
    dirty: bool,
    parameter_store: CompositeTreeParameterStore<Event>,
}
impl<Event> CompositeTree<Event> {
    pub fn new() -> Self {
        Self {
            rects: Vec::new(),
            dirty_flags: Vec::new(),
            pushed_rects: Vec::new(),
            dirty_rects: HashMap::new(),
            unused: BTreeSet::new(),
            gradients: Vec::new(),
            pushed_gradients: Vec::new(),
            dirty_gradients: HashSet::new(),
            unused_gradients: BTreeSet::new(),
            dirty: false,
            parameter_store: CompositeTreeParameterStore {
                push_float_parameters: Vec::new(),
                dirty_float_parameters: HashMap::new(),
                unused_float_parameters: BTreeSet::new(),
                float_parameter_store_size: 0,
            },
        }
    }

    pub fn create(&mut self, data: CompositeRect<Event>) -> CompositeTreeRef {
        if let Some(x) = self.unused.pop_first() {
            self.rects[x] = data;
            self.dirty_flags[x].dirty = true;
            self.dirty_flags[x].text_layout_dirty = true;
            self.dirty_rects.insert(x, DirtyRect::Modified);
            return CompositeTreeRef(x);
        }

        let id = CompositeTreeRef(self.rects.len());
        self.rects.push(data);
        self.dirty_flags.push(DirtyFlagSet {
            dirty: true,
            text_layout_dirty: true,
        });
        self.pushed_rects.push(id.0);
        id
    }

    pub fn free(&mut self, index: CompositeTreeRef) {
        // unlink relations
        self.remove_child(index);
        for x in self.rects[index.0].children.drain(..).collect::<Vec<_>>() {
            self.rects[x].parent = None;
        }

        self.unused.insert(index.0);
        self.dirty_rects.insert(index.0, DirtyRect::Deleted);
    }

    pub fn create_gradient(&mut self, data: Gradient) -> GradientRef {
        if let Some(x) = self.unused_gradients.pop_first() {
            self.gradients[x as usize] = data;
            self.dirty_gradients.insert(x);

            return GradientRef(x);
        }

        let id = self.gradients.len().try_into().expect("too many gradients");
        self.gradients.push(data);
        self.pushed_gradients.push(id);
        GradientRef(id)
    }

    pub fn free_gradient(&mut self, index: GradientRef) {
        self.unused_gradients.insert(index.0);
    }

    pub fn free_all(&mut self, index: CompositeTreeRef) {
        let mut stack = vec![index.0];
        while let Some(c) = stack.pop() {
            stack.extend(self.rects[c].children.drain(..));
            self.free(CompositeTreeRef(c));
        }
    }

    #[inline(always)]
    pub fn get(&self, index: CompositeTreeRef) -> &CompositeRect<Event> {
        &self.rects[index.0]
    }

    #[inline(always)]
    pub fn get_mut(&mut self, index: CompositeTreeRef) -> &mut CompositeRect<Event> {
        &mut self.rects[index.0]
    }

    pub fn begin_mod_chain<'r>(
        &'r mut self,
        r: CompositeTreeRef,
    ) -> CompositeRectModificationChain<'r, Event> {
        CompositeRectModificationChain {
            target: &mut self.rects[r.0],
            storage: self,
            r,
            dirty: false,
            text_layout_dirty: false,
        }
    }

    pub fn set_gradient(&mut self, r: GradientRef, data: Gradient) {
        self.gradients[r.0 as usize] = data;
        self.dirty_gradients.insert(r.0);
    }

    pub fn mark_dirty(&mut self, index: CompositeTreeRef) {
        self.dirty_flags[index.0].dirty = true;
        self.dirty_rects.insert(index.0, DirtyRect::Modified);
        self.dirty = true;
    }

    pub fn mark_text_layout_dirty(&mut self, index: CompositeTreeRef) {
        self.dirty_flags[index.0].text_layout_dirty = true;
        self.dirty_rects.insert(index.0, DirtyRect::Modified);
        self.dirty = true;
    }

    pub fn mark_dirty_all(&mut self, index: CompositeTreeRef) {
        self.dirty_flags[index.0].dirty = true;
        if self.rects[index.0].text.is_some() {
            self.dirty_flags[index.0].text_layout_dirty = true;
        }
        self.dirty_rects.insert(index.0, DirtyRect::Modified);
        self.dirty = true;
    }

    pub fn commit(&mut self, sync_buffer: &mut CompositeTreeSyncBuffer<Event>)
    where
        Event: Clone,
    {
        let _ = sync_buffer
            .pushed_rects
            .try_reserve(self.pushed_rects.len() + self.dirty_rects.len());
        for n in self.pushed_rects.drain(..) {
            sync_buffer.pushed_rects.push(self.rects[n].clone());
            self.dirty_flags[n].dirty = false;
            self.dirty_flags[n].text_layout_dirty = false;
        }
        for (n, x) in self.dirty_rects.drain() {
            match x {
                DirtyRect::Modified => {
                    sync_buffer.dirty_rects.push((
                        n,
                        DirtyRectSync::Modified(self.rects[n].clone(), self.dirty_flags[n].clone()),
                    ));
                    self.dirty_flags[n].dirty = false;
                    self.dirty_flags[n].text_layout_dirty = false;
                }
                DirtyRect::Deleted => {
                    sync_buffer.dirty_rects.push((n, DirtyRectSync::Deleted));
                }
            }
        }

        let _ = sync_buffer
            .pushed_gradients
            .try_reserve(self.pushed_gradients.len() + self.dirty_gradients.len());
        for n in self.pushed_gradients.drain(..) {
            sync_buffer
                .pushed_gradients
                .push(self.gradients[n as usize].clone());
            self.dirty_gradients.remove(&n);
        }
        for n in self.dirty_gradients.drain() {
            sync_buffer
                .dirty_gradients
                .push((n, self.gradients[n as usize].clone()));
        }

        self.parameter_store
            .commit(&mut sync_buffer.parameter_store);

        self.dirty = false;
    }

    pub fn add_child(&mut self, parent: CompositeTreeRef, child: CompositeTreeRef) {
        if let Some(p) = self.rects[child.0].parent.replace(parent.0) {
            // unlink from old parent
            self.rects[p].children.retain(|&x| x != child.0);
            self.dirty_rects.insert(p, DirtyRect::Modified);
        }

        self.rects[parent.0].children.push(child.0);
        self.dirty_rects.insert(parent.0, DirtyRect::Modified);
        self.dirty = true;
    }

    pub fn remove_child(&mut self, child: CompositeTreeRef) {
        if let Some(p) = self.rects[child.0].parent.take() {
            self.rects[p].children.retain(|&x| x != child.0);
            self.dirty_rects.insert(p, DirtyRect::Modified);
            self.dirty = true;
        }
    }

    pub const fn parameter_store(&self) -> &CompositeTreeParameterStore<Event> {
        &self.parameter_store
    }

    pub const fn parameter_store_mut(&mut self) -> &mut CompositeTreeParameterStore<Event> {
        &mut self.parameter_store
    }
}

pub struct CustomRenderContext {
    pub rt_size: br::Extent2D,
    pub active_render_pass: br::vk::VkRenderPass,
    pub active_subpass_index: u32,
}
pub trait CustomRenderHandler {
    fn inject<'r>(
        &mut self,
        token: CustomRenderToken,
        size: Size<PixelsUnit>,
        position_modifier_matrix: &Matrix4<SafeF32>,
        ctx: CustomRenderContext,
        rec: br::CmdRecord<'r>,
    ) -> br::CmdRecord<'r>;
}
#[repr(transparent)]
pub struct CustomRenderHandlerFn<F>(pub F)
where
    F: for<'x> FnMut(
        CustomRenderToken,
        Size<PixelsUnit>,
        &Matrix4<SafeF32>,
        CustomRenderContext,
        br::CmdRecord<'x>,
    ) -> br::CmdRecord<'x>;
impl<F> CustomRenderHandler for CustomRenderHandlerFn<F>
where
    F: for<'x> FnMut(
        CustomRenderToken,
        Size<PixelsUnit>,
        &Matrix4<SafeF32>,
        CustomRenderContext,
        br::CmdRecord<'x>,
    ) -> br::CmdRecord<'x>,
{
    #[inline(always)]
    fn inject<'r>(
        &mut self,
        token: CustomRenderToken,
        size: Size<PixelsUnit>,
        position_modifier_matrix: &Matrix4<SafeF32>,
        ctx: CustomRenderContext,
        rec: br::CmdRecord<'r>,
    ) -> br::CmdRecord<'r> {
        self.0(token, size, position_modifier_matrix, ctx, rec)
    }
}
pub struct EmptyCustomRenderHandler;
impl CustomRenderHandler for EmptyCustomRenderHandler {
    #[inline(always)]
    fn inject<'r>(
        &mut self,
        _token: CustomRenderToken,
        _size: Size<PixelsUnit>,
        _position_modifier_matrix: &Matrix4<SafeF32>,
        _ctx: CustomRenderContext,
        rec: bedrock::CmdRecord<'r>,
    ) -> bedrock::CmdRecord<'r> {
        rec
    }
}
