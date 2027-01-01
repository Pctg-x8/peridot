use core::cell::Cell;
use std::rc::Rc;

use shared::{LogicalUnit, Rect, Size, range_from_len};

use crate::{
    input::{
        EventContinueControl, InputEventContext,
        hittest::{
            CursorShape, HitTestTreeActionHandler, HitTestTreeData, HitTestTreeRef,
            PointerActionArgs, PointerButtonActionArgs,
        },
    },
    rendering::{
        MainThreadTextureIDIssuer, Normalized2DStaticMeshTexture,
        Normalized2DStaticMeshTextureLazyInit, RenderMessageSender,
        composite::{
            AnimatableValue, AnimationCurve, AnimationTemplate, Border, CompositeMode,
            CompositeRect, CompositeRectScaleFactor, CompositeRectText,
            CompositeRectTextHorizontalAlignment, CompositeRectTextRun,
            CompositeRectTextVerticalAlignment, CompositeTexture, CompositeTree, CompositeTreeRef,
            CornerRadius, RGBAColor, TextureMappingMode, TextureType,
        },
        text::{FontID, TextLayout},
    },
    uicore::{
        MeasureContext, RenderContext, TeardownContext, View, ViewLayoutStateStore,
        ViewRenderElements,
    },
};

const CHECKMARK_ACTIVATE_OPACITY_ANIM: AnimationTemplate<f32> = AnimationTemplate {
    from_value: 0.0,
    to_value: 1.0,
    curve: AnimationCurve::Linear,
    duration: 0.1,
};

const CHECKMARK_ACTIVATE_SCALE_ANIM: AnimationTemplate<f32> = AnimationTemplate {
    from_value: 1.5,
    to_value: 1.0,
    curve: AnimationCurve::EASE_IN,
    duration: 0.15,
};

static SHARED_CHECK_ICON: Normalized2DStaticMeshTextureLazyInit =
    Normalized2DStaticMeshTextureLazyInit::new(Normalized2DStaticMeshTexture {
        width: 12.0,
        height: 12.0,
        vertices: &[
            [0.0, 0.4],
            [0.0, 0.6],
            [0.4, 0.7],
            [0.4, 0.9],
            [1.0, 0.1],
            [1.0, 0.3],
        ],
        indices: &[0, 1, 2, 1, 2, 3, 2, 3, 4, 3, 4, 5],
    });

pub struct CheckmarkVisual {
    ct_check: CompositeTreeRef,
    current: Cell<bool>,
}
impl CheckmarkVisual {
    pub fn new<E>(
        composite_tree: &mut CompositeTree<E>,
        main_thread_texture_id_issuer: &mut MainThreadTextureIDIssuer,
        rt_sender: &RenderMessageSender,
        ct_external_config: impl FnOnce() -> CompositeRect<E>,
    ) -> Self {
        let ct_root = composite_tree.create(CompositeRect {
            pivot: [0.5, 0.5],
            has_bitmap: true,
            composite_mode: CompositeMode::ColorTint(
                AnimatableValue::Value(RGBAColor::WHITE_OPAQUE),
                CompositeTexture {
                    id: SHARED_CHECK_ICON.get(main_thread_texture_id_issuer, rt_sender),
                    r#type: TextureType::Mask,
                    mapping: TextureMappingMode::Stretch,
                    slice_borders: [0.0; 4],
                },
            ),
            opacity: AnimatableValue::Value(0.0),
            ..ct_external_config()
        });

        Self {
            ct_check: ct_root,
            current: Cell::new(false),
        }
    }

    pub const fn ct(&self) -> CompositeTreeRef {
        self.ct_check
    }

    pub fn set<E: Clone>(
        &self,
        checked: bool,
        composite_tree: &mut CompositeTree<E>,
        current_sec: f32,
    ) {
        if self.current.replace(checked) == checked {
            // no changes
            return;
        }

        composite_tree
            .begin_mod_chain(self.ct_check)
            .opacity(
                if checked {
                    CHECKMARK_ACTIVATE_OPACITY_ANIM.clone()
                } else {
                    CHECKMARK_ACTIVATE_OPACITY_ANIM.clone().flip()
                }
                .into_value(current_sec),
            )
            .scale(
                if checked {
                    CHECKMARK_ACTIVATE_SCALE_ANIM.clone()
                } else {
                    CHECKMARK_ACTIVATE_SCALE_ANIM.clone().flip()
                }
                .into_value(current_sec),
            )
            .apply();
    }

    pub fn set_without_transition<E: Clone>(
        &self,
        checked: bool,
        composite_tree: &mut CompositeTree<E>,
    ) {
        if self.current.replace(checked) == checked {
            // no changes
            return;
        }

        composite_tree
            .begin_mod_chain(self.ct_check)
            .opacity_imm(if checked { 1.0 } else { 0.0 })
            .scale_imm(1.0)
            .apply();
    }
}

const TOGGLE_BUTTON_HOVER_LIT_ANIM: AnimationTemplate<RGBAColor> = AnimationTemplate {
    from_value: RGBAColor([1.0, 1.0, 1.0, 0.0]),
    to_value: RGBAColor([1.0, 1.0, 1.0, 0.25]),
    curve: AnimationCurve::Linear,
    duration: 0.1,
};

pub struct ToggleButtonView {
    entity: Option<Rc<ToggleButtonEventHandler>>,
    label: String,
}
impl ToggleButtonView {
    pub fn new(label: String) -> Self {
        Self {
            entity: None,
            label,
        }
    }
}
impl View for ToggleButtonView {
    fn render(
        &mut self,
        layout_rect: Rect<LogicalUnit>,
        ctx: &mut RenderContext,
        _layout_state: &ViewLayoutStateStore,
    ) -> ViewRenderElements {
        let e = match self.entity {
            Some(ref e) => {
                ctx.composite_tree
                    .begin_mod_chain(e.ct_root)
                    .offset_imm(layout_rect.left, layout_rect.top)
                    .size_imm(layout_rect.width, layout_rect.height)
                    .apply();
                ctx.ht_manager.get_data_mut(e.ht_root).left = layout_rect.left;
                ctx.ht_manager.get_data_mut(e.ht_root).top = layout_rect.top;
                ctx.ht_manager.get_data_mut(e.ht_root).width = layout_rect.width;
                ctx.ht_manager.get_data_mut(e.ht_root).height = layout_rect.height;

                e
            }
            None => {
                // first render
                let ct_root = ctx.composite_tree.create(CompositeRect {
                    scale_factor: CompositeRectScaleFactor::UI,
                    offset: [
                        AnimatableValue::Value(layout_rect.left),
                        AnimatableValue::Value(layout_rect.top),
                    ],
                    size: [
                        AnimatableValue::Value(layout_rect.width),
                        AnimatableValue::Value(layout_rect.height),
                    ],
                    has_bitmap: true,
                    composite_mode: CompositeMode::FillColor(AnimatableValue::Value(
                        RGBAColor::WHITE_TRANSPARENT,
                    )),
                    border: Some(Border {
                        thickness: 1.0,
                        color: AnimatableValue::Value(RGBAColor::WHITE_OPAQUE),
                        ..Default::default()
                    }),
                    corner_radius: CornerRadius::all(8.0),
                    text: Some(CompositeRectText {
                        runs: vec![CompositeRectTextRun {
                            content: self.label.clone(),
                            font_id: FontID::UIDefault,
                            color: AnimatableValue::Value(RGBAColor::WHITE_OPAQUE),
                            ..Default::default()
                        }],
                        vertical_alignment: CompositeRectTextVerticalAlignment::Middle,
                        offset: [20.0, 0.0],
                        ..Default::default()
                    }),
                    ..Default::default()
                });
                let ht_root = ctx.ht_manager.create(HitTestTreeData {
                    left: layout_rect.left,
                    top: layout_rect.top,
                    width: layout_rect.width,
                    height: layout_rect.height,
                    cursor_shape: CursorShape::Pointer,
                    ..Default::default()
                });

                let checkvis = CheckmarkVisual::new(
                    ctx.composite_tree,
                    ctx.main_thread_texture_id_issuer,
                    ctx.system_link.rt_sender(),
                    || CompositeRect {
                        scale_factor: CompositeRectScaleFactor::UI,
                        offset: [
                            AnimatableValue::Value(SHARED_CHECK_ICON.width() * 0.5),
                            AnimatableValue::Value(-SHARED_CHECK_ICON.height() * 0.5),
                        ],
                        relative_offset_adjustment: [0.0, 0.5],
                        size: [
                            AnimatableValue::Value(SHARED_CHECK_ICON.width()),
                            AnimatableValue::Value(SHARED_CHECK_ICON.height()),
                        ],
                        ..Default::default()
                    },
                );

                ctx.composite_tree.add_child(ct_root, checkvis.ct());

                let eh = Rc::new(ToggleButtonEventHandler {
                    ct_root,
                    checkvis,
                    ht_root,
                });
                ctx.ht_manager.set_action_handler(ht_root, &eh);

                &*self.entity.insert(eh)
            }
        };

        ViewRenderElements {
            composite_tree: Some(e.ct_root),
            hit_tree: Some(e.ht_root),
            ..ViewRenderElements::EMPTY
        }
    }

    fn teardown(&mut self, ctx: &mut TeardownContext) {
        let Some(e) = self.entity.take() else {
            // not rendered
            return;
        };

        ctx.composite_tree.free_all(e.ct_root);
        ctx.ht_manager.free_all(e.ht_root);
    }

    fn measure_preferred_content_size(&self, ctx: &mut MeasureContext) -> Size<LogicalUnit> {
        let label_size = TextLayout::new_single(
            &self.label,
            FontID::UIDefault,
            ctx.system_link.font_set(),
            CompositeRectTextHorizontalAlignment::Start,
            None,
            None,
        )
        .size();

        // space for checkmark / rounding padding
        Size::new_logical(24.0 + label_size.width + 4.0, label_size.height + 8.0)
    }
}

struct ToggleButtonEventHandler {
    ct_root: CompositeTreeRef,
    ht_root: HitTestTreeRef,
    checkvis: CheckmarkVisual,
}
impl HitTestTreeActionHandler for ToggleButtonEventHandler {
    fn on_pointer_enter(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerActionArgs,
    ) -> EventContinueControl {
        context
            .composite_tree
            .begin_mod_chain(self.ct_root)
            .composite_mode(CompositeMode::FillColor(
                TOGGLE_BUTTON_HOVER_LIT_ANIM
                    .clone()
                    .into_value(context.current_sec),
            ))
            .apply();

        EventContinueControl::STOP_PROPAGATION
    }

    fn on_pointer_leave(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerActionArgs,
    ) -> EventContinueControl {
        context
            .composite_tree
            .begin_mod_chain(self.ct_root)
            .composite_mode(CompositeMode::FillColor(
                TOGGLE_BUTTON_HOVER_LIT_ANIM
                    .clone()
                    .flip()
                    .into_value(context.current_sec),
            ))
            .apply();

        EventContinueControl::STOP_PROPAGATION
    }

    fn on_click(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerButtonActionArgs,
    ) -> EventContinueControl {
        self.checkvis.set(
            !self.checkvis.current.get(),
            context.composite_tree,
            context.current_sec,
        );

        EventContinueControl::STOP_PROPAGATION
    }
}

const CHECKBOX_HOVER_BORDER_LIT_ANIM: AnimationTemplate<RGBAColor> = AnimationTemplate {
    from_value: RGBAColor([1.0, 1.0, 1.0, 0.5]),
    to_value: RGBAColor([1.0, 1.0, 1.0, 1.0]),
    curve: AnimationCurve::Linear,
    duration: 0.1,
};

pub struct CheckboxView {
    entity: Option<Rc<CheckboxEventHandler>>,
}
impl CheckboxView {
    pub fn new() -> Self {
        Self { entity: None }
    }
}
impl View for CheckboxView {
    fn render(
        &mut self,
        layout_rect: Rect<LogicalUnit>,
        ctx: &mut RenderContext,
        _layout_state: &ViewLayoutStateStore,
    ) -> ViewRenderElements {
        let e = match self.entity {
            Some(ref e) => {
                ctx.composite_tree
                    .begin_mod_chain(e.ct_root)
                    .offset_imm(layout_rect.left, layout_rect.top)
                    .size_imm(layout_rect.width, layout_rect.height)
                    .apply();
                ctx.ht_manager.get_data_mut(e.ht_root).left = layout_rect.left;
                ctx.ht_manager.get_data_mut(e.ht_root).top = layout_rect.top;
                ctx.ht_manager.get_data_mut(e.ht_root).width = layout_rect.width;
                ctx.ht_manager.get_data_mut(e.ht_root).height = layout_rect.height;

                e
            }
            None => {
                // first render
                let ct_root = ctx.composite_tree.create(CompositeRect {
                    scale_factor: CompositeRectScaleFactor::UI,
                    offset: [
                        AnimatableValue::Value(layout_rect.left),
                        AnimatableValue::Value(layout_rect.top),
                    ],
                    size: [
                        AnimatableValue::Value(layout_rect.width),
                        AnimatableValue::Value(layout_rect.height),
                    ],
                    has_bitmap: true,
                    composite_mode: CompositeMode::FillColor(AnimatableValue::Value(
                        RGBAColor::WHITE_TRANSPARENT,
                    )),
                    border: Some(Border {
                        thickness: 0.5,
                        color: AnimatableValue::Value(RGBAColor([1.0, 1.0, 1.0, 0.5])),
                        ..Default::default()
                    }),
                    corner_radius: CornerRadius::all(2.0),
                    ..Default::default()
                });
                let ht_root = ctx.ht_manager.create(HitTestTreeData {
                    left: layout_rect.left,
                    top: layout_rect.top,
                    width: layout_rect.width,
                    height: layout_rect.height,
                    cursor_shape: CursorShape::Pointer,
                    ..Default::default()
                });

                let checkvis = CheckmarkVisual::new(
                    ctx.composite_tree,
                    ctx.main_thread_texture_id_issuer,
                    ctx.system_link.rt_sender(),
                    || CompositeRect {
                        scale_factor: CompositeRectScaleFactor::UI,
                        offset: [
                            AnimatableValue::Value(-SHARED_CHECK_ICON.width() * 0.5),
                            AnimatableValue::Value(-SHARED_CHECK_ICON.height() * 0.5),
                        ],
                        relative_offset_adjustment: [0.5, 0.5],
                        size: [
                            AnimatableValue::Value(SHARED_CHECK_ICON.width()),
                            AnimatableValue::Value(SHARED_CHECK_ICON.height()),
                        ],
                        ..Default::default()
                    },
                );

                ctx.composite_tree.add_child(ct_root, checkvis.ct());

                let eh = Rc::new(CheckboxEventHandler {
                    ct_root,
                    check_vis: checkvis,
                    ht_root,
                });
                ctx.ht_manager.set_action_handler(ht_root, &eh);

                &*self.entity.insert(eh)
            }
        };

        ViewRenderElements {
            composite_tree: Some(e.ct_root),
            hit_tree: Some(e.ht_root),
            ..ViewRenderElements::EMPTY
        }
    }

    fn teardown(&mut self, ctx: &mut TeardownContext) {
        let Some(e) = self.entity.take() else {
            // not rendered
            return;
        };

        ctx.composite_tree.free_all(e.ct_root);
        ctx.ht_manager.free_all(e.ht_root);
    }

    fn measure_preferred_content_size(&self, _ctx: &mut MeasureContext) -> Size<LogicalUnit> {
        Size::new_logical(16.0, 16.0)
    }
}

struct CheckboxEventHandler {
    ct_root: CompositeTreeRef,
    ht_root: HitTestTreeRef,
    check_vis: CheckmarkVisual,
}
impl HitTestTreeActionHandler for CheckboxEventHandler {
    fn on_pointer_enter(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerActionArgs,
    ) -> EventContinueControl {
        context
            .composite_tree
            .begin_mod_chain(self.ct_root)
            .border_color(
                CHECKBOX_HOVER_BORDER_LIT_ANIM
                    .clone()
                    .into_value(context.current_sec),
            )
            .apply();

        EventContinueControl::STOP_PROPAGATION
    }

    fn on_pointer_leave(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerActionArgs,
    ) -> EventContinueControl {
        context
            .composite_tree
            .begin_mod_chain(self.ct_root)
            .border_color(
                CHECKBOX_HOVER_BORDER_LIT_ANIM
                    .clone()
                    .flip()
                    .into_value(context.current_sec),
            )
            .apply();

        EventContinueControl::STOP_PROPAGATION
    }

    fn on_click(
        &self,
        _sender: HitTestTreeRef,
        context: &mut InputEventContext,
        _args: &PointerButtonActionArgs,
    ) -> EventContinueControl {
        self.check_vis.set(
            !self.check_vis.current.get(),
            context.composite_tree,
            context.current_sec,
        );

        EventContinueControl::STOP_PROPAGATION
    }
}
