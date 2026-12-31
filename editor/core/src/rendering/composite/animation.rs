use std::sync::Arc;

use shared::{is_beyond_of_range, range_from_len, rate_of_range};

use crate::rendering::composite::CompositeTreeParameterStoreRender;

pub trait Lerp {
    fn lerp(x: f32, a: &Self, b: &Self) -> Self;
}

pub enum Parameter<T, Event> {
    Value(T),
    Animated {
        start_sec: f32,
        end_sec: f32,
        from_value: T,
        to_value: T,
        curve: AnimationCurve,
        event_on_complete: Option<Event>,
    },
}
impl<T: Lerp + Clone, Event> Parameter<T, Event> {
    pub fn evaluate(&self, current_sec: f32) -> T {
        match *self {
            Self::Value(ref x) => x.clone(),
            Self::Animated {
                ref from_value,
                ref to_value,
                start_sec,
                end_sec,
                ref curve,
                ..
            } => T::lerp(
                curve.interpolate((current_sec - start_sec) / (end_sec - start_sec)),
                from_value,
                to_value,
            ),
        }
    }
}

#[derive(Clone)]
pub struct AnimationTemplate<T> {
    pub from_value: T,
    pub to_value: T,
    pub curve: AnimationCurve,
    pub duration: f32,
}
impl<T> AnimationTemplate<T> {
    pub const fn flip(mut self) -> Self {
        core::mem::swap(&mut self.from_value, &mut self.to_value);

        self
    }

    #[inline(always)]
    pub fn into_value<Event>(self, current_sec: f32) -> AnimatableValue<T, Event> {
        AnimatableValue::from_template(self, current_sec)
    }

    #[inline(always)]
    pub fn into_value_with_completion<Event>(
        self,
        current_sec: f32,
        event_on_completion: Event,
    ) -> AnimatableValue<T, Event> {
        AnimatableValue::from_template_with_completion(self, current_sec, event_on_completion)
    }
}

#[derive(Clone)]
pub enum AnimatableValue<T, Event> {
    Value(T),
    Expression(Arc<dyn Fn(&CompositeTreeParameterStoreRender<Event>) -> T + Sync + Send>),
    Animated {
        sec_duration: core::range::Range<f32>,
        from_value: T,
        to_value: T,
        curve: AnimationCurve,
        event_on_complete: Option<Event>,
    },
}
impl<T: core::cmp::PartialEq, Event: PartialEq> core::cmp::PartialEq for AnimatableValue<T, Event> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Value(v1), Self::Value(v2)) => v1.eq(v2),
            (Self::Expression(v1), Self::Expression(v2)) => Arc::ptr_eq(v1, v2),
            (
                Self::Animated {
                    sec_duration: sec_duration1,
                    from_value: from_value1,
                    to_value: to_value1,
                    curve: curve1,
                    event_on_complete: event_on_complete1,
                },
                Self::Animated {
                    sec_duration: sec_duration2,
                    from_value: from_value2,
                    to_value: to_value2,
                    curve: curve2,
                    event_on_complete: event_on_complete2,
                },
            ) => {
                from_value1.eq(from_value2)
                    && to_value1.eq(to_value2)
                    && curve1.eq(curve2)
                    && sec_duration1.eq(sec_duration2)
                    && event_on_complete1.eq(event_on_complete2)
            }
            _ => false,
        }
    }
}
impl<T: core::fmt::Debug, Event> core::fmt::Debug for AnimatableValue<T, Event> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Value(x) => f.debug_tuple("AnimatableFloat::Value").field(x).finish(),
            Self::Expression(_) => f
                .debug_tuple("AnimatableFloat::Expression")
                .field(&"<fn>")
                .finish(),
            Self::Animated {
                sec_duration,
                from_value,
                to_value,
                curve,
                ..
            } => f
                .debug_struct("AnimatableFloat::Animated")
                .field("sec_duration", sec_duration)
                .field("from_value", from_value)
                .field("to_value", to_value)
                .field("curve", curve)
                .field("event_on_complete", &"<event>")
                .finish(),
        }
    }
}
impl<T, Event> AnimatableValue<T, Event> {
    pub fn from_template(template: AnimationTemplate<T>, start_sec: f32) -> Self {
        Self::Animated {
            sec_duration: range_from_len(start_sec, template.duration),
            from_value: template.from_value,
            to_value: template.to_value,
            curve: template.curve,
            event_on_complete: None,
        }
    }

    pub fn from_template_with_completion(
        template: AnimationTemplate<T>,
        start_sec: f32,
        on_complete: Event,
    ) -> Self {
        Self::Animated {
            sec_duration: range_from_len(start_sec, template.duration),
            from_value: template.from_value,
            to_value: template.to_value,
            curve: template.curve,
            event_on_complete: Some(on_complete),
        }
    }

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

    pub(super) fn process_on_complete(&mut self, current_sec: f32, cb: impl FnOnce(Event)) {
        if let &mut Self::Animated {
            ref sec_duration,
            ref mut event_on_complete,
            ..
        } = self
            && is_beyond_of_range(sec_duration, current_sec)
        {
            if let Some(e) = event_on_complete.take() {
                cb(e);
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum AnimationCurve {
    Linear,
    CubicBezier { p1: (f32, f32), p2: (f32, f32) },
}
impl AnimationCurve {
    // predefined curves
    pub const EASE_OUT: Self = Self::CubicBezier {
        p1: (0.0, 0.0),
        p2: (0.5, 1.0),
    };
    pub const EASE_OUT_HARD: Self = Self::CubicBezier {
        p1: (0.0, 0.0),
        p2: (0.0, 1.0),
    };
    pub const EASE_IN: Self = Self::CubicBezier {
        p1: (0.5, 0.0),
        p2: (1.0, 1.0),
    };
    pub const EASE_IN_HARD: Self = Self::CubicBezier {
        p1: (1.0, 0.0),
        p2: (1.0, 1.0),
    };

    #[inline]
    fn interpolate(&self, t: f32) -> f32 {
        match self {
            &AnimationCurve::Linear => t.clamp(0.0, 1.0),
            &AnimationCurve::CubicBezier { p1, p2 } => interpolate_cubic_bezier(t, p1, p2),
        }
    }
}

fn interpolate_cubic_bezier(t: f32, p1: (f32, f32), p2: (f32, f32)) -> f32 {
    // out of range
    if t <= 0.0 {
        return 0.0;
    }
    if t >= 1.0 {
        return 1.0;
    }

    // p01 = mix(vec2(0.0), p1, t) = p1 * t
    // p12 = mix(p1, p2, t) = p1 * (1.0 - t) + p2 * t
    // p23 = mix(p2, vec2(1.0), t) = p2 * (1.0 - t) + vec2(t)
    // p012 = mix(p01, p12, t) = p01 * (1.0 - t) + p12 * t = p1 * t * (1.0 - t) + (p1 * (1.0 -t ) + p2 * t) * t =
    // p1 * t * (1.0 - t) + p1 * t * (1.0 - t) + p2 * t * t = p1 * 2.0 * t * (1.0 - t) + p2 * t * t =
    // p1 * (2.0 * t - 2.0 * t * t) + p2 * t * t
    // p123 = mix(p12, p23, t) = p12 * (1.0 - t) + p23 * t = (p1 * (1.0 - t) + p2 * t) * (1.0 - t) + (p2 * (1.0 - t) + vec2(t)) * t =
    // p1 * (1.0 - t) * (1.0 - t) + p2 * t * (1.0 - t) + p2 * (1.0 - t) * t  + vec2(t * t) =
    // p1 * (1.0 - t) * (1.0 - t) + p2 * 2.0 * t * (1.0 - t) + vec2(t * t) =
    // p1 * (1.0 - t) * (1.0 - t) + p2 * (2.0 * t - 2.0 * t * t) + vec2(t * t)
    // p = mix(p012, p123, t) = p012 * (1.0 - t) + p123 * t =
    // (p1 * (2.0 * t - 2.0 * t * t) + p2 * t * t) * (1.0 - t) + (p1 * (1.0 - t) * (1.0 - t) + p2 * (2.0 * t - 2.0 * t * t) + vec2(t * t)) * t =
    // p1 * (2.0 * t - 2.0 * t * t) * (1.0 - t) + p2 * t * t * (1.0 - t) + p1 * t * (1.0 - t) * (1.0 - t) + p2 * t * (2.0 * t - 2.0 * t * t) + vec2(t * t * t) =
    // p1 * 2.0 * t * (1.0 - t) * (1.0 - t) + p2 * t * t * (1.0 - t) + p1 * t * (1.0 - t) * (1.0 - t) + p2 * 2.0 * t * t * (1.0 - t) + vec2(t * t * t) =
    // p1 * 3.0 * t * (1.0 - t) * (1.0 - t) + p2 * 3.0 * t * t * (1.0 - t) + vec2(t * t * t)
    //
    // (1.0 - t)^2 = 1.0^2 - 2.0 * t + t^2
    //
    // x = (p1.x * 3.0 * t * (1.0 - t) * (1.0 - t) + p2.x * 3.0 * t * t * (1.0 - t) + t * t * t), t = ?
    // x = p1.x * (3.0 * t - 6.0 * t^2 + 3.0 * t^3) + p2.x * (3.0 * t^2 - 3.0 * t^3) + t^3
    // x = (p1.x * 3.0 - p2.x * 3.0 + 1.0) * t^3 + (-p1.x * 6.0 + p2.x * 3.0) * t^2 + p1.x * 3.0 * t
    // 0 = (p1.x * 3.0 - p2.x * 3.0 + 1.0) * t^3 + (-p1.x * 6.0 + p2.x * 3.0) * t^2 + p1.x * 3.0 * t - x

    // x = (p1.x * 3.0 - p2.x * 3.0 + 1.0) * t^3 + (p2.x * 3.0 - p1.x * 6.0) * t^2 + p1.x * 3.0 * t
    // t = ?
    let a = p1.0 * 3.0 - p2.0 * 3.0 + 1.0;
    let b = p2.0 * 3.0 - p1.0 * 6.0;
    let c = p1.0 * 3.0;
    let d = -t;

    let t0 = if a == 0.0 {
        // solve quadratic: (p2.x * 3.0 - p1.x * 6.0) * t^2 + p1.x * 3.0 * t - x = 0
        let dq = c * c - 4.0 * b * d;

        if dq < 0.0 {
            // no value
            return 0.0;
        } else if dq == 0.0 {
            // exactly one
            -c / (2.0 * b)
        } else {
            // select correct value
            let t1 = -c + dq.sqrt() / (2.0 * b);
            let t2 = -c - dq.sqrt() / (2.0 * b);

            if 0.0 <= t2 && t2 <= 1.0 {
                t2
            } else {
                t1.clamp(0.0, 1.0)
            }
        }
    } else {
        // solve cubic: https://peter-shepherd.com/personal_development/mathematics/polynomials/cubicAlgebra.htm
        let a1 = b / a;
        let b1 = c / a;
        let c1 = d / a;
        let p = (3.0 * b1 - a1 * a1) / 3.0;
        let q = (2.0 * a1 * a1 * a1 - 9.0 * a1 * b1 + 27.0 * c1) / 27.0;

        if p == 0.0 {
            if q == 0.0 {
                0.0
            } else {
                let t1 = (-q).cbrt() - a1 / 3.0;
                let t2 = (-q).cbrt() * (-0.5 * 3.0f32.sqrt() / 2.0) - a1 / 3.0;
                let t3 = (-q).cbrt() * (-0.5 - 3.0f32.sqrt() / 2.0) - a1 / 3.0;

                if 0.0 <= t3 && t3 <= 1.0 {
                    t3
                } else if 0.0 <= t2 && t2 <= 1.0 {
                    t2
                } else {
                    t1.clamp(0.0, 1.0)
                }
            }
        } else {
            if q == 0.0 {
                let t1 = -a1 / 3.0;
                let t2 = (-p).sqrt() - a1 / 3.0;
                let t3 = -(-p).sqrt() - a1 / 3.0;

                if 0.0 <= t3 && t3 <= 1.0 {
                    t3
                } else if 0.0 <= t2 && t2 <= 1.0 {
                    t2
                } else {
                    t1.clamp(0.0, 1.0)
                }
            } else {
                let dc = (q * q) / 4.0 + (p * p * p) / 27.0;

                if dc == 0.0 {
                    // two reals
                    let t1 = 2.0 * (-q / 2.0).cbrt() - a1 / 3.0;
                    let t2 = (q / 2.0).cbrt() - a1 / 3.0;

                    if 0.0 <= t2 && t2 <= 1.0 {
                        t2
                    } else {
                        t1.clamp(0.0, 1.0)
                    }
                } else if dc > 0.0 {
                    // one real and two img
                    let u1 = (-(q / 2.0) + dc.sqrt()).cbrt();
                    let v1 = (q / 2.0 + dc.sqrt()).cbrt();

                    let t1 = u1 - v1 - a1 / 3.0;
                    let t2 = -0.5 * (u1 - v1) + (u1 + v1) * 3.0f32.sqrt() / 2.0 - a1 / 3.0;
                    let t3 = -0.5 * (u1 - v1) - (u1 + v1) * 3.0f32.sqrt() / 2.0 - a1 / 3.0;

                    if 0.0 <= t3 && t3 <= 1.0 {
                        t3
                    } else if 0.0 <= t2 && t2 <= 1.0 {
                        t2
                    } else {
                        t1.clamp(0.0, 1.0)
                    }
                } else {
                    // irreducible case
                    let r = (-p / 3.0).powi(3).sqrt();
                    let phi = (-q / (2.0 * r)).acos();

                    let t1 = 2.0 * r.cbrt() * (phi / 3.0).cos() - a1 / 3.0;
                    let t2 =
                        2.0 * r.cbrt() * ((phi + core::f32::consts::TAU) / 3.0).cos() - a1 / 3.0;
                    let t3 = 3.0 * r.cbrt() * ((phi + core::f32::consts::TAU * 2.0) / 3.0).cos()
                        - a1 / 3.0;

                    if 0.0 <= t3 && t3 <= 1.0 {
                        t3
                    } else if 0.0 <= t2 && t2 <= 1.0 {
                        t2
                    } else {
                        t1.clamp(0.0, 1.0)
                    }
                }
            }
        }
    };

    // y = (p1.y * 3.0 - p2.y * 3.0 + 1.0) * t^3 + (p2.y * 3.0 - p1.y * 6.0) * t^2 + p1.y * 3.0 * t
    (p1.1 * 3.0 - p2.1 * 3.0 + 1.0) * t0.powi(3)
        + (p2.1 * 3.0 - p1.1 * 6.0) * t0.powi(2)
        + p1.1 * 3.0 * t0
}
