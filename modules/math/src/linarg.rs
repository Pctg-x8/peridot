//! PeridotExtendedMathematics: Vector/Matrix

use crate::numtraits::{One, Zero};
use crate::Real;
use std::mem::transmute;
use std::ops::*;

/// 2-dimensional vector
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(C)]
pub struct Vector2<T>(pub T, pub T);
/// 3-dimensional vector
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(C)]
pub struct Vector3<T>(pub T, pub T, pub T);
/// 4-dimensional vector
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(C)]
pub struct Vector4<T>(pub T, pub T, pub T, pub T);
/// Arbitrary rotating
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(C)]
pub struct Quaternion<T>(pub T, pub T, pub T, pub T);

/// Type alias for vec2 of f32
pub type Vector2F32 = Vector2<f32>;
/// Type alias for vec3 of f32
pub type Vector3F32 = Vector3<f32>;
/// Type alias for vec4 of f32
pub type Vector4F32 = Vector4<f32>;
/// Type alias for qvec of f32
pub type QuaternionF32 = Quaternion<f32>;

/// 2x2 matrix
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[repr(C)]
pub struct Matrix2<T>(pub [T; 2], pub [T; 2]);
/// 3x3 matrix
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[repr(C)]
pub struct Matrix3<T>(pub [T; 3], pub [T; 3], pub [T; 3]);
/// 4x4 matrix
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[repr(C)]
pub struct Matrix4<T>(pub [T; 4], pub [T; 4], pub [T; 4], pub [T; 4]);
/// 2x3 matrix
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[repr(C)]
pub struct Matrix2x3<T>(pub [T; 3], pub [T; 3]);
/// 3x4 matrix
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[repr(C)]
pub struct Matrix3x4<T>(pub [T; 4], pub [T; 4], pub [T; 4]);

/// Type alias for mat2 of f32
pub type Matrix2F32 = Matrix2<f32>;
/// Type alias for mat3 of f32
pub type Matrix3F32 = Matrix3<f32>;
/// Type alias for mat4 of f32
pub type Matrix4F32 = Matrix4<f32>;
/// Type alias for mat23 of f32
pub type Matrix2x3F32 = Matrix2x3<f32>;
/// Type alias for mat34 of f32
pub type Matrix3x4F32 = Matrix3x4<f32>;

impl<T> Vector2<T> {
    pub const fn x(&self) -> &T {
        &self.0
    }

    pub const fn y(&self) -> &T {
        &self.1
    }
}
impl<T> Vector3<T> {
    pub const fn x(&self) -> &T {
        &self.0
    }

    pub const fn y(&self) -> &T {
        &self.1
    }

    pub const fn z(&self) -> &T {
        &self.2
    }
}
impl<T> Vector4<T> {
    pub const fn x(&self) -> &T {
        &self.0
    }

    pub const fn y(&self) -> &T {
        &self.1
    }

    pub const fn z(&self) -> &T {
        &self.2
    }

    pub const fn w(&self) -> &T {
        &self.3
    }
}

// Identities of Vectors //
impl<T: Zero> Zero for Vector2<T> {
    const ZERO: Self = Vector2(T::ZERO, T::ZERO);
}
impl<T: One> One for Vector2<T> {
    const ONE: Self = Vector2(T::ONE, T::ONE);
}
impl<T: Zero> Zero for Vector3<T> {
    const ZERO: Self = Vector3(T::ZERO, T::ZERO, T::ZERO);
}
impl<T: One> One for Vector3<T> {
    const ONE: Self = Vector3(T::ONE, T::ONE, T::ONE);
}
impl<T: Zero> Zero for Vector4<T> {
    const ZERO: Self = Vector4(T::ZERO, T::ZERO, T::ZERO, T::ZERO);
}
impl<T: One> One for Vector4<T> {
    const ONE: Self = Vector4(T::ONE, T::ONE, T::ONE, T::ONE);
}

// Per-Element Identities of Vectors //
impl<T: Zero + One> Vector2<T> {
    pub fn left() -> Self
    where
        Self: Neg<Output = Self>,
    {
        -Self::right()
    }

    pub fn down() -> Self
    where
        Self: Neg<Output = Self>,
    {
        -Self::up()
    }

    pub const fn right() -> Self {
        Self(T::ONE, T::ZERO)
    }

    pub const fn up() -> Self {
        Self(T::ZERO, T::ONE)
    }
}

impl<T: Zero + One> Vector3<T> {
    pub fn left() -> Self
    where
        Self: Neg<Output = Self>,
    {
        -Self::right()
    }

    pub const fn right() -> Self {
        Self(T::ONE, T::ZERO, T::ZERO)
    }

    pub fn down() -> Self
    where
        Self: Neg<Output = Self>,
    {
        -Self::up()
    }

    pub const fn up() -> Self {
        Self(T::ZERO, T::ONE, T::ZERO)
    }

    pub fn back() -> Self
    where
        Self: Neg<Output = Self>,
    {
        -Self::forward()
    }

    pub const fn forward() -> Self {
        Self(T::ZERO, T::ZERO, T::ONE)
    }
}

// Extending/Shrinking Vector Types //
/// Vector4(x, y, z, w) -> Vector3(x / w, y / w, z / w)
/// panic occured when w == 0
impl<T: Div<T> + Copy> From<Vector4<T>> for Vector3<<T as Div>::Output> {
    fn from(Vector4(x, y, z, w): Vector4<T>) -> Self {
        Vector3(x / w, y / w, z / w)
    }
}

impl<T> Vector2<T> {
    pub fn with_z(self, z: T) -> Vector3<T> {
        Vector3(self.0, self.1, z)
    }
}
impl<T> Vector3<T> {
    pub fn with_w(self, w: T) -> Vector4<T> {
        Vector4(self.0, self.1, self.2, w)
    }
}

// Safe Transmuting as Slice //
impl<T> AsRef<[T; 2]> for Vector2<T> {
    fn as_ref(&self) -> &[T; 2] {
        unsafe { transmute(self) }
    }
}
impl<T> AsRef<[T; 3]> for Vector3<T> {
    fn as_ref(&self) -> &[T; 3] {
        unsafe { transmute(self) }
    }
}
impl<T> AsRef<[T; 4]> for Vector4<T> {
    fn as_ref(&self) -> &[T; 4] {
        unsafe { transmute(self) }
    }
}
impl<T> AsRef<[T; 4]> for Quaternion<T> {
    fn as_ref(&self) -> &[T; 4] {
        unsafe { transmute(self) }
    }
}

// Identities(for Multiplication) //
impl<T: Zero + One> One for Matrix2<T> {
    const ONE: Self = Matrix2([T::ONE, T::ZERO], [T::ZERO, T::ONE]);
}
impl<T: Zero + One> One for Matrix3<T> {
    const ONE: Self = Matrix3(
        [T::ONE, T::ZERO, T::ZERO],
        [T::ZERO, T::ONE, T::ZERO],
        [T::ZERO, T::ZERO, T::ONE],
    );
}
impl<T: Zero + One> One for Matrix4<T> {
    const ONE: Self = Matrix4(
        [T::ONE, T::ZERO, T::ZERO, T::ZERO],
        [T::ZERO, T::ONE, T::ZERO, T::ZERO],
        [T::ZERO, T::ZERO, T::ONE, T::ZERO],
        [T::ZERO, T::ZERO, T::ZERO, T::ONE],
    );
}
impl<T: Zero + One> One for Matrix2x3<T> {
    const ONE: Self = Matrix2x3([T::ONE, T::ZERO, T::ZERO], [T::ZERO, T::ONE, T::ZERO]);
}
impl<T: Zero + One> One for Matrix3x4<T> {
    const ONE: Self = Matrix3x4(
        [T::ONE, T::ZERO, T::ZERO, T::ZERO],
        [T::ZERO, T::ONE, T::ZERO, T::ZERO],
        [T::ZERO, T::ZERO, T::ONE, T::ZERO],
    );
}

// Transpose //
impl<T> Matrix2<T> {
    #[inline(always)]
    pub fn transpose(self) -> Self {
        let Self([x00, x01], [x10, x11]) = self;
        Self([x00, x10], [x01, x11])
    }
}
impl<T> Matrix3<T> {
    #[inline(always)]
    pub fn transpose(self) -> Self {
        let Self([x00, x01, x02], [x10, x11, x12], [x20, x21, x22]) = self;
        Self([x00, x10, x20], [x01, x11, x21], [x02, x12, x22])
    }
}
impl<T> Matrix4<T> {
    #[inline(always)]
    pub fn transpose(self) -> Self {
        let Self(
            [x00, x01, x02, x03],
            [x10, x11, x12, x13],
            [x20, x21, x22, x23],
            [x30, x31, x32, x33],
        ) = self;
        Self(
            [x00, x10, x20, x30],
            [x01, x11, x21, x31],
            [x02, x12, x22, x32],
            [x03, x13, x23, x33],
        )
    }
}

// Extending Matrix Dimensions //
impl<T: Zero + One> From<Matrix2<T>> for Matrix3<T> {
    fn from(Matrix2([a, b], [c, d]): Matrix2<T>) -> Self {
        Matrix3([a, b, T::ZERO], [c, d, T::ZERO], [T::ZERO, T::ZERO, T::ONE])
    }
}
impl<T: Zero + One> From<Matrix3<T>> for Matrix4<T> {
    fn from(Matrix3([a, b, c], [d, e, f], [g, h, i]): Matrix3<T>) -> Self {
        Matrix4(
            [a, b, c, T::ZERO],
            [d, e, f, T::ZERO],
            [g, h, i, T::ZERO],
            [T::ZERO, T::ZERO, T::ZERO, T::ONE],
        )
    }
}

// Matrix and Matrix Multiplication //
impl<T: Copy> Mul for Matrix2<T>
where
    T: Mul<T>,
    <T as Mul>::Output: Add,
{
    type Output = Matrix2<<<T as Mul>::Output as Add>::Output>;
    fn mul(self, other: Matrix2<T>) -> Self::Output {
        let dp =
            |src: &[T; 2], colindex: usize| src[0] * other.0[colindex] + src[1] * other.1[colindex];

        Matrix2(
            [dp(&self.0, 0), dp(&self.0, 1)],
            [dp(&self.1, 0), dp(&self.1, 1)],
        )
    }
}
impl<T: Copy> Mul for Matrix3<T>
where
    T: Mul<T>,
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Matrix3<<T as Mul>::Output>;

    fn mul(self, other: Matrix3<T>) -> Self::Output {
        let dp = |src: &[T; 3], colindex: usize| {
            src[0] * other.0[colindex] + src[1] * other.1[colindex] + src[2] * other.2[colindex]
        };

        Matrix3(
            [dp(&self.0, 0), dp(&self.0, 1), dp(&self.0, 2)],
            [dp(&self.1, 0), dp(&self.1, 1), dp(&self.1, 2)],
            [dp(&self.2, 0), dp(&self.2, 1), dp(&self.2, 2)],
        )
    }
}
impl<T: Copy> Mul for Matrix4<T>
where
    T: Mul<T>,
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Matrix4<<T as Mul>::Output>;

    fn mul(self, other: Matrix4<T>) -> Self::Output {
        let dp = |src: &[T; 4], colindex: usize| {
            src[0] * other.0[colindex]
                + src[1] * other.1[colindex]
                + src[2] * other.2[colindex]
                + src[3] * other.3[colindex]
        };

        Matrix4(
            [
                dp(&self.0, 0),
                dp(&self.0, 1),
                dp(&self.0, 2),
                dp(&self.0, 3),
            ],
            [
                dp(&self.1, 0),
                dp(&self.1, 1),
                dp(&self.1, 2),
                dp(&self.1, 3),
            ],
            [
                dp(&self.2, 0),
                dp(&self.2, 1),
                dp(&self.2, 2),
                dp(&self.2, 3),
            ],
            [
                dp(&self.3, 0),
                dp(&self.3, 1),
                dp(&self.3, 2),
                dp(&self.3, 3),
            ],
        )
    }
}

fn det2<T>(v: &[[T; 2]; 2]) -> T
where
    T: Copy + Mul<T, Output = T> + Sub<T, Output = T>,
{
    v[0][0] * v[1][1] - v[0][1] * v[1][0]
}

fn det3<T>(v: &[[T; 3]; 3]) -> T
where
    T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
{
    v[0][0] * det2(&[[v[1][1], v[1][2]], [v[2][1], v[2][2]]])
        - v[0][1] * det2(&[[v[1][0], v[1][2]], [v[2][0], v[2][2]]])
        + v[0][2] * det2(&[[v[1][0], v[1][1]], [v[2][0], v[2][1]]])
}

fn det4<T>(v: &[[T; 4]; 4]) -> T
where
    T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
{
    v[0][0]
        * det3(&[
            [v[1][1], v[1][2], v[1][3]],
            [v[2][1], v[2][2], v[2][3]],
            [v[3][1], v[3][2], v[3][3]],
        ])
        - v[0][1]
            * det3(&[
                [v[1][0], v[1][2], v[1][3]],
                [v[2][0], v[2][2], v[2][3]],
                [v[3][0], v[3][2], v[3][3]],
            ])
        + v[0][2]
            * det3(&[
                [v[1][0], v[1][1], v[1][3]],
                [v[2][0], v[2][1], v[2][3]],
                [v[3][0], v[3][1], v[3][3]],
            ])
        - v[0][3]
            * det3(&[
                [v[1][0], v[1][1], v[1][2]],
                [v[2][0], v[2][1], v[2][2]],
                [v[3][0], v[3][1], v[3][2]],
            ])
}

// Determinant / Inversion //
impl<T> Matrix2<T> {
    #[inline(always)]
    pub fn determinant(&self) -> T
    where
        T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
    {
        det2(&[self.0, self.1])
    }
}
impl<T> Matrix3<T> {
    #[inline(always)]
    pub fn determinant(&self) -> T
    where
        T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
    {
        det3(&[self.0, self.1, self.2])
    }
}
impl<T> Matrix4<T> {
    #[inline(always)]
    pub fn determinant(&self) -> T
    where
        T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
    {
        det4(&[self.0, self.1, self.2, self.3])
    }

    /// Minor matrix: https://www.cuemath.com/algebra/adjoint-of-a-matrix/
    pub fn minor(&self) -> Self
    where
        T: Copy + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T>,
    {
        let m00 = det3(&[
            [self.1[1], self.1[2], self.1[3]],
            [self.2[1], self.2[2], self.2[3]],
            [self.3[1], self.3[2], self.3[3]],
        ]);
        let m01 = det3(&[
            [self.1[0], self.1[2], self.1[3]],
            [self.2[0], self.2[2], self.2[3]],
            [self.3[0], self.3[2], self.3[3]],
        ]);
        let m02 = det3(&[
            [self.1[0], self.1[1], self.1[3]],
            [self.2[0], self.2[1], self.2[3]],
            [self.3[0], self.3[1], self.3[3]],
        ]);
        let m03 = det3(&[
            [self.1[0], self.1[1], self.1[2]],
            [self.2[0], self.2[1], self.2[2]],
            [self.3[0], self.3[1], self.3[2]],
        ]);
        let m10 = det3(&[
            [self.0[1], self.0[2], self.0[3]],
            [self.2[1], self.2[2], self.2[3]],
            [self.3[1], self.3[2], self.3[3]],
        ]);
        let m11 = det3(&[
            [self.0[0], self.0[2], self.0[3]],
            [self.2[0], self.2[2], self.2[3]],
            [self.3[0], self.3[2], self.3[3]],
        ]);
        let m12 = det3(&[
            [self.0[0], self.0[1], self.0[3]],
            [self.2[0], self.2[1], self.2[3]],
            [self.3[0], self.3[1], self.3[3]],
        ]);
        let m13 = det3(&[
            [self.0[0], self.0[1], self.0[2]],
            [self.2[0], self.2[1], self.2[2]],
            [self.3[0], self.3[1], self.3[2]],
        ]);
        let m20 = det3(&[
            [self.0[1], self.0[2], self.0[3]],
            [self.1[1], self.1[2], self.1[3]],
            [self.3[1], self.3[2], self.3[3]],
        ]);
        let m21 = det3(&[
            [self.0[0], self.0[2], self.0[3]],
            [self.1[0], self.1[2], self.1[3]],
            [self.3[0], self.3[2], self.3[3]],
        ]);
        let m22 = det3(&[
            [self.0[0], self.0[1], self.0[3]],
            [self.1[0], self.1[1], self.1[3]],
            [self.3[0], self.3[1], self.3[3]],
        ]);
        let m23 = det3(&[
            [self.0[0], self.0[1], self.0[2]],
            [self.1[0], self.1[1], self.1[2]],
            [self.3[0], self.3[1], self.3[2]],
        ]);
        let m30 = det3(&[
            [self.0[1], self.0[2], self.0[3]],
            [self.1[1], self.1[2], self.1[3]],
            [self.2[1], self.2[2], self.2[3]],
        ]);
        let m31 = det3(&[
            [self.0[0], self.0[2], self.0[3]],
            [self.1[0], self.1[2], self.1[3]],
            [self.2[0], self.2[2], self.2[3]],
        ]);
        let m32 = det3(&[
            [self.0[0], self.0[1], self.0[3]],
            [self.1[0], self.1[1], self.1[3]],
            [self.2[0], self.2[1], self.2[3]],
        ]);
        let m33 = det3(&[
            [self.0[0], self.0[1], self.0[2]],
            [self.1[0], self.1[1], self.1[2]],
            [self.2[0], self.2[1], self.2[2]],
        ]);

        Self(
            [m00, m01, m02, m03],
            [m10, m11, m12, m13],
            [m20, m21, m22, m23],
            [m30, m31, m32, m33],
        )
    }

    pub fn inverse(&self) -> Option<Self>
    where
        T: Copy
            + Mul<T, Output = T>
            + Sub<T, Output = T>
            + Add<T, Output = T>
            + Div<T, Output = T>
            + Neg<Output = T>
            + PartialEq<T>
            + Zero,
    {
        let det = self.determinant();
        if det == T::ZERO {
            // not invertable
            return None;
        }

        let minor = self.minor();
        let cofactor = Self(
            [minor.0[0], -minor.0[1], minor.0[2], -minor.0[3]],
            [-minor.1[0], minor.1[1], -minor.1[2], minor.1[3]],
            [minor.2[0], -minor.2[1], minor.2[2], -minor.2[3]],
            [-minor.3[0], minor.3[1], -minor.3[2], minor.3[3]],
        );
        let adjugate = cofactor.transpose();
        Some(Self(
            [
                adjugate.0[0] / det,
                adjugate.0[1] / det,
                adjugate.0[2] / det,
                adjugate.0[3] / det,
            ],
            [
                adjugate.1[0] / det,
                adjugate.1[1] / det,
                adjugate.1[2] / det,
                adjugate.1[3] / det,
            ],
            [
                adjugate.2[0] / det,
                adjugate.2[1] / det,
                adjugate.2[2] / det,
                adjugate.2[3] / det,
            ],
            [
                adjugate.3[0] / det,
                adjugate.3[1] / det,
                adjugate.3[2] / det,
                adjugate.3[3] / det,
            ],
        ))
    }
}

// Scaling, Rotating //
impl<T> Matrix2<T> {
    pub fn scale(Vector2(x, y): Vector2<T>) -> Self
    where
        T: Zero,
    {
        Matrix2([x, T::ZERO], [T::ZERO, y])
    }

    pub fn rotate(rad: T) -> Self
    where
        T: Real + Copy + Neg<Output = T>,
    {
        let (s, c) = rad.sin_cos();
        Matrix2([c, -s], [s, c])
    }
}

// Scaling/Translating //
impl<T> Matrix3<T> {
    #[inline(always)]
    pub fn scale(Vector3(x, y, z): Vector3<T>) -> Self
    where
        T: Zero,
    {
        Matrix3(
            [x, T::ZERO, T::ZERO],
            [T::ZERO, y, T::ZERO],
            [T::ZERO, T::ZERO, z],
        )
    }

    #[inline(always)]
    pub fn translation(Vector2(x, y): Vector2<T>) -> Self
    where
        T: One + Zero,
    {
        Matrix3(
            [T::ONE, T::ZERO, x],
            [T::ZERO, T::ONE, y],
            [T::ZERO, T::ZERO, T::ONE],
        )
    }
}
impl<T> Matrix4<T> {
    #[inline(always)]
    pub fn scale(Vector4(x, y, z, w): Vector4<T>) -> Self
    where
        T: Zero,
    {
        Matrix4(
            [x, T::ZERO, T::ZERO, T::ZERO],
            [T::ZERO, y, T::ZERO, T::ZERO],
            [T::ZERO, T::ZERO, z, T::ZERO],
            [T::ZERO, T::ZERO, T::ZERO, w],
        )
    }

    #[inline(always)]
    pub fn translation(Vector3(x, y, z): Vector3<T>) -> Self
    where
        T: One + Zero,
    {
        Matrix4(
            [T::ONE, T::ZERO, T::ZERO, x],
            [T::ZERO, T::ONE, T::ZERO, y],
            [T::ZERO, T::ZERO, T::ONE, z],
            [T::ZERO, T::ZERO, T::ZERO, T::ONE],
        )
    }
}

// TRS(Translate-Rotate-Scale) constructor //
impl<T> Matrix4<T> {
    pub fn trs(translate: Vector3<T>, rotate: Quaternion<T>, scale: Vector3<T>) -> Self
    where
        T: One + Zero + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T> + Copy,
    {
        Matrix4::translation(translate)
            * Matrix4::from(rotate)
            * Matrix4::scale(scale.with_w(T::ONE))
    }
}

fn dotproduct2<T: Mul + Copy>(a: &[T; 2], b: &[T; 2]) -> <T as Mul>::Output
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    a[0] * b[0] + a[1] * b[1]
}
fn dotproduct3<T: Mul + Copy>(a: &[T; 3], b: &[T; 3]) -> <T as Mul>::Output
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}
fn dotproduct4<T: Mul + Copy>(a: &[T; 4], b: &[T; 4]) -> <T as Mul>::Output
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2] + a[3] * b[3]
}

// Point Translation by Multiplication //
impl<T: Mul + Copy> Mul<Vector2<T>> for Matrix2<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Vector2<<T as Mul>::Output>;
    fn mul(self, v: Vector2<T>) -> Self::Output {
        Vector2(
            dotproduct2(v.as_ref(), &self.0),
            dotproduct2(v.as_ref(), &self.1),
        )
    }
}
impl<T: Mul + Copy> Mul<Vector3<T>> for Matrix3<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Vector3<<T as Mul>::Output>;
    fn mul(self, v: Vector3<T>) -> Self::Output {
        Vector3(
            dotproduct3(v.as_ref(), &self.0),
            dotproduct3(v.as_ref(), &self.1),
            dotproduct3(v.as_ref(), &self.2),
        )
    }
}
impl<T: Mul + Copy> Mul<Vector4<T>> for Matrix4<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Vector4<<T as Mul>::Output>;
    fn mul(self, v: Vector4<T>) -> Self::Output {
        Vector4(
            dotproduct4(v.as_ref(), &self.0),
            dotproduct4(v.as_ref(), &self.1),
            dotproduct4(v.as_ref(), &self.2),
            dotproduct4(v.as_ref(), &self.3),
        )
    }
}
impl<T: Mul + One + Copy> Mul<Vector2<T>> for Matrix2x3<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Vector2<<T as Mul>::Output>;
    fn mul(self, v: Vector2<T>) -> Self::Output {
        let v3 = v.with_z(T::ONE);
        Vector2(
            dotproduct3(v3.as_ref(), &self.0),
            dotproduct3(v3.as_ref(), &self.1),
        )
    }
}
impl<T: Mul + One + Copy> Mul<Vector3<T>> for Matrix3x4<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = Vector3<<T as Mul>::Output>;
    fn mul(self, v: Vector3<T>) -> Self::Output {
        let v4 = v.with_w(T::ONE);
        Vector3(
            dotproduct4(v4.as_ref(), &self.0),
            dotproduct4(v4.as_ref(), &self.1),
            dotproduct4(v4.as_ref(), &self.2),
        )
    }
}
// shortcuts //
impl<T: Mul + One + Copy> Mul<Vector2<T>> for Matrix3<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = <Matrix3<T> as Mul<Vector3<T>>>::Output;
    fn mul(self, v: Vector2<T>) -> Self::Output {
        self * v.with_z(T::ONE)
    }
}
impl<T: Mul + One + Copy> Mul<Vector2<T>> for Matrix4<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = <Matrix4<T> as Mul<Vector4<T>>>::Output;
    fn mul(self, v: Vector2<T>) -> Self::Output {
        self * v.with_z(T::ONE)
    }
}
impl<T: Mul + One + Copy> Mul<Vector3<T>> for Matrix4<T>
where
    <T as Mul>::Output: Add<Output = <T as Mul>::Output>,
{
    type Output = <Matrix4<T> as Mul<Vector4<T>>>::Output;
    fn mul(self, v: Vector3<T>) -> Self::Output {
        self * v.with_w(T::ONE)
    }
}

// Length Function and Normalization //
impl<T> Vector2<T>
where
    T: Real + Copy,
{
    #[inline]
    pub fn len(&self) -> T {
        self.len2().sqrt()
    }

    #[inline]
    pub fn normalize(&self) -> Self {
        let l0 = self.len();
        Vector2(self.0 / l0, self.1 / l0)
    }
}
impl<T> Vector3<T>
where
    T: Real + Copy,
{
    #[inline]
    pub fn len(&self) -> T {
        self.len2().sqrt()
    }

    #[inline]
    pub fn normalize(&self) -> Self {
        let l0 = self.len();
        Vector3(self.0 / l0, self.1 / l0, self.2 / l0)
    }
}
impl<T> Vector4<T>
where
    T: Real + Copy,
{
    #[inline]
    pub fn len(&self) -> T {
        self.len2().sqrt()
    }

    #[inline]
    pub fn normalize(&self) -> Self {
        let l0 = self.len();
        Vector4(self.0 / l0, self.1 / l0, self.2 / l0, self.3 / l0)
    }
}

// Aspect Rate
impl<T> Vector2<T>
where
    T: Copy + Div<T, Output = T> + PartialEq + Zero,
{
    #[inline(always)]
    pub fn aspect_wh(&self) -> T {
        if self.1 == T::ZERO {
            T::ZERO
        } else {
            self.0 / self.1
        }
    }

    #[inline(always)]
    pub fn aspect_hw(&self) -> T {
        if self.0 == T::ZERO {
            T::ZERO
        } else {
            self.1 / self.0
        }
    }
}

/// identity
impl<T: One + Zero> One for Quaternion<T> {
    const ONE: Self = Quaternion(T::ZERO, T::ZERO, T::ZERO, T::ONE);
}

impl<T> Quaternion<T> {
    /// Creates new quaternion from rotation axis and angle in radian.
    pub fn new(rad: T, axis: Vector3<T>) -> Self
    where
        T: Div<T, Output = T> + Real + One + Copy + Add<T, Output = T> + Mul<T, Output = T>,
    {
        let (s, c) = (rad / (T::ONE + T::ONE)).sin_cos();
        let axis = axis.normalize();

        Self(axis.0 * s, axis.1 * s, axis.2 * s, c)
    }

    /// Creates a new quaternion from Euler angles in ZYX order.
    pub fn from_euler_zyx(euler: Vector3<T>) -> Self
    where
        T: Copy + Real + One,
    {
        /* applies euler rotation in ZYX order...
         * qz = Self(0.0, 0.0, (euler.2 / 2.0).sin(), (euler.2 / 2.0).cos())
         * qy = Self(0.0, (euler.1 / 2.0).sin(), 0.0, (euler.1 / 2.0).cos())
         * qx = Self((euler.0 / 2.0).sin(), 0.0, 0.0, (euler.0 / 2.0).cos())
         * qzy = qz * qy
         *   = Self(
         *       qz.3 * qy.0 + qz.0 * qy.3 + qz.1 * qy.2 - qz.2 * qy.1,
         *       qz.3 * qy.1 - qz.0 * qy.2 + qz.1 * qy.3 + qz.2 * qy.0,
         *       qz.3 * qy.2 + qz.0 * qy.1 - qz.1 * qy.0 + qz.2 * qy.3,
         *       qz.3 * qy.3 - qz.0 * qy.0 - qz.1 * qy.1 - qz.2 * qy.2,
         *     )
         *   = Self(
         *       -qz.2 * qy.1,
         *       qz.3 * qy.1,
         *       qz.2 * qy.3,
         *       qz.3 * qy.3,
         *     )
         *   = Self(
         *       -(euler.2 / 2.0).sin() * (euler.1 / 2.0).sin(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).sin(),
         *       (euler.2 / 2.0).sin() * (euler.1 / 2.0).cos(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).cos()
         *     )
         * q = qzy * qx
         *   = Self(
         *       qyz.3 * qx.0 + qzy.0 * qx.3 + qzy.1 * qx.2 - qzy.2 * qx.1,
         *       qyz.3 * qx.1 - qzy.0 * qx.2 + qzy.1 * qx.3 + qzy.2 * qx.0,
         *       qyz.3 * qx.2 + qzy.0 * qx.1 - qzy.1 * qx.0 + qzy.2 * qx.3,
         *       qyz.3 * qx.3 - qzy.0 * qx.0 - qzy.1 * qx.1 - qzy.2 * qx.2,
         *     )
         *   = Self(
         *       qyz.3 * qx.0 + qzy.0 * qx.3,
         *       qzy.1 * qx.3 + qzy.2 * qx.0,
         *       -qzy.1 * qx.0 + qzy.2 * qx.3,
         *       qyz.3 * qx.3 - qzy.0 * qx.0,
         *     )
         *   = Self(
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).sin() - (euler.2 / 2.0).sin() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).cos(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).cos() + (euler.2 / 2.0).sin() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).sin(),
         *       -(euler.2 / 2.0).cos() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).sin() + (euler.2 / 2.0).sin() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).cos(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).cos() + (euler.2 / 2.0).sin() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).sin(),
         *     )
         *   = Self(
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).sin() - (euler.2 / 2.0).sin() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).cos(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).cos() + (euler.2 / 2.0).sin() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).sin(),
         *       (euler.2 / 2.0).sin() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).cos() - (euler.2 / 2.0).cos() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).sin(),
         *       (euler.2 / 2.0).cos() * (euler.1 / 2.0).cos() * (euler.0 / 2.0).cos() + (euler.2 / 2.0).sin() * (euler.1 / 2.0).sin() * (euler.0 / 2.0).sin(),
         *     )
         */

        let (sz, cz) = (euler.2 / (T::ONE + T::ONE)).sin_cos();
        let (sy, cy) = (euler.1 / (T::ONE + T::ONE)).sin_cos();
        let (sx, cx) = (euler.0 / (T::ONE + T::ONE)).sin_cos();

        Self(
            cz * cy * sx - sz * sy * cx,
            cz * sy * cx + sz * cy * sx,
            sz * cy * cx - cz * sy * sx,
            cz * cy * cx + sz * sy * sx,
        )
    }

    /// Calculates the lerp-ed quaternion between 2 quaternions by `t`.
    pub fn lerp(&self, other: &Self, t: T) -> Self
    where
        T: Real
            + Copy
            + Mul<T, Output = T>
            + Add<T, Output = T>
            + Div<T, Output = T>
            + Sub<T, Output = T>
            + One,
    {
        let omg = self.angle(other);
        let (fa, fb) = (
            (omg * (T::ONE - t)).sin() / omg.sin(),
            (omg * t).sin() / omg.sin(),
        );

        Self(
            fa * self.0 + fb * other.0,
            fa * self.1 + fb * other.1,
            fa * self.2 + fb * other.2,
            fa * self.3 + fb * other.3,
        )
    }

    /// Calculates a difference of angle between 2 quaternions
    #[inline(always)]
    pub fn angle(&self, other: &Self) -> T
    where
        T: Real + Copy + Mul<T, Output = T> + Add<T, Output = T>,
    {
        dotproduct4(self.as_ref(), other.as_ref()).acos()
    }

    /// Calculates a normalized quaternion
    #[inline(always)]
    pub fn normalize(self) -> Self
    where
        T: Copy + Div<T, Output = T> + Mul<T, Output = T> + Add<T, Output = T> + Real,
    {
        let d = (self.0 * self.0 + self.1 * self.1 + self.2 * self.2 + self.3 * self.3).sqrt();

        Self(self.0 / d, self.1 / d, self.2 / d, self.3 / d)
    }
}

impl<T> Mul for Quaternion<T>
where
    T: Mul<T, Output = T> + Add<T, Output = T> + Sub<T, Output = T> + Copy,
{
    type Output = Quaternion<T>;

    fn mul(self, Quaternion(x2, y2, z2, w2): Quaternion<T>) -> Self::Output {
        let Quaternion(x1, y1, z1, w1) = self;

        let x0 = w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2;
        let y0 = w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2;
        let z0 = w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2;
        let w0 = w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2;

        Quaternion(x0, y0, z0, w0)
    }
}
impl<T> MulAssign for Quaternion<T>
where
    T: Mul<T, Output = T> + Add<T, Output = T> + Sub<T, Output = T> + Copy,
{
    fn mul_assign(&mut self, rhs: Self) {
        let Quaternion(x1, y1, z1, w1) = *self;
        let Quaternion(x2, y2, z2, w2) = rhs;

        self.0 = w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2;
        self.1 = w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2;
        self.2 = w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2;
        self.3 = w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2;
    }
}

// q * neg q = id
impl<T: Neg<Output = T>> Neg for Quaternion<T> {
    type Output = Quaternion<T>;
    fn neg(self) -> Self {
        Quaternion(-self.0, -self.1, -self.2, self.3)
    }
}

impl<T> From<Quaternion<T>> for Matrix3<T>
where
    T: One + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T> + Copy,
{
    fn from(Quaternion(x, y, z, w): Quaternion<T>) -> Self {
        let two = T::ONE + T::ONE;
        let m11 = T::ONE - two * y * y - two * z * z;
        let m22 = T::ONE - two * x * x - two * z * z;
        let m33 = T::ONE - two * x * x - two * y * y;
        let m12 = two * (x * y + w * z);
        let m13 = two * (x * z - w * y);
        let m21 = two * (x * y - w * z);
        let m23 = two * (y * z + w * x);
        let m31 = two * (x * z + w * y);
        let m32 = two * (y * z - w * x);

        Matrix3([m11, m12, m13], [m21, m22, m23], [m31, m32, m33])
    }
}
impl<T> From<Quaternion<T>> for Matrix4<T>
where
    T: One + Zero + Mul<T, Output = T> + Sub<T, Output = T> + Add<T, Output = T> + Copy,
{
    fn from(Quaternion(x, y, z, w): Quaternion<T>) -> Self {
        let two = T::ONE + T::ONE;
        let m11 = T::ONE - two * y * y - two * z * z;
        let m22 = T::ONE - two * x * x - two * z * z;
        let m33 = T::ONE - two * x * x - two * y * y;
        let m12 = two * (x * y + w * z);
        let m13 = two * (x * z - w * y);
        let m21 = two * (x * y - w * z);
        let m23 = two * (y * z + w * x);
        let m31 = two * (x * z + w * y);
        let m32 = two * (y * z - w * x);

        Matrix4(
            [m11, m12, m13, T::ZERO],
            [m21, m22, m23, T::ZERO],
            [m31, m32, m33, T::ZERO],
            [T::ZERO, T::ZERO, T::ZERO, T::ONE],
        )
    }
}

// Per-element Operations //
macro_rules! VariadicElementOps
{
    (for $e: ident ($($n: tt),*)) =>
    {
        impl<T: Add> Add for $e<T>
        {
            type Output = $e<<T as Add>::Output>;
            fn add(self, other: Self) -> Self::Output { $e($(self.$n + other.$n),*) }
        }
        impl<T: AddAssign> AddAssign for $e<T>
        {
            fn add_assign(&mut self, other: Self) { $(self.$n += other.$n);* }
        }

        impl<T: Sub> Sub for $e<T>
        {
            type Output = $e<<T as Sub>::Output>;
            fn sub(self, other: Self) -> Self::Output { $e($(self.$n - other.$n),*) }
        }
        impl<T: SubAssign> SubAssign for $e<T>
        {
            fn sub_assign(&mut self, other: Self) { $(self.$n -= other.$n);* }
        }

        impl<T: Mul + Copy> Mul<T> for $e<T>
        {
            type Output = $e<<T as Mul>::Output>;
            fn mul(self, other: T) -> Self::Output { $e($(self.$n * other),*) }
        }
        impl<T: MulAssign + Copy> MulAssign<T> for $e<T>
        {
            fn mul_assign(&mut self, other: T) { $(self.$n *= other);* }
        }

        impl<T: Neg> Neg for $e<T>
        {
            type Output = $e<<T as Neg>::Output>;
            fn neg(self) -> Self::Output { $e($(-self.$n),*) }
        }

        impl<T: Mul<Output = T> + Add<Output = T> + Copy> $e<T>
        {
            /// Calculates an inner product between 2 vectors
            pub fn dot(self, other: Self) -> T
            {
                CTSummation!($(self.$n * other.$n),*)
            }
        }
        impl<T: Mul<Output = T> + Add<Output = T> + Copy> $e<T>
        {
            /// Calculates a squared length of a vector
            pub fn len2(self) -> T
            {
                CTSummation!($(self.$n * self.$n),*)
            }
        }

        impl<T> $e<T> {
            /// Calculates minimum value of each element
            pub fn min(self, other: Self) -> Self where T: crate::numtraits::Min<Output = T> {
                $e($(self.$n.min(other.$n)),*)
            }
            /// Calculates maximum value of each element
            pub fn max(self, other: Self) -> Self where T: crate::numtraits::Max<Output = T> {
                $e($(self.$n.max(other.$n)),*)
            }
        }
    }
}
macro_rules! CTSummation
{
    ($e: expr, $($e2: expr),+) => { $e $(.add($e2))* }
}
VariadicElementOps!(for Vector2 (0, 1));
VariadicElementOps!(for Vector3 (0, 1, 2));
VariadicElementOps!(for Vector4 (0, 1, 2, 3));

impl<T> Vector2<T>
where
    T: Mul<Output = T> + Sub<Output = T> + Copy,
{
    /// Cross product between 2d vectors
    pub fn cross(&self, other: &Self) -> T {
        self.0 * other.1 - self.1 * other.0
    }
}
impl<T> Vector3<T>
where
    T: Mul<T, Output = T> + Sub<T, Output = T> + Copy,
{
    /// Cross product between 3d vectors
    pub fn cross(&self, other: &Self) -> Self {
        let x = self.1 * other.2 - self.2 * other.1;
        let y = self.2 * other.0 - self.0 * other.2;
        let z = self.0 * other.1 - self.1 * other.0;

        Vector3(x, y, z)
    }
}

// Vector common ops //
impl<T> Vector3<T> {
    /// Sets rotation of the camera to look at a point
    pub fn look_at(&self, target: Self, upvec: Option<Self>) -> Quaternion<T>
    where
        T: One + Zero + Real + Copy + Neg<Output = T>,
    {
        match upvec {
            None => {
                // upfree rotation
                let eyedir = (target - *self).normalize();
                let basedir = Vector3::forward();

                let axis = basedir.cross(&eyedir);
                if axis.len2() == T::ZERO {
                    // same direction as basedir
                    return Quaternion::ONE;
                }
                let angle = basedir.dot(eyedir).acos();
                Quaternion::new(-angle, axis.normalize())
            }
            Some(up) => {
                // upfixed rotation(traditional)
                let forward = (target - *self).normalize();
                let right = up.cross(&forward);
                let up = forward.cross(&right);
                let m = Matrix3(
                    [right.0, right.1, right.2],
                    [up.0, up.1, up.2],
                    [forward.0, forward.1, forward.2],
                );

                // mat -> quat: https://www.euclideanspace.com/maths/geometry/rotations/conversions/matrixToQuaternion/
                let trace = m.0[0] + m.1[1] + m.2[2];
                let v2 = T::ONE + T::ONE;
                let v4 = T::ONE + T::ONE + T::ONE + T::ONE;
                if trace > T::ZERO {
                    let s = (trace + T::ONE).sqrt() * v2;
                    Quaternion(
                        (m.2[1] - m.1[2]) / s,
                        (m.0[2] - m.2[0]) / s,
                        (m.1[0] - m.0[1]) / s,
                        s / v4,
                    )
                } else if m.0[0] > m.1[1] && m.0[0] > m.2[2] {
                    let s = (T::ONE + m.0[0] - m.1[1] - m.2[2]).sqrt() * v2;
                    Quaternion(
                        s / v4,
                        (m.0[1] + m.1[0]) / s,
                        (m.0[2] + m.2[0]) / s,
                        (m.2[1] - m.1[2]) / s,
                    )
                } else if m.1[1] > m.2[2] {
                    let s = (T::ONE + m.1[1] - m.0[0] - m.2[2]).sqrt() * v2;
                    Quaternion(
                        (m.0[1] + m.1[0]) / s,
                        s / v4,
                        (m.1[2] + m.2[1]) / s,
                        (m.0[2] - m.2[0]) / s,
                    )
                } else {
                    let s = (T::ONE + m.2[2] - m.0[0] - m.1[1]).sqrt() * v2;
                    Quaternion(
                        (m.0[2] + m.2[0]) / s,
                        (m.1[2] + m.2[1]) / s,
                        s / v4,
                        (m.1[0] - m.0[1]) / s,
                    )
                }
            }
        }
    }
}

// External Interops //
#[cfg(feature = "bedrock-interop")]
mod bedrock_interop;
#[cfg(feature = "euclid-interop")]
mod euclid_interop;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn vector_dimension_transform() {
        assert_eq!(Vector2(2, 3).with_z(1), Vector3(2, 3, 1));
        assert_eq!(
            Vector3(2.5, 3.0, 4.1).with_w(1.0),
            Vector4(2.5, 3.0, 4.1, 1.0)
        );
        assert_eq!(Vector3::from(Vector4(4, 6, 8, 2)), Vector3(2, 3, 4));
    }
    #[test]
    fn matrix_multiplication_identity() {
        assert_eq!(Matrix3::ONE * Vector3(1, 2, 3), Vector3(1, 2, 3));
        assert_eq!(
            Matrix2::ONE * Matrix2::scale(Vector2(2, 3)),
            Matrix2::scale(Vector2(2, 3))
        );
        assert_eq!(
            Matrix3::ONE * Matrix3::scale(Vector3(2, 3, 4)),
            Matrix3::scale(Vector3(2, 3, 4))
        );
        assert_eq!(
            Matrix4::ONE * Matrix4::scale(Vector4(2, 3, 4, 5)),
            Matrix4::scale(Vector4(2, 3, 4, 5))
        );
    }
    #[test]
    fn matrix_transforming() {
        assert_eq!(
            Matrix3([1, 0, 2], [0, 1, 3], [0, 0, 1]) * Vector2(0, 0),
            Vector3(2, 3, 1)
        );
        assert_eq!(
            Matrix4([1, 0, 0, 2], [0, 1, 0, 3], [0, 0, 1, 4], [0, 0, 0, 1]) * Vector3(1, 2, 3),
            Vector4(3, 5, 7, 1)
        );
        assert_eq!(Matrix2::scale(Vector2(2, 3)) * Vector2(1, 1), Vector2(2, 3));
    }
    #[test]
    fn matrix_extension() {
        assert_eq!(
            Matrix3::from(Matrix2([0, 1], [1, 0])),
            Matrix3([0, 1, 0], [1, 0, 0], [0, 0, 1])
        );
        assert_eq!(
            Matrix4::from(Matrix3::from(Matrix2([0, 1], [2, 3]))),
            Matrix4([0, 1, 0, 0], [2, 3, 0, 0], [0, 0, 1, 0], [0, 0, 0, 1])
        );
    }
    #[test]
    #[allow(clippy::no_effect)]
    fn vector_ops() {
        assert_eq!(Vector3(0, 1, 2) + Vector3(3, 4, 5), Vector3(3, 5, 7));
        assert_eq!(Vector3(6, 7, 8) - Vector3(3, 4, 5), Vector3(3, 3, 3));
        assert_eq!(Vector3(0, 2, 4) * 3, Vector3(0, 6, 12));
        assert_eq!(-Vector3(1, 2, -1), Vector3(-1, -2, 1));
        assert_eq!(
            Vector3(2, 3, 4).dot(Vector3(5, 6, 7)),
            2 * 5 + 3 * 6 + 4 * 7
        );
        assert_eq!(Vector2(0, 1).dot(Vector2(1, 0)), 0);
        #[allow(clippy::identity_op)]
        {
            assert_eq!(Vector3(1, 2, 3).len2(), 1 * 1 + 2 * 2 + 3 * 3);
        }
        assert_eq!(Vector2(10, 3).cross(&Vector2(4, 30)), 10 * 30 - 3 * 4);
        assert_eq!(
            Vector3(2, 3, 4).cross(&Vector3(6, 7, 8)),
            Vector3(3 * 8 - 4 * 7, 4 * 6 - 2 * 8, 2 * 7 - 6 * 3)
        );
    }
    #[test]
    fn inv_quaternion() {
        let q = Quaternion(0.0f32, 1.0, 0.0, 3.0).normalize();
        let Quaternion(a, b, c, d) = q * -q;
        // approximate
        assert!(a.abs() <= f32::EPSILON);
        assert!(b.abs() <= f32::EPSILON);
        assert!(c.abs() <= f32::EPSILON);
        assert!((1.0 - d).abs() <= f32::EPSILON);
    }
    #[test]
    fn vector_ops_assign() {
        let mut v1 = Vector3(0, 1, 2);
        v1 += Vector3(1, -3, 2);
        assert_eq!(v1, Vector3(0, 1, 2) + Vector3(1, -3, 2));
        v1 -= Vector3(1, -3, 2);
        assert_eq!(v1, Vector3(0, 1, 2) + Vector3(1, -3, 2) - Vector3(1, -3, 2));
        v1 *= 4;
        assert_eq!(
            v1,
            (Vector3(0, 1, 2) + Vector3(1, -3, 2) - Vector3(1, -3, 2)) * 4
        );
    }
}
