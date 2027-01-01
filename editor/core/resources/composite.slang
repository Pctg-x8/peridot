
struct PushConstants {
  float2 screenSize;
  float4 rectMaskInScreenUV;
  float4 rectMaskSoftnessInScreenUV;
}

[vk::push_constant]
PushConstants pushConstants;

/// composite mode constant(mapped with composite.rs)
enum CompositeMode : uint {
  DirectSourceOver,
  ColorTint,
  FillColor,
  ColorTintBackdropBlur,
  FillColorBackdropBlur,
  FillLinearGradient,
  FillRadialGradient,
  FillCornerGradient,
  ColorPickerGradientBox,
}
extension CompositeMode {
  property requiresBackdropComposition : bool {
    inline get {
      return this == CompositeMode.ColorTintBackdropBlur ||
             this == CompositeMode.FillColorBackdropBlur;
    }
  }
}

enum TextureMappingMode : uint { Stretch, Repeat }

struct CompositeInstanceData {
  /// scale_x(width), scale_y(height), translate_x(left), translate_y(top)
  float4 posSTStatic;
  float4 uvSTStatic;
  float4x4 positionModifierMatrix;
  /// left, top, right, bottom (pixels from edge)
  float4 sliceBorders;
  /// tex_size_w_px, tex_size_h_px, composite_mode, opacity
  float4 miscValues;
  float4 colorTint;
  /// lt, rt, lb, rb (in pixels)
  float4 cornerRadiusX;
  /// lt, rt, lb, rb (in pixels)
  float4 cornerRadiusY;
  float4 borderColor;
  /// border_thickness, softedge, gradientDataIndex, sourceTextureIndex
  float4 miscValues2;
  /// border_break_pattern_x, border_break_pattern_y, textureMappingMode, ..
  float4 miscValues3;

  property texSlicedSizedPixels : float2 {
    inline get { return this.uvSTStatic.xy * this.miscValues.xy; }
  }

  property borderThickness : float {
    inline get { return this.miscValues2.x; }
  }

  property softedge : float {
    inline get { return this.miscValues2.y; }
  }

  inline func globalUV(p01: float2)->float2 {
    return p01 * this.uvSTStatic.xy + this.uvSTStatic.zw;
  }
}

struct GradientData {
  float4 startColor;
  float4 endColor;
  float4 params;
}

struct StreamingData {
  float currentSec;
}

[vk::binding(0, 0)]
StructuredBuffer<CompositeInstanceData> instanceDataArray;
[vk::binding(1, 0)]
StructuredBuffer<GradientData> gradientDataArray;
[vk::binding(2, 0)]
ConstantBuffer<StreamingData> streamingData;
[vk::binding(3, 0)]
Sampler2D<float4> texture[2];
[vk::binding(0, 1)]
Sampler2D<float4> backdropTexture;

struct VertexOutput {
  float4 pos : SV_Position;
  FragmentInput fragmentInput : Varyings;
}

[shader("vertex")]
func vertMain(uint vindex: SV_VertexID, uint iindexOffset: SV_InstanceID,
              uint iindexBase: SV_StartInstanceLocation)
    ->VertexOutput {
  let iindex = iindexBase + iindexOffset;
  let instanceData = instanceDataArray[iindex];

  let p = float2(select((vindex & 0x01) == 0, 0.0, 1.0),
                 select((vindex & 0x02) == 0, 0.0, 1.0));
  let posST = instanceData.posSTStatic;
  let pos4 = mul(instanceData.positionModifierMatrix,
                 float4(p * posST.xy + posST.zw, 0.0, 1.0));

  let uv = instanceData.globalUV(p);
  let screenUV = pos4.xy / pushConstants.screenSize;
  let relativePixelCoord = p * posST.xy;

  VertexOutput vo;

  vo.pos = float4(pos4.xy * 2.0 / pushConstants.screenSize - 1.0, 0.0, 1.0);
  vo.fragmentInput.packedValues = float4(uv, screenUV);
  vo.fragmentInput.packedValues2 = relativePixelCoord;
  // noint
  vo.fragmentInput.compositeMode = CompositeMode(instanceData.miscValues.z);
  vo.fragmentInput.gradientDataIndex = uint(instanceData.miscValues2.z);
  vo.fragmentInput.sourceTextureIndex = uint(instanceData.miscValues2.w);
  vo.fragmentInput.textureMappingMode =
      TextureMappingMode(instanceData.miscValues3.z);
  vo.fragmentInput.borderBreakPattern = instanceData.miscValues3.xy;
  vo.fragmentInput.borderThickness = instanceData.borderThickness;
  vo.fragmentInput.softedge = instanceData.softedge;
  vo.fragmentInput.cornerRadiusX = instanceData.cornerRadiusX;
  vo.fragmentInput.cornerRadiusY = instanceData.cornerRadiusY;
  vo.fragmentInput.sliceBordersLTRB = instanceData.sliceBorders;
  vo.fragmentInput.colorTint = instanceData.colorTint;
  vo.fragmentInput.borderColor = premultiplyAlpha(instanceData.borderColor);
  vo.fragmentInput.texSlicedSizePixels =
      float4(instanceData.texSlicedSizedPixels, 0.0, 0.0);
  vo.fragmentInput.opacity = instanceData.miscValues.w;
  vo.fragmentInput.uvOffset = instanceData.uvSTStatic.zw;
  vo.fragmentInput.texSizePixels = instanceData.miscValues.xy;
  vo.fragmentInput.renderSizePixels = instanceData.posSTStatic.xy;

  return vo;
}

struct FragmentInput {
  /// uv.xy, screenUV.xy
  float4 packedValues;

  property uv : float2 {
    inline get { return this.packedValues.xy; }
  }

  property screenUV : float2 {
    inline get { return this.packedValues.zw; }
  }

  /// relativePixelCoord.xy, ..
  float2 packedValues2;

  property relativePixelCoord : float2 {
    inline get { return this.packedValues2.xy; }
  }

  // nointerpolation properties: expects packed by 4bytes x 4elems

  nointerpolation CompositeMode compositeMode;
  nointerpolation uint gradientDataIndex;
  nointerpolation uint sourceTextureIndex;
  nointerpolation TextureMappingMode textureMappingMode;

  nointerpolation float2 borderBreakPattern;
  nointerpolation float softedge;
  nointerpolation float borderThickness;

  /// lt, rt, lb, rb (in pixels)
  nointerpolation float4 cornerRadiusX;

  /// lt, rt, lb, rb (in pixels)
  nointerpolation float4 cornerRadiusY;

  nointerpolation float4 sliceBordersLTRB;

  nointerpolation float4 colorTint;

  nointerpolation float4 borderColor;

  nointerpolation float4 texSlicedSizePixels;

  nointerpolation float2 uvOffset;
  nointerpolation float2 texSizePixels;

  nointerpolation float2 renderSizePixels;
  nointerpolation float opacity;

  property localUV : float2 {
    inline get { return this.relativePixelCoord / this.renderSizePixels; }
  }

  property renderingPixelCoordLeft : float {
    inline get { return this.relativePixelCoord.x; }
  }

  property renderingPixelCoordRight : float {
    inline get { return this.renderSizePixels.x - this.relativePixelCoord.x; }
  }

  property renderingPixelCoordTop : float {
    inline get { return this.relativePixelCoord.y; }
  }

  property renderingPixelCoordBottom : float {
    inline get { return this.renderSizePixels.y - this.relativePixelCoord.y; }
  }

  property cornerRadiusLT : float2 {
    inline get { return float2(cornerRadiusX.x, cornerRadiusY.x); }
  }

  property cornerRadiusRT : float2 {
    inline get { return float2(cornerRadiusX.y, cornerRadiusY.y); }
  }

  property cornerRadiusLB : float2 {
    inline get { return float2(cornerRadiusX.z, cornerRadiusY.z); }
  }

  property cornerRadiusRB : float2 {
    inline get { return float2(cornerRadiusX.w, cornerRadiusY.w); }
  }

  property textureUV : float2 {
    inline get {
      if (all(this.sliceBordersLTRB == float4(0.0))) {
        // no 9slices
        switch (this.textureMappingMode) {
        case TextureMappingMode.Stretch:
          return this.packedValues.xy;
        case TextureMappingMode.Repeat:
          return this.uvOffset +
                 ((this.relativePixelCoord % this.texSlicedSizePixels.xy) /
                  this.texSizePixels);
        }
      }

      return this.uvOffset +
             float2(computeSlicedRelativeUVForAxis(
                        this.relativePixelCoord.x, this.renderSizePixels.x,
                        this.texSizePixels.x, this.sliceBordersLTRB.x,
                        this.sliceBordersLTRB.z, this.texSlicedSizePixels.x),
                    computeSlicedRelativeUVForAxis(
                        this.relativePixelCoord.y, this.renderSizePixels.y,
                        this.texSizePixels.y, this.sliceBordersLTRB.y,
                        this.sliceBordersLTRB.w, this.texSlicedSizePixels.y));
    }
  }
}

[shader("fragment")]
float4 fragMain(FragmentInput input: Varyings) : SV_Target {
  let rectMaskInUV : RectMask = { {
                                   pushConstants.rectMaskInScreenUV.x,
                                   pushConstants.rectMaskInScreenUV.y,
                                   pushConstants.rectMaskInScreenUV.z,
                                   pushConstants.rectMaskInScreenUV.w,
                                 },
                                  {
                                    pushConstants.rectMaskSoftnessInScreenUV.x,
                                    pushConstants.rectMaskSoftnessInScreenUV.y,
                                    pushConstants.rectMaskSoftnessInScreenUV.z,
                                    pushConstants.rectMaskSoftnessInScreenUV.w,
                                  } };

  var col : float4;
  // determine base color
  switch (input.compositeMode) {
  case CompositeMode.ColorTint:
  case CompositeMode.ColorTintBackdropBlur:
    // assuming texture is r8 format
    col = input.colorTint *
          float4(1.0, 1.0, 1.0,
                 texture[input.sourceTextureIndex].Sample(input.textureUV).x);
    break;
  case CompositeMode.FillColor:
  case CompositeMode.FillColorBackdropBlur:
    col = input.colorTint;
    break;
  case CompositeMode.FillLinearGradient:
    col = linearGradient(input.localUV,
                         gradientDataArray[input.gradientDataIndex].params.xy,
                         gradientDataArray[input.gradientDataIndex].params.zw,
                         gradientDataArray[input.gradientDataIndex].startColor,
                         gradientDataArray[input.gradientDataIndex].endColor);
    break;
  case CompositeMode.FillRadialGradient:
    col = radialGradient(input.localUV,
                         gradientDataArray[input.gradientDataIndex].params.xy,
                         gradientDataArray[input.gradientDataIndex].params.zw,
                         gradientDataArray[input.gradientDataIndex].startColor,
                         gradientDataArray[input.gradientDataIndex].endColor);
    break;
  case CompositeMode.FillCornerGradient:
    col = cornerGradient(input.localUV, input.colorTint,
                         gradientDataArray[input.gradientDataIndex].startColor,
                         gradientDataArray[input.gradientDataIndex].endColor,
                         gradientDataArray[input.gradientDataIndex].params);
    // col = input.colorTint;
    break;
  case CompositeMode.ColorPickerGradientBox: {
    let l = 1.0 - input.localUV.y;
    let s = input.localUV.x;
    col = float4(lerp(float3(1.0, 1.0, 1.0), input.colorTint.xyz, s) * l, 1.0);
    break;
  }
  case CompositeMode.DirectSourceOver:
  default:
    // fallback: direct source-over
    col = texture[input.sourceTextureIndex].Sample(input.textureUV);
  }

  // compute distance from edge
  // TODO: GPU負荷大きそうならテクスチャにするのも考える
  var distanceFromEdge =
      min(min(input.renderingPixelCoordLeft, input.renderingPixelCoordRight),
          min(input.renderingPixelCoordTop, input.renderingPixelCoordBottom));
  if (input.renderingPixelCoordLeft < input.cornerRadiusLT.x &&
      input.renderingPixelCoordTop < input.cornerRadiusLT.y) {
    let roundedDistance = (1.0 - length((float2(input.renderingPixelCoordLeft,
                                                input.renderingPixelCoordTop) -
                                         input.cornerRadiusLT) /
                                        input.cornerRadiusLT)) *
                          maxElement(input.cornerRadiusLT.x);
    distanceFromEdge = min(roundedDistance, distanceFromEdge);
  }
  if (input.renderingPixelCoordRight < input.cornerRadiusRT.x &&
      input.renderingPixelCoordTop < input.cornerRadiusRT.y) {
    let roundedDistance = (1.0 - length((float2(input.renderingPixelCoordRight,
                                                input.renderingPixelCoordTop) -
                                         input.cornerRadiusRT) /
                                        input.cornerRadiusRT)) *
                          maxElement(input.cornerRadiusRT.x);
    distanceFromEdge = min(roundedDistance, distanceFromEdge);
  }
  if (input.renderingPixelCoordLeft < input.cornerRadiusLB.x &&
      input.renderingPixelCoordBottom < input.cornerRadiusLB.y) {
    let roundedDistance =
        (1.0 - length((float2(input.renderingPixelCoordLeft,
                              input.renderingPixelCoordBottom) -
                       input.cornerRadiusLB) /
                      input.cornerRadiusLB)) *
        maxElement(input.cornerRadiusLB.x);
    distanceFromEdge = min(roundedDistance, distanceFromEdge);
  }
  if (input.renderingPixelCoordRight < input.cornerRadiusRB.x &&
      input.renderingPixelCoordBottom < input.cornerRadiusRB.y) {
    let roundedDistance =
        (1.0 - length((float2(input.renderingPixelCoordRight,
                              input.renderingPixelCoordBottom) -
                       input.cornerRadiusRB) /
                      input.cornerRadiusRB)) *
        maxElement(input.cornerRadiusRB.x);
    distanceFromEdge = min(roundedDistance, distanceFromEdge);
  }
  // let x = 1.0 - abs(distanceFromEdge) / 128.0;
  // return float4(x, x, x, 1.0);

  let cornerAlpha = smoothstep(-1.0, 0.0, distanceFromEdge);
  let softEdgeAlpha = smoothstep(0.0, input.softedge, distanceFromEdge);

  // apply softmask, opacity and premultiply
  col.w *= rectMaskInUV.softmaskRate(input.screenUV) * input.opacity *
           cornerAlpha * softEdgeAlpha;
  col.xyz *= col.w;

  // blend with borderline
  let borderPatternAlpha =
      select(input.borderBreakPattern.x == 0.0, 1.0,
             select((int(min(input.renderingPixelCoordLeft,
                             input.renderingPixelCoordRight) /
                         input.borderBreakPattern.x) &
                     0x01) == 0,
                    1.0, 0.0)) *
      select(input.borderBreakPattern.y == 0.0, 1.0,
             select((int(min(input.renderingPixelCoordTop,
                             input.renderingPixelCoordBottom) /
                         input.borderBreakPattern.y) &
                     0x01) == 0,
                    1.0, 0.0));
  let borderAlpha =
      smoothstep(0.0, 1.0, distanceFromEdge) *
      (1.0 - smoothstep(0.0 + input.borderThickness,
                        1.0 + input.borderThickness, distanceFromEdge)) *
      borderPatternAlpha;
  col = blendAlphaPremultipliedColor(
      input.borderColor * borderAlpha * input.opacity, col);

  if (col.w > 0.0 && input.compositeMode.requiresBackdropComposition) {
    // blend with backdrop(forced alpha = 1)
    let backdrop = backdropTexture.Sample(input.screenUV);
    col = blendAlphaPremultipliedColor(col, backdrop);
    col.w = 1.0;
  }

  return col;
}

inline func linearGradient(localUV: float2, startOffset: float2,
                           endOffset: float2, startColor: float4,
                           endColor: float4)
    ->float4 {
  // nearest point on gradient line
  let a =
      saturate(dot(normalize(endOffset - startOffset), localUV - startOffset)) /
      length(endOffset - startOffset);

  return lerp(startColor, endColor, a);
}

inline func radialGradient(localUV: float2, center: float2, radius: float2,
                           centerColor: float4, outerColor: float4)
    ->float4 {
  // starting from center
  let a = saturate(length((localUV - center) / radius));

  return lerp(centerColor, outerColor, a);
}

inline func cornerGradient(localUV: float2, ltColor: float4, rtColor: float4,
                           lbColor: float4, rbColor: float4)
    ->float4 {
  return lerp(lerp(ltColor, rtColor, localUV.x),
              lerp(lbColor, rbColor, localUV.x), localUV.y);
}

// Helper functions

inline func maxElement(float2 v)->float { return max(v.x, v.y); }

inline func premultiplyAlpha(float4 c)->float4 {
  return float4(c.xyz * c.w, c.w);
}
inline func blendAlphaPremultipliedColor(source: float4, dest: float4)->float4 {
  return float4(source.xyz + dest.xyz * (1.0 - source.w),
                source.w + dest.w * (1.0 - source.w));
}

func computeSlicedRelativeUVForAxis(relativePixelCoord: float,
                                    renderSizePixels: float,
                                    texSizePixels: float, sliceBorderMin: float,
                                    sliceBorderMax: float,
                                    texSlicedSizePixels: float)
    ->float {
  if (relativePixelCoord < sliceBorderMin) {
    // min
    let r = relativePixelCoord / sliceBorderMin;
    let uvSizeInTex = sliceBorderMin / texSizePixels;

    return r * uvSizeInTex;
  }

  if (renderSizePixels - relativePixelCoord < sliceBorderMax) {
    // max
    let r = (renderSizePixels - relativePixelCoord) / sliceBorderMax;
    let uvSizeInTex = sliceBorderMax / texSizePixels;

    return r * uvSizeInTex;
  }

  // inner
  let r = (relativePixelCoord - sliceBorderMin) /
          (renderSizePixels - sliceBorderMax - sliceBorderMin);
  let uvSizeInTex =
      (texSlicedSizePixels - sliceBorderMax - sliceBorderMin) / texSizePixels;
  let uvOffset = sliceBorderMin / texSizePixels;

  return uvOffset + r * uvSizeInTex;
}

struct Rect {
  float left, top, right, bottom;

  inline func isIn(p: float2)->bool {
    return this.left <= p.x && p.x <= this.right && this.top <= p.y &&
           p.y <= this.bottom;
  }
}

struct RectMask {
  Rect clip, softness;

  inline func softmaskRate(p: float2)->float {
    let x0 = saturate((p.x - this.clip.left) / this.softness.left);
    let x1 = saturate((this.clip.right - p.x) / this.softness.right);
    let y0 = saturate((p.y - this.clip.top) / this.softness.top);
    let y1 = saturate((this.clip.bottom - p.y) / this.softness.bottom);

    return min(min(x0, x1), min(y0, y1));
  }
}
