import peridot;

struct MaterialProperties {
  peridot::Sprite2D mainSprite;
}
[peridot::material_property]
ParameterBlock<MaterialProperties> materialProperties;

struct VertexOutput {
  FragmentInput fragmentInput : Varyings;
  float4 pos : SV_Position;
}

struct FragmentInput {
  float2 uv : TEXCOORD0;
}

[shader("vertex")]
VertexOutput vertMain([peridot::vertex] float4 pos: POSITION0,
                      [peridot::vertex] float2 uv: TEXCOORD0,
                      peridot::VertexShaderContext ctx) {
  VertexOutput vo;

  vo.pos = ctx.objectToClipSpace(pos);
  vo.fragmentInput.uv = materialProperties.mainSprite.convertUV(uv);

  return vo;
}

[peridot::blending::preset(peridot::BlendPreset::PremultipliedAlpha)]
[peridot::render_order(peridot::RenderOrderBase::Transparent)]
[shader("fragment")]
float4 fragMain(FragmentInput input: Varyings) : SV_Target {
  // return float4(input.uv, 1.0, 1.0);
  var col = materialProperties.mainSprite.texture.Sample(input.uv);
  col.rgb *= col.a;
  return col;
}
