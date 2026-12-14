// The cell grid's text texture: solid rectangles (cell backgrounds,
// underlines, strike-throughs) and glyph tiles from the atlas: a monochrome
// glyph's coverage (in alpha) drawn in the text color, or a color glyph's
// premultiplied RGBA (flagged by the top bit of its atlas x). Each instance is one rectangle in the texture's pixels;
// a glyph tile maps 1:1 onto its place in the atlas. Colors are sRGB values
// blended as they are, as a terminal does.

struct Uniforms {
    // The text texture's size in pixels (xy).
    size: vec4<f32>,
}

@group(0) @binding(0) var<uniform> uniforms: Uniforms;
@group(0) @binding(1) var atlas: texture_2d<f32>;

// R in the high byte.
fn unpack(c: u32) -> vec4<f32> {
    return vec4<f32>(
        f32(c >> 24u),
        f32((c >> 16u) & 0xffu),
        f32((c >> 8u) & 0xffu),
        f32(c & 0xffu),
    ) / 255.0;
}

// Corner `i` (triangle strip order) of `rect` (x, y, width, height), in
// clip space.
fn corner(i: u32, rect: vec4<f32>) -> vec4<f32> {
    let c = vec2<f32>(f32(i & 1u), f32(i >> 1u));
    let p = (rect.xy + c * rect.zw) / uniforms.size.xy * 2.0 - 1.0;
    return vec4<f32>(p.x, -p.y, 0.0, 1.0);
}

struct RectOut {
    @builtin(position) position: vec4<f32>,
    @location(0) @interpolate(flat) color: vec4<f32>,
}

@vertex
fn rect_vs(
    @builtin(vertex_index) i: u32,
    @location(0) rect: vec4<f32>,
    @location(1) color: u32,
) -> RectOut {
    return RectOut(corner(i, rect), unpack(color));
}

@fragment
fn rect_fs(in: RectOut) -> @location(0) vec4<f32> {
    return in.color;
}

struct GlyphOut {
    @builtin(position) position: vec4<f32>,
    @location(0) @interpolate(flat) color: vec4<f32>,
    // The tile's top-left in the text texture and in the atlas.
    @location(1) @interpolate(flat) origin: vec2<f32>,
    @location(2) @interpolate(flat) atlas_origin: vec2<u32>,
}

@vertex
fn glyph_vs(
    @builtin(vertex_index) i: u32,
    @location(0) rect: vec4<f32>,
    @location(1) atlas_origin: vec2<u32>,
    @location(2) color: u32,
) -> GlyphOut {
    return GlyphOut(corner(i, rect), unpack(color), rect.xy, atlas_origin);
}

@fragment
fn glyph_fs(in: GlyphOut) -> @location(0) vec4<f32> {
    let local = vec2<u32>(floor(in.position.xy - in.origin));
    let color_glyph = (in.atlas_origin.x & 0x80000000u) != 0u;
    let at = vec2<u32>(in.atlas_origin.x & 0x7fffffffu, in.atlas_origin.y) + local;
    let texel = textureLoad(atlas, at, 0);
    if color_glyph {
        return vec4<f32>(texel.rgb / max(texel.a, 1e-5), texel.a * in.color.a);
    }
    return vec4<f32>(in.color.rgb, in.color.a * texel.a);
}
