// The grid onto the surface at 1:1 (the pass's viewport is the grid);
// converted for an sRGB surface as the default blit does. `__USE_SRGB__` is
// filled in for the surface.
const USE_SRGB: bool = __USE_SRGB__;

@group(0) @binding(0) var grid: texture_2d<f32>;

@vertex
fn vs_main(@builtin(vertex_index) i: u32) -> @builtin(position) vec4<f32> {
    // One triangle over the whole surface.
    let v = vec2<f32>(f32((i << 1u) & 2u), f32(i & 2u));
    return vec4<f32>(v * vec2<f32>(2.0, -2.0) + vec2<f32>(-1.0, 1.0), 0.0, 1.0);
}

@fragment
fn fs_main(@builtin(position) pos: vec4<f32>) -> @location(0) vec4<f32> {
    let size = vec2<i32>(textureDimensions(grid));
    let p = clamp(vec2<i32>(floor(pos.xy)), vec2<i32>(0), size - vec2<i32>(1));
    // (Clamped only for safety: the viewport keeps it in the grid.)
    let c = textureLoad(grid, p, 0);
    if USE_SRGB {
        return vec4<f32>(pow(c.rgb, vec3<f32>(2.2)), c.a);
    }
    return c;
}
