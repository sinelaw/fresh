// Pictures over the grid (see `ImagePass`). Textures are uploaded
// premultiplied, in the same encoding the grid is composited in (sRGB values
// in a linear format); the fragment shader converts like the grid's blit
// does, so an image's colors match the cells'. `__USE_SRGB__` is filled in
// for the surface.
const USE_SRGB: bool = __USE_SRGB__;

struct Instance {
    @location(0) rect: vec4<f32>,
    @location(1) uv: vec4<f32>,
    @location(2) grid: vec4<f32>,
    @location(3) flags: vec4<f32>,
}

struct Out {
    @builtin(position) pos: vec4<f32>,
    @location(0) uv: vec2<f32>,
    @location(1) grid_uv: vec2<f32>,
    @location(2) flags: vec4<f32>,
}

@vertex
fn vs_main(@builtin(vertex_index) i: u32, inst: Instance) -> Out {
    // A triangle strip over the rectangle: (0,0) (1,0) (0,1) (1,1).
    let t = vec2<f32>(f32(i & 1u), f32((i >> 1u) & 1u));
    var out: Out;
    out.pos = vec4<f32>(mix(inst.rect.x, inst.rect.z, t.x), mix(inst.rect.y, inst.rect.w, t.y), 0.0, 1.0);
    out.uv = vec2<f32>(mix(inst.uv.x, inst.uv.z, t.x), mix(inst.uv.y, inst.uv.w, t.y));
    out.grid_uv = vec2<f32>(mix(inst.grid.x, inst.grid.z, t.x), mix(inst.grid.y, inst.grid.w, t.y));
    out.flags = inst.flags;
    return out;
}

@group(0) @binding(0) var image: texture_2d<f32>;
@group(0) @binding(1) var image_sampler: sampler;
@group(1) @binding(0) var grid: texture_2d<f32>;
@group(1) @binding(1) var cell_bg: texture_2d<f32>;

fn texel_at(uv: vec2<f32>, size: vec2<f32>) -> vec2<i32> {
    return vec2<i32>(clamp(floor(uv * size), vec2<f32>(0.0), size - 1.0));
}

@fragment
fn fs_main(in: Out) -> @location(0) vec4<f32> {
    // Sampled first, in uniform control flow (it takes derivatives).
    let c = textureSample(image, image_sampler, in.uv);
    if in.flags.x > 0.5 {
        // Under text: over the cell's background, under anything else.
        let bg = textureLoad(cell_bg, texel_at(in.grid_uv, vec2<f32>(textureDimensions(cell_bg))), 0);
        if bg.a < 0.5 {
            discard;
        }
        let px = textureLoad(grid, texel_at(in.grid_uv, vec2<f32>(textureDimensions(grid))), 0).rgb;
        if any(abs(px - bg.rgb) > vec3<f32>(1.5 / 255.0)) {
            discard;
        }
    }
    if c.a <= 0.0 {
        discard;
    }
    var rgb = c.rgb / c.a;
    if USE_SRGB {
        rgb = pow(rgb, vec3<f32>(2.2));
    }
    return vec4<f32>(rgb * c.a, c.a);
}
