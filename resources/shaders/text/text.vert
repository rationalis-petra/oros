#version 450

layout(location = 0) in vec2 inPosition;
layout(location = 1) in vec2 texCoord;

layout(location = 0) out vec2 frag_tex_coord;

// Per-draw parameters (grid position & size)
layout(push_constant) uniform GridParameters {
    vec2  offset; // Top-left position           (x, y) ∈ [0, 1]²
    vec2  size;   // Text block width & height   (x, y) ∈ [0, 1]²
    uvec2 dims;   // Number of cells (width and height)
} grid;

struct CharData {
    uint x;
    uint y;
    uint index;
    uint padding; // The p 
};

layout(std430, binding = 1) readonly buffer Characters {
    CharData glyph_data[];
};

void main() {
    CharData glyph = glyph_data[gl_InstanceIndex];
    vec2 cell_scale_factor = vec2(grid.size.x / grid.dims.x, grid.size.y / grid.dims.y);

    // Size of a cell in screen-space. The *2 is to account for the transiation
    // between 0, 1 and -1, 1 as the screen-space coordinates.
    vec2 cell_size = cell_scale_factor * vec2(2, 2);

    // We get a square that has coords (-1, 1), (1, 1), (1, -1), (-1, -1)
    // scale position by 1/width, 1/height (cols/rows)
    vec2 scaled_pos = inPosition * cell_scale_factor;

    // move position so top-left is at position -1, -1
    vec2 tl_pos = scaled_pos - vec2(1, 1) + cell_scale_factor + grid.offset;
    // Finally, add x, y coords
    gl_Position = vec4(tl_pos + vec2(glyph.x * cell_size.x, glyph.y * cell_size.y), 0.0, 1.0);

    // calculate texture
    vec2 glyph_factor = vec2(1.0 / 30.0,  1.0 / 3.0);
    vec2 glyph_coord = vec2(float(glyph.index % 30), float (glyph.index / 30));

    frag_tex_coord = texCoord * glyph_factor +  glyph_coord * glyph_factor;
}
