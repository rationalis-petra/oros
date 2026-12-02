#version 460
#extension GL_EXT_buffer_reference2 : enable
#extension GL_EXT_scalar_block_layout : enable

layout(location = 0) out vec2 frag_tex_coord;

struct Vertex {
    vec2 position;
    vec2 uv;
};

struct CharData {
    uint x;
    uint y;
    uint index;
    uint padding;
};

layout(buffer_reference, scalar) readonly buffer VertexBuffer {
    Vertex vertices[];
};

layout(buffer_reference, scalar) readonly buffer CharacterBuffer {
    CharData glyph_data[];
};

layout(push_constant, scalar) uniform GridParameters {
    vec2 offset;
    vec2 size;
    uvec2 dims;
    VertexBuffer vertex_buffer;
    CharacterBuffer character_buffer;
} grid;

void main() {
    Vertex vertex = grid.vertex_buffer.vertices[gl_VertexIndex];
    CharData glyph = grid.character_buffer.glyph_data[gl_InstanceIndex];
    vec2 cell_scale_factor = vec2(grid.size.x / grid.dims.x, grid.size.y / grid.dims.y);
    vec2 cell_size = cell_scale_factor * vec2(2, 2);
    vec2 scaled_pos = vertex.position * cell_scale_factor;
    vec2 tl_pos = scaled_pos - vec2(1, 1) + cell_scale_factor + grid.offset;
    gl_Position = vec4(tl_pos + vec2(glyph.x * cell_size.x, glyph.y * cell_size.y), 0.0, 1.0);

    vec2 glyph_factor = vec2(1.0 / 30.0, 1.0 / 3.0);
    vec2 glyph_coord = vec2(float(glyph.index % 30), float(glyph.index / 30));
    frag_tex_coord = vertex.uv * glyph_factor + glyph_coord * glyph_factor;
}
