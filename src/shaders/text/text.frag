#version 460
#extension GL_EXT_descriptor_heap : enable

layout(location = 0) in vec2 frag_tex_coorod;
layout(location = 0) out vec4 out_colour;

layout(descriptor_heap) uniform texture2D textures[];
layout(descriptor_heap) uniform sampler samplers[];

void main() {
    out_colour = texture(sampler2D(textures[0], samplers[0]), frag_tex_coorod);
}
