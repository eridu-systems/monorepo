/* The program that draws drops, as SPIR-V, whose words are of four bytes. */
_Alignas(4) const unsigned char hekhal_shader[] = {
#embed "drop.spv"
};
const int hekhal_shader_size = sizeof hekhal_shader;
