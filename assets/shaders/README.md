# LuaNESPlus game-output shaders

The OpenGL game window is independent from the library/settings window.
The renderer creates its own context and presents a textured frame into a
black viewport. The viewport is fitted and centered to preserve the source
frame aspect ratio; unused space remains black. Texture sampling is nearest
neighbour for pixel-art output.

Shader pairs:
- `nes_21.vert/.frag`: GLSL 1.20 compatibility shaders for OpenGL 2.1.
- `nes.vert/.frag`: GLSL 3.30 core shaders for OpenGL 3.3.
- `nes_46.vert/.frag`: GLSL 4.60 core shaders for OpenGL 4.6.

The runtime currently embeds equivalent shader source strings so the renderer
does not depend on the process working directory to locate shader files.
Compilation and link errors are returned during backend initialization.
OpenGL 2.1 must be selected only after the legacy warning is confirmed.

The OpenGL renderer uses a texture upload for each completed frame. The NES
core still needs to call `platform:present_indexed_frame(...)` with its
completed indexed framebuffer. Vulkan and Direct3D are not implemented.
