# LuaNESPlus graphics shaders

The initial GLSL 3.3 vertex/fragment pair for the future OpenGL frame presenter.
The intended OpenGL 4.6 path uses the same core-profile shader source because
GLSL 330 is valid on OpenGL 4.6. A 4.60 shader variant may be added later.

These shaders are not yet compiled or linked by the runtime. OpenGL context
creation, VAO/VBO setup, texture upload, viewport/scissor handling, shader
compile diagnostics, swap interval, and device-loss/recreation handling remain
to be implemented before OpenGL can be called a working renderer.

OpenGL 2.1 does not support GLSL 330 core. Its legacy compatibility path must
use a separate GLSL 120 shader pair and should only be selected after an
explicit warning/confirmation.
