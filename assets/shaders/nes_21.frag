#version 120
varying vec2 vTexCoord;
uniform sampler2D uFrame;
void main() {
    gl_FragColor = texture2D(uFrame, vTexCoord);
}
