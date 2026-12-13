#version 330
in vec4 fragColor;
uniform float pulse;
out vec4 finalColor;

void main() {
    float brightness = 0.9 + 0.1 * sin(pulse + 5.0 * fragColor.b);
    finalColor = vec4(fragColor.rgb * brightness, fragColor.a);
}
