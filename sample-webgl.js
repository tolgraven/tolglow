const results = [];
let renderer = null;
let webglVersion = null;
try {
  const gl = document.querySelector('canvas').getContext('webgl2');
  if (!gl) throw new Error('Could not create the WebGL2 context');
  const debug = gl.getExtension('WEBGL_debug_renderer_info');
  renderer = gl.getParameter(debug ? debug.UNMASKED_RENDERER_WEBGL : gl.RENDERER);
  webglVersion = gl.getParameter(gl.VERSION);
  const compile = (type, source) => {
    const shader = gl.createShader(type);
    gl.shaderSource(shader, source);
    gl.compileShader(shader);
    if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(shader));
    return shader;
  };
  const vertex = compile(gl.VERTEX_SHADER, `#version 300 es
    out vec3 v_position;
    void main() {
      vec2 points[3] = vec2[3](vec2(-1.,-1.),vec2(3.,-1.),vec2(-1.,3.));
      v_position = vec3(0.);
      gl_Position = vec4(points[gl_VertexID],0.,1.);
    }`);
  for (const {mode, label, phase, source, "ideal-red": idealRed, "device-precision-case": devicePrecisionCase, duty, slope, "duty-uniform": dutyUniform, "slope-uniform": slopeUniform, "phase-uniform": phaseUniform} of JSON.parse(document.querySelector('#shipping-cases').textContent)) {
    try {
      const program = gl.createProgram();
      gl.attachShader(program, vertex);
      gl.attachShader(program, compile(gl.FRAGMENT_SHADER, source));
      gl.linkProgram(program);
      if (!gl.getProgramParameter(program, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(program));
      gl.useProgram(program);
      gl.uniform1f(gl.getUniformLocation(program, phaseUniform), phase);
      gl.uniform1f(gl.getUniformLocation(program, dutyUniform), duty);
      gl.uniform1f(gl.getUniformLocation(program, slopeUniform), slope);
      gl.viewport(0, 0, 1, 1);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
      const pixels = new Uint8Array(4);
      gl.readPixels(0, 0, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
      const error = gl.getError();
      results.push({
        mode, label, duty, slope, phase, red: pixels[0], idealRed, devicePrecisionCase,
        glError: error, idealMatch: Math.abs(pixels[0] - idealRed) <= 1,
      });
    } catch (error) {
      results.push({mode, label, error: String(error)});
    }
  }
} catch (error) {
  results.push({error: String(error)});
}
document.querySelector('pre').textContent = JSON.stringify({renderer, webglVersion, results});
