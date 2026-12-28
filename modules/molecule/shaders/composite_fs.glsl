/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2026                                                               *
 *                                                                                       *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this  *
 * software and associated documentation files (the "Software"), to deal in the Software *
 * without restriction, including without limitation the rights to use, copy, modify,    *
 * merge, publish, distribute, sublicense, and/or sell copies of the Software, and to    *
 * permit persons to whom the Software is furnished to do so, subject to the following   *
 * conditions:                                                                           *
 *                                                                                       *
 * The above copyright notice and this permission notice shall be included in all copies *
 * or substantial portions of the Software.                                              *
 *                                                                                       *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED,   *
 * INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A         *
 * PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT    *
 * HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF  *
 * CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE  *
 * OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.                                         *
 ****************************************************************************************/

#include "fragment.glsl"

// The finished image of the molecules, where the alpha value is the coverage and the
// colors are multiplied by it
uniform sampler2D imageTexture;
// The depth buffer of the molecules, which uses the standard OpenGL depth
uniform sampler2D depthTexture;
// The lower left corner of the image in the window and its size. The textures can be
// larger than the image
uniform vec2 imageOrigin;
uniform vec2 imageSize;
// The projection with which the molecules were rendered
uniform mat4 projection;
// Converts from the units of the molecules into the view space of the scene
uniform float viewScale;
uniform float opacity;


Fragment getFragment() {
  vec2 pixel = gl_FragCoord.xy - imageOrigin;
  vec4 image = texelFetch(imageTexture, ivec2(pixel), 0);
  if (image.a == 0.0) {
    discard;
  }

  float depth = texelFetch(depthTexture, ivec2(pixel), 0).r;
  vec3 ndc = vec3(pixel / imageSize, depth) * 2.0 - 1.0;
  float viewDistance = projection[3][2] / (ndc.z + projection[2][2]);
  vec2 offset = vec2(projection[2][0], projection[2][1]);
  vec2 scale = vec2(projection[0][0], projection[1][1]);
  vec3 position = vec3((ndc.xy + offset) / scale, -1.0) * viewDistance;

  Fragment frag;
  frag.color = vec4(image.rgb / image.a, image.a * opacity);
  frag.depth = viewDistance * viewScale;
  frag.gPosition = vec4(position * viewScale, 1.0);
  // The molecules are already lit
  frag.gNormal = vec4(0.0, 0.0, 0.0, 1.0);
  frag.disableLDR2HDR = false;
  return frag;
}
