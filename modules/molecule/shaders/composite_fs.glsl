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

#include "depth.glsl"
#include "fragment.glsl"

// The light from the molecules, multiplied with their coverage, which is the alpha value
uniform sampler2D imageTexture;
// Their depth, which is the same as that of the rest of the scene
uniform sampler2D depthTexture;
// Their normals in view space, in the spherical encoding of mdlib
uniform sampler2D normalTexture;
// The lower left corner of the image in the window and its size. The textures can be
// larger than the image
uniform vec2 imageOrigin;
uniform vec2 imageSize;
// The projection with which the molecules were rendered
uniform mat4 projection;
uniform float opacity;


vec3 decodeNormal(vec2 encoded) {
  vec2 v = encoded * 4.0 - 2.0;
  float f = dot(v, v);
  return vec3(v * sqrt(max(1.0 - f / 4.0, 0.0)), 1.0 - f / 2.0);
}

Fragment getFragment() {
  vec2 pixel = gl_FragCoord.xy - imageOrigin;
  float depth = texelFetch(depthTexture, ivec2(pixel), 0).r;
  if (depth == 0.0) {
    discard;
  }

  // The position at a distance of 1
  vec2 ndc = pixel / imageSize * 2.0 - 1.0;
  vec2 offset = vec2(projection[2][0], projection[2][1]);
  vec2 scale = vec2(projection[0][0], projection[1][1]);
  vec3 position = vec3((ndc + offset) / scale, -1.0);

  Fragment frag;
  frag.color = texelFetch(imageTexture, ivec2(pixel), 0) * opacity;
  frag.depth = depth;
  frag.gPosition = vec4(position * depthNear / depth, 1.0);
  frag.gNormal = vec4(decodeNormal(texelFetch(normalTexture, ivec2(pixel), 0).xy), 0.0);
  frag.disableLDR2HDR = true;
  frag.disableDepthNormalization = true;
  return frag;
}
