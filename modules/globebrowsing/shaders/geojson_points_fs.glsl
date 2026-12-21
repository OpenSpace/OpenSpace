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

in Data {
  vec4 positionViewSpace;
  vec2 texCoords;
  float screenSpaceDepth;
  flat vec4 color;
} in_data;

uniform sampler2D pointTexture;

// Scale of the depth, to draw the points in front of the globe's coarser terrain mesh
// (see SurfaceDepthOffset in GeoJsonManager)
uniform float depthScale;

// Can be used to preserve the whites in a point texture
const bool PreserveWhite = true;


Fragment getFragment() {
  Fragment frag;

  frag.color = texture(pointTexture, in_data.texCoords);
  if (!PreserveWhite || frag.color.r * frag.color.g * frag.color.b < 0.95) {
    frag.color.rgb *= in_data.color.rgb;
  }
  frag.color.a *= in_data.color.a;

  if (frag.color.a < 0.01) {
    discard;
  }

  frag.depth = in_data.screenSpaceDepth * depthScale;
  frag.gPosition = in_data.positionViewSpace;
  frag.gNormal = vec4(0.0, 0.0, 0.0, 1.0);
  return frag;
}
