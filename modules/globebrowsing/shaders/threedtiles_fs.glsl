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
  vec4 positionLightSpace;
  vec4 color;
  vec3 normal;
  vec2 texCoord;
  float depth;
} in_data;

uniform vec4 baseColorFactor;
uniform vec3 emissiveFactor;
uniform bool hasBaseColorTexture;
uniform sampler2D baseColorTexture;
// 0: Opaque, 1: Mask, 2: Blend
uniform int alphaMode;
uniform float alphaCutoff;
uniform bool isUnlit;
uniform bool isPointCloud;
uniform bool hasNormals;
uniform float opacity;

uniform bool performShading;
uniform vec3 lightDirectionViewSpace;
uniform float ambientIntensity;

uniform bool hasShadowMap;
uniform sampler2D shadowMap;

const int AlphaModeMask = 1;
const int AlphaModeBlend = 2;
const float ShadowBias = 0.0015;


// Returns the fraction of the fragment that is lit by the light source
float shadowFactor() {
  vec4 pls = in_data.positionLightSpace;
  vec3 coords = 0.5 + 0.5 * pls.xyz / pls.w;
  if (any(lessThan(coords, vec3(0.0))) || any(greaterThan(coords, vec3(1.0)))) {
    return 1.0;
  }

  vec2 texelSize = 1.0 / textureSize(shadowMap, 0);
  float lit = 0.0;
  for (int x = -1; x <= 1; x++) {
    for (int y = -1; y <= 1; y++) {
      float depth = texture(shadowMap, coords.xy + vec2(x, y) * texelSize).r;
      lit += float(depth >= coords.z - ShadowBias);
    }
  }
  return lit / 9.0;
}


Fragment getFragment() {
  Fragment frag;

  vec4 color = baseColorFactor * in_data.color;
  if (hasBaseColorTexture) {
    color *= texture(baseColorTexture, in_data.texCoord);
  }

  if (alphaMode == AlphaModeMask) {
    if (color.a < alphaCutoff) {
      discard;
    }
    color.a = 1.0;
  }
  else if (alphaMode != AlphaModeBlend) {
    color.a = 1.0;
  }

  vec3 normal = vec3(0.0, 0.0, 1.0);
  if (hasNormals) {
    normal = normalize(in_data.normal);
    if (!gl_FrontFacing) {
      // Only double sided materials render back faces
      normal = -normal;
    }
  }
  else if (!isPointCloud) {
    // Flat shading using the screen-space derivatives of the position. The result
    // always faces the camera
    vec3 p = in_data.positionViewSpace.xyz;
    normal = normalize(cross(dFdx(p), dFdy(p)));
  }

  bool shade = performShading && !isUnlit && (hasNormals || !isPointCloud);
  if (shade) {
    float diffuse = max(dot(normal, lightDirectionViewSpace), 0.0);
    if (hasShadowMap) {
      diffuse *= shadowFactor();
    }
    color.rgb *= ambientIntensity + (1.0 - ambientIntensity) * diffuse;
  }
  color.rgb += emissiveFactor;

  frag.color = vec4(color.rgb, color.a * opacity);
  frag.depth = in_data.depth;
  frag.gPosition = in_data.positionViewSpace;
  frag.gNormal = shade ? vec4(normal, 0.0) : vec4(0.0, 0.0, 0.0, 1.0);
  return frag;
}
