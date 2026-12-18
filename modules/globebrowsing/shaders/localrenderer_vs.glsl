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

#version 460 core

#include "powerscaling/powerscaling_vs.glsl"
#include "tile.glsl"
#include "texturetilemapping.glsl"
#include "tileheight.glsl"
#include "tilevertexskirt.glsl"

#define nDepthMaps #{nDepthMaps}

layout(location = 1) in vec2 in_texCoords;

out Data {
  vec4 position;
  vec2 texCoords;
  float isSkirt;
  vec3 ellipsoidNormalCameraSpace;
  vec3 levelWeights;
  vec3 positionCameraSpace;
  vec3 posObjSpace;
  vec3 normalObjSpace;
#if USE_ACCURATE_NORMALS
  vec3 ellipsoidTangentThetaCameraSpace;
  vec3 ellipsoidTangentPhiCameraSpace;
#endif // USE_ACCURATE_NORMALS
#if USE_ECLIPSE_SHADOWS
  // World space position relative to the center of the globe
  vec3 positionWorldSpaceRelative;
#endif // USE_ECLIPSE_SHADOWS
#if SHADOW_MAPPING_ENABLED
  vec4 shadowCoords;
#endif // SHADOW_MAPPING_ENABLED
#if nDepthMaps > 0
  vec4 positionsLightspace[nDepthMaps];
#endif // nDepthMaps > 0
} out_data;

uniform mat4 inverseViewTransform;
// The world space position of the camera relative to the center of the globe
uniform vec3 cameraPositionWorldSpaceRelative;

#if SHADOW_MAPPING_ENABLED
  uniform mat4 shadowMatrix;
#endif // SHADOW_MAPPING_ENABLED

uniform mat4 projectionTransform;
// Input points in camera space
uniform vec3 p00;
uniform vec3 p10;
uniform vec3 p01;
uniform vec3 p11;
uniform vec3 patchNormalCameraSpace;
uniform float chunkMinHeight;
uniform float distanceScaleFactor;
uniform int chunkLevel;

#if nDepthMaps > 0
  // The light view projection matrices multiplied with the inverse view matrix
  uniform mat4 cameraToLightSpace[nDepthMaps];
#endif // nDepthMaps > 0


vec3 bilinearInterpolation(vec2 uv) {
  vec3 p0 = mix(p00, p10, uv.x);
  vec3 p1 = mix(p01, p11, uv.x);
  return mix(p0, p1, uv.y);
}


void main() {
  // Position in cameraspace
  vec3 p = bilinearInterpolation(in_texCoords);

  // Calculate desired level based on distance to the vertex on the ellipsoid
  // Before any heightmapping is done
  float distToVertexOnEllipsoid = length(p + patchNormalCameraSpace * chunkMinHeight);

  // use level weight for height sampling, and output to fragment shader
  float projectedScaleFactor = distanceScaleFactor / distToVertexOnEllipsoid;
  float desiredLevel = log2(projectedScaleFactor);
  float levelInterp = chunkLevel - desiredLevel;
  out_data.levelWeights = vec3(
    clamp(1.0 - levelInterp, 0.0, 1.0),
    clamp(levelInterp, 0.0, 1.0) - clamp(levelInterp - 1.0, 0.0, 1.0),
    clamp(levelInterp - 1.0, 0.0, 1.0)
  );

  // Get the height value and apply skirts
  float skirtLength = tileVertexSkirtLength();
  out_data.isSkirt = skirtLength > 0.0 ? 1.0 : 0.0;
  float height =
    tileHeightScaled(in_texCoords, out_data.levelWeights) - skirtLength *
    100.0;

  // Translate the point along normal
  p += patchNormalCameraSpace * height;

#if USE_ACCURATE_NORMALS
  // Calculate tangents
  out_data.ellipsoidTangentThetaCameraSpace = normalize(p10 - p00);
  out_data.ellipsoidTangentPhiCameraSpace = normalize(p01 - p00);
#endif // USE_ACCURATE_NORMALS

  // Write output
  out_data.texCoords = in_texCoords;
  out_data.position = z_normalization(projectionTransform * vec4(p, 1.0));
  gl_Position = out_data.position;
  out_data.ellipsoidNormalCameraSpace = patchNormalCameraSpace;
  out_data.positionCameraSpace = p;
  out_data.posObjSpace = vec3(inverseViewTransform * vec4(p, 1.0));

#if USE_ECLIPSE_SHADOWS
  // The absolute world space position is too large to be represented accurately by a
  // float, so the camera position relative to the globe is added to the rotated position
  out_data.positionWorldSpaceRelative =
    mat3(inverseViewTransform) * p + cameraPositionWorldSpaceRelative;
#endif // USE_ECLIPSE_SHADOWS

#if SHADOW_MAPPING_ENABLED
  out_data.shadowCoords = shadowMatrix * vec4(p, 1.0);
#endif // SHADOW_MAPPING_ENABLED

#if nDepthMaps > 0
  for (int idx = 0; idx < nDepthMaps; idx++) {
    out_data.positionsLightspace[idx] = cameraToLightSpace[idx] * vec4(p, 1.0);
  }
#endif // nDepthMaps > 0
}
