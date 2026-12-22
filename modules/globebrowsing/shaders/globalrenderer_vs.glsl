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


// Only the linear part of the model transform is used
uniform mat4 modelTransform;

#if SHADOW_MAPPING_ENABLED
  uniform mat4 shadowMatrix;
#endif // SHADOW_MAPPING_ENABLED

uniform mat4 modelViewProjectionTransform;
uniform mat4 modelViewTransform;
uniform vec3 radiiSquared;

uniform vec2 minLatLon;
uniform vec2 lonLatScalingFactor;
uniform vec3 cameraPosition;
uniform float chunkMinHeight;

uniform float distanceScaleFactor;
uniform int chunkLevel;

#if nDepthMaps > 0
  // The light view projection matrices multiplied with the inverse view matrix
  uniform mat4 cameraToLightSpace[nDepthMaps];
#endif // nDepthMaps > 0


struct PositionNormalPair {
  vec3 position;
  vec3 normal;
};

PositionNormalPair globalInterpolation(vec2 uv) {
  vec2 lonlat = lonLatScalingFactor * uv + minLatLon;

  // geodetic surface normal
  float cosLat = cos(lonlat.y);
  vec3 normal = vec3(cosLat * cos(lonlat.x), cosLat * sin(lonlat.x), sin(lonlat.y));
  vec3 k = radiiSquared * normal;
  float gamma = sqrt(dot(k, normal));

  PositionNormalPair result;
  result.position = k / gamma;
  result.normal = normal;
  return result;
}


void main() {
  PositionNormalPair pair = globalInterpolation(in_texCoords);
  float distToVertexOnEllipsoid =
    length((pair.normal * chunkMinHeight + pair.position) - cameraPosition);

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
    tileHeight(in_texCoords, out_data.levelWeights) - skirtLength;

#if USE_ACCURATE_NORMALS
  // Calculate tangents
  // TileDelta is a step length (epsilon). Should be small enough for accuracy but not
  // Too small for precision. 1 / 512 is good.
  const float TileDelta = 1.0 / 512.0;
  PositionNormalPair pair10 = globalInterpolation(
    vec2(1.0, 0.0) * TileDelta + in_texCoords
  );
  PositionNormalPair pair01 = globalInterpolation(
    vec2(0.0, 1.0) * TileDelta + in_texCoords
  );
  vec3 ellipsoidTangentTheta = normalize(pair10.position - pair.position);
  vec3 ellipsoidTangentPhi = normalize(pair01.position - pair.position);
  out_data.ellipsoidTangentThetaCameraSpace =
    mat3(modelViewTransform) * ellipsoidTangentTheta;
  out_data.ellipsoidTangentPhiCameraSpace =
    mat3(modelViewTransform) * ellipsoidTangentPhi;
#endif // USE_ACCURATE_NORMALS

  // Add the height in the direction of the normal
  pair.position = pair.normal * height + pair.position;
  vec4 positionClippingSpace = modelViewProjectionTransform * vec4(pair.position, 1.0);

  // Write output
  out_data.texCoords = in_texCoords;
  out_data.position = z_normalization(positionClippingSpace);
  gl_Position = out_data.position;
  out_data.ellipsoidNormalCameraSpace = mat3(modelViewTransform) * pair.normal;
  out_data.positionCameraSpace = vec3(modelViewTransform * vec4(pair.position, 1.0));
  out_data.posObjSpace = pair.position;
  out_data.normalObjSpace = pair.normal;

#if USE_ECLIPSE_SHADOWS
  // Ignoring the translation results in a world space position relative to the globe
  out_data.positionWorldSpaceRelative = mat3(modelTransform) * pair.position;
#endif // USE_ECLIPSE_SHADOWS

#if SHADOW_MAPPING_ENABLED
  out_data.shadowCoords = shadowMatrix * vec4(pair.position, 1.0);
#endif // SHADOW_MAPPING_ENABLED

#if nDepthMaps > 0
  for (int idx = 0; idx < nDepthMaps; idx++) {
    out_data.positionsLightspace[idx] =
      cameraToLightSpace[idx] * vec4(out_data.positionCameraSpace, 1.0);
  }
#endif // nDepthMaps > 0
}
