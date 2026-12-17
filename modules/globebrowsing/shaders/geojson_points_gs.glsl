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

#include "floatoperations.glsl"
#include "powerscaling/powerscalingmath.glsl"
#include "relativetoeye.glsl"

layout(points) in;
in Data {
  vec3 normal; // Point normals correspond to globe out direction, model space
  flat float dynamicHeight;
} in_data[];

layout(triangle_strip, max_vertices = 4) out;
out Data {
  vec4 positionViewSpace;
  vec2 texCoords;
  float screenSpaceDepth;
} out_data;

// General settings
// The model transform relative to the camera position
uniform mat4 modelTransform;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;
uniform mat4 viewTransform;
uniform mat4 projectionTransform;

uniform float heightOffset;
uniform bool useHeightMapData;

// Camera information
uniform vec3 cameraUp;
uniform vec3 cameraRight;
uniform vec3 cameraLookUp;

uniform float pointSize;
uniform float textureWidthFactor;

// If false, use the center
uniform bool useBottomAnchorPoint = true;

// Render mode
uniform int renderMode;
// OBS! Keep in sync with option property options
const int RenderOptionCameraDir = 0;
const int RenderOptionCameraPos = 1;
const int RenderOptionGlobeNormal = 2;
const int RenderOptionGlobeSurface = 3;

const vec2 Corners[4] = vec2[4](
  vec2(0.0, 0.0),
  vec2(1.0, 0.0),
  vec2(1.0, 1.0),
  vec2(0.0, 1.0)
);


void main() {
  vec3 modelPos = gl_in[0].gl_Position.xyz;
  vec4 pos = vec4(relativeToEye(modelPos, eyeHigh, eyeLow), 1.0);

  // Offset position based on height information
  if (length(modelPos) > 0) {
    vec3 outDirection = normalize(modelPos);
    float height =
      useHeightMapData ? in_data[0].dynamicHeight + heightOffset : heightOffset;
    pos += vec4(outDirection * height, 0.0);
  }
  // World coordinates relative to the camera
  pos = modelTransform * pos;
  vec3 worldNormal = normalize(mat3(modelTransform) * in_data[0].normal);

  // Set up and right directions based on render mode.
  // renderMode 0 is default
  vec3 right = cameraRight;
  vec3 up = cameraUp;
  vec3 cameraToPosDir = safeNormalize(-pos.xyz);

  // Update right and up based on render mode
  if (renderMode == RenderOptionCameraPos) {
    right = normalize(cross(cameraLookUp, cameraToPosDir));
    up = normalize(cross(cameraToPosDir, right));
  }
  else if (renderMode == RenderOptionGlobeNormal) {
    up = worldNormal;
    right = normalize(cross(up, cameraToPosDir));
  }
  else if (renderMode == RenderOptionGlobeSurface) {
    // Compute up to be orthogonal to globe normal and camera right direction
    up = normalize(cross(worldNormal, right));
    // Recompute right to be orthogonal to globe normal
    right = cross(up, worldNormal);
  }

  vec4 scaledRight = pointSize * vec4(right, 0.0) * 0.5;
  vec4 scaledUp = pointSize * vec4(up, 0.0) * 0.5;

  mat4 cameraViewProjection = projectionTransform * viewTransform;

  vec4 dposClip = cameraViewProjection * pos;
  vec4 scaledRightClip = textureWidthFactor * (cameraViewProjection * scaledRight);
  vec4 scaledUpClip = cameraViewProjection * scaledUp;

  // Place anchor point at the bottom
  vec4 bottomLeft = z_normalization(dposClip - scaledRightClip);
  vec4 bottomRight = z_normalization(dposClip + scaledRightClip);
  vec4 topRight = z_normalization(dposClip + 2 * scaledUpClip + scaledRightClip);
  vec4 topLeft = z_normalization(dposClip + 2 * scaledUpClip - scaledRightClip);

  if (!useBottomAnchorPoint) {
    // Place anchor point at the center
    bottomLeft = z_normalization(dposClip - scaledRightClip - scaledUpClip);
    bottomRight = z_normalization(dposClip + scaledRightClip - scaledUpClip);
    topRight = z_normalization(dposClip + scaledUpClip + scaledRightClip);
    topLeft = z_normalization(dposClip + scaledUpClip - scaledRightClip);
  }

  out_data.positionViewSpace = viewTransform * pos;

  // Build primitive. The depth has to be set per vertex as the billboard is not
  // necessarily parallel to the image plane, for example in fisheye rendering
  out_data.texCoords = Corners[0];
  out_data.screenSpaceDepth = bottomLeft.w;
  gl_Position = bottomLeft;
  EmitVertex();

  out_data.texCoords = Corners[1];
  out_data.screenSpaceDepth = bottomRight.w;
  gl_Position = bottomRight;
  EmitVertex();

  out_data.texCoords = Corners[3];
  out_data.screenSpaceDepth = topLeft.w;
  gl_Position = topLeft;
  EmitVertex();

  out_data.texCoords = Corners[2];
  out_data.screenSpaceDepth = topRight.w;
  gl_Position = topRight;
  EmitVertex();

  EndPrimitive();
}
