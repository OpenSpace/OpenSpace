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
  vec3 color;
} in_data[];

layout(triangle_strip, max_vertices = 4) out;
out Data {
  vec4 position;
  vec2 psfCoords;
  flat vec3 color;
  flat float screenSpaceDepth;
} out_data;

uniform vec3 eyePosition;
uniform vec3 cameraUp;
// The view-projection matrix for world space positions relative to the eye
uniform mat4 viewProjectionMatrix;
// Transforms model space positions relative to the eye into world space positions
// relative to the eye
uniform mat4 modelMatrix;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;

const float Parsec = 3.08567756E16;


void main() {
  out_data.position = gl_in[0].gl_Position;
  out_data.color = in_data[0].color;

  // World space position relative to the eye
  vec3 position = relativeToEye(out_data.position.xyz * 8.0, eyeHigh, eyeLow);
  vec3 dpos = (modelMatrix * vec4(position, 1.0)).xyz;

  // The normal is computed from the eye position in meters and the absolute world space
  // position in parsecs
  vec3 normal = safeNormalize(eyePosition - (dpos + eyePosition) / Parsec);
  vec3 newRight = normalize(cross(cameraUp, normal));
  vec3 newUp = cross(normal, newRight);
  vec3 scaledRight = 32.0 * Parsec * newRight;
  vec3 scaledUp = 32.0 * Parsec * newUp;

  vec4 bottomLeftVertex = z_normalization(
    (viewProjectionMatrix * vec4(dpos - scaledRight - scaledUp, 1.0)) / Parsec
  );

  out_data.screenSpaceDepth = bottomLeftVertex.w;

  vec4 topRightVertex = z_normalization(
    (viewProjectionMatrix * vec4(dpos + scaledUp + scaledRight, 1.0)) / Parsec
  );

  vec4 bottomRightVertex = z_normalization(
    (viewProjectionMatrix * vec4(dpos + scaledRight - scaledUp, 1.0)) / Parsec
  );
  vec4 topLeftVertex = z_normalization(
    (viewProjectionMatrix * vec4(dpos + scaledUp - scaledRight, 1.0)) / Parsec
  );

  // Build primitive
  gl_Position = topLeftVertex;
  out_data.psfCoords = vec2(-1.0, 1.0);
  EmitVertex();

  gl_Position = bottomLeftVertex;
  out_data.psfCoords = vec2(-1.0, -1.0);
  EmitVertex();

  gl_Position = topRightVertex;
  out_data.psfCoords = vec2(1.0, 1.0);
  EmitVertex();

  gl_Position = bottomRightVertex;
  out_data.psfCoords = vec2(1.0, -1.0);
  EmitVertex();

  EndPrimitive();
}
