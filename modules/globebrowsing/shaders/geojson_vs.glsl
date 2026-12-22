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

#include "powerscaling/powerscalingmath.glsl"
#include "relativetoeye.glsl"

layout(location = 0) in vec3 in_position;
layout(location = 1) in vec3 in_normal;
layout(location = 2) in float in_height;

out Data {
  vec4 positionViewSpace;
  vec3 normal;
  float depth;
} out_data;

// The model transform relative to the camera position
uniform mat4 modelTransform;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;
uniform mat4 viewTransform;
uniform mat4 projectionTransform;
uniform mat3 normalTransform;

uniform float heightOffset;
uniform bool useHeightMapData;


void main() {
  vec4 modelPos = vec4(relativeToEye(in_position, eyeHigh, eyeLow), 1.0);

  // Offset model pos based on height info
  if (length(in_position) > 0.0) {
    vec3 outDirection = normalize(in_position);
    float height = useHeightMapData ? in_height + heightOffset : heightOffset;
    modelPos += vec4(outDirection * height, 0.0);
  }

  out_data.positionViewSpace = viewTransform * (modelTransform * modelPos);
  out_data.normal = normalize(normalTransform * in_normal);
  gl_Position = z_normalization(projectionTransform * out_data.positionViewSpace);
  out_data.depth = gl_Position.w;
}
