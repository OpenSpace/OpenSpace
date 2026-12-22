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
#include "relativetoeye.glsl"

layout(location = 0) in vec2 in_position;
layout(location = 1) in vec2 in_texCoords;
layout(location = 2) in vec3 in_normal;

out Data {
  vec3 posObj;
  vec2 texCoords;
  vec3 normal;
  float screenSpaceDepth;
  vec4 shadowCoords;
} out_data;

uniform mat4 modelViewTransform;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;
uniform mat4 projectionTransform;

// ShadowMatrix is the matrix defined by:
// textureCoordsMatrix * projectionMatrix * combinedViewMatrix * modelMatrix
// where textureCoordsMatrix is just a scale and bias computation: [-1,1] to [0,1]
uniform mat4 shadowMatrix;


void main() {
  out_data.texCoords = in_texCoords;
  out_data.normal = mat3(projectionTransform * modelViewTransform) * in_normal;
  out_data.posObj = vec3(in_position, 0.0);

  vec3 position = relativeToEye(vec3(in_position, 0.0), eyeHigh, eyeLow);
  vec4 positionClipSpace =
    projectionTransform * (modelViewTransform * vec4(position, 1.0));

  out_data.shadowCoords = shadowMatrix * vec4(in_position, 0.0, 1.0);
  gl_Position = z_normalization(positionClipSpace);
  out_data.screenSpaceDepth = gl_Position.w;
}
