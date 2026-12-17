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

layout(location = 0) in vec4 in_position;

out Data {
  vec3 modelPosition;
  vec4 viewPosition;
} out_data;

uniform mat4 projectionTransform;
uniform mat4 modelViewTransform;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;


void main() {
  // The bounding box vertices are provided with a w component of 1
  vec3 position = relativeToEye(in_position.xyz, eyeHigh, eyeLow);
  out_data.viewPosition = modelViewTransform * vec4(position, 1.0);
  out_data.modelPosition = in_position.xyz;
  gl_Position = z_normalization(projectionTransform * out_data.viewPosition);
}
