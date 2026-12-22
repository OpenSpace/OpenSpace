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
#include "relativetoeye.glsl"
#include "powerscaling/powerscalingmath.glsl"

layout(location = 0) in vec3 in_position;
// 1: timeOffset / period, 2: fraction of a revolution at time 0,
// 3 & 4: 1 / period split into a high and low part
layout(location = 1) in vec4 in_orbitData;

out Data {
  vec4 viewSpacePosition;
  float viewSpaceDepth;
  float periodFraction;
  float offsetPeriods;
} out_data;

uniform mat4 modelViewTransform;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;
uniform mat4 projectionTransform;
// The current time split into a high and low part
uniform vec2 inGameTime;


void main() {
  // The way the position and trail fade is calculated is:
  // By using inGameTime, epoch and period of this orbit, we get how many revolutions it
  // has done since epoch. The fract of that, is how far into a revolution it has traveled
  // since epoch. Similarly we do the same but for this vertex, but calculating
  // offsetPeriods. In the fragment shader the difference between periodFraction_f and
  // offsetPeriods is calculated to know how much to fade that specific fragment.
  float phase = in_orbitData.y;
  vec2 inversePeriod = in_orbitData.zw;

  // Calculate nr of periods, get fractional part to know where the vertex closest to the
  // debris part is right now
  out_data.periodFraction = fract(fractOfProduct(inGameTime, inversePeriod) + phase);

  out_data.offsetPeriods = in_orbitData.x;
  vec3 position = relativeToEye(in_position, eyeHigh, eyeLow);
  out_data.viewSpacePosition = modelViewTransform * vec4(position, 1.0);
  gl_Position = z_normalization(projectionTransform * out_data.viewSpacePosition);
  out_data.viewSpaceDepth = gl_Position.w;
}
