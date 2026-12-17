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

layout (location = 0) in vec3 in_vertexData; // 1: x, 2: y, 3: z
// 1: timeOffset / period, 2: fraction of a revolution at time 0,
// 3 & 4: 1 / period split into a high and low part
layout (location = 1) in vec4 in_orbitData;

out Data {
  flat float currentRevolutionFraction;
  flat float vertexRevolutionFraction;
} out_data;

// The current time split into a high and low part
uniform vec2 inGameTime;


void main() {
  float phase = in_orbitData.y;
  vec2 inversePeriod = in_orbitData.zw;

  // calculate nr of periods, get fractional part to know where the vertex closest to the
  // debris part is right now
  out_data.currentRevolutionFraction =
    fract(fractOfProduct(inGameTime, inversePeriod) + phase);

  // Same procedure for the current vertex
  out_data.vertexRevolutionFraction = in_orbitData.x;

  gl_Position = vec4(in_vertexData, 1.0);
}
