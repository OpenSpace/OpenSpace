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

#include "geojson_drawdata.glsl"

layout(location = 0) in vec3 in_position;
layout(location = 2) in float in_height;

out Data {
  vec4 positionViewSpace;
  float depth;
  flat vec4 color;
  flat uint flags;
} out_data;

uniform dmat4 modelTransform;
uniform dmat4 viewTransform;
uniform dmat4 projectionTransform;


void main() {
  DrawElement element = drawElements[baseDrawId + gl_DrawID];

  // Offset model pos based on height info
  dvec4 modelPos = offsetByHeight(in_position, in_height, element);

  out_data.positionViewSpace = vec4(viewTransform * modelTransform * modelPos);
  out_data.color = element.color;
  out_data.flags = element.flags;
  gl_Position = z_normalization(vec4(projectionTransform * out_data.positionViewSpace));
  out_data.depth = gl_Position.w;
}
