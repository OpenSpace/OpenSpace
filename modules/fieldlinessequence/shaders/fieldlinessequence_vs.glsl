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

// Should be provided in meters
layout(location = 0) in vec3 in_position;
// The extra value used to color lines
layout(location = 1) in float in_color;
// The extra value used to mask out parts of lines
layout(location = 2) in float in_masking;

out Data {
  vec4 color;
  float depth;
} out_data;

uniform mat4 modelViewProjection;
uniform float lineOpacity;

// Uniform color
uniform vec3 uniformColor;

// Color by quantity
uniform int colorMethod;
uniform sampler1D transferFunction;
uniform vec2 selectedColorRange;

// Animated Flow
uniform bool showParticles;
uniform float flowOpacity;
uniform vec3 flowColor;
uniform bool useFlowColor;
uniform int particleSize;
uniform int particleSpeed;
uniform int particleSpacing;
uniform double time;

// Masking / Filter by value
uniform bool usingMasking;
uniform vec2 maskingRange;

// Spatial filter
uniform bool usingDomain;
uniform vec2 domainLimX;
uniform vec2 domainLimY;
uniform vec2 domainLimZ;
uniform vec2 domainLimR;

// These should correspond to the enum 'ColorMethod' in renderablefieldlinesequence.cpp
const int ColorMethodUniformColor = 0;
const int ColorMethodColorByQuantity = 1;


vec4 transferFunctionColor() {
  // Remap the color scalar to a [0,1] range
  float lookUpVal = (in_color - selectedColorRange.x) /
                    (selectedColorRange.y - selectedColorRange.x);
  return texture(transferFunction, lookUpVal);
}

bool isPartOfParticle(double time, int vertexId, int particleSize, int particleSpeed,
                      int particleSpacing)
{
  int modulusResult = int(double(particleSpeed) * time + vertexId) % particleSpacing;
  return modulusResult > 0 && modulusResult <= particleSize;
}


void main() {
  bool hasColor = true;

  if (usingMasking && (in_masking < maskingRange.x || in_masking > maskingRange.y)) {
    hasColor = false;
  }

  if (usingDomain && hasColor) {
    float radius = length(in_position);
    vec3 lowerLimit = vec3(domainLimX.x, domainLimY.x, domainLimZ.x);
    vec3 upperLimit = vec3(domainLimX.y, domainLimY.y, domainLimZ.y);
    // If position is outside of domain
    if (any(lessThan(in_position, lowerLimit)) ||
        any(greaterThan(in_position, upperLimit)) ||
        radius < domainLimR.x || radius > domainLimR.y)
    {
      hasColor = false;
    }
  }

  if (hasColor) {
    bool isParticle = showParticles &&
      isPartOfParticle(time, gl_VertexID, particleSize, particleSpeed, particleSpacing);

    vec4 lineColor = vec4(uniformColor, lineOpacity);

    if (colorMethod == ColorMethodColorByQuantity) {
      vec4 quantityColor = transferFunctionColor();
      lineColor = vec4(quantityColor.rgb, lineColor.a * quantityColor.a);
    }

    out_data.color = lineColor;

    vec4 particleColor = lineColor;

    if (isParticle && useFlowColor) {
      particleColor = vec4(flowColor, flowOpacity);
    }
    else {
      particleColor.a = flowOpacity;
    }

    if (isParticle) {
      // The particle color is blended with the line color based on the particle's alpha
      out_data.color = vec4(
        particleColor.rgb * particleColor.a + lineColor.rgb * (1.0 - particleColor.a),
        particleColor.a + lineColor.a * (1.0 - particleColor.a)
      );
    }
  }
  else {
    out_data.color = vec4(0.0);
  }

  vec4 positionClipSpace = modelViewProjection * vec4(in_position, 1.0);
  gl_Position = z_normalization(positionClipSpace);
  out_data.depth = gl_Position.w;
}
