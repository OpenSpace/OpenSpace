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

#include "fragment.glsl"

in Data {
  vec4 color;
  float visibility;
  flat int isParticle;
  float depth;
} in_data;

uniform bool usingAdditiveBlending;
uniform float opacity;
uniform bool showParticles;
uniform float flowFadeFactor;
uniform vec3 flowColor;
uniform float flowOpacity;
uniform bool useFlowColor;


Fragment getFragment() {
  vec4 lineColor = in_data.color;

  // Apply flow color and blending during fading of particles
  if (in_data.isParticle != 0) {
    vec4 particleColor = vec4(
      useFlowColor ? flowColor : lineColor.rgb,
      flowOpacity
    ) * in_data.visibility;

    // Straight RGB interpolation can make transparent colors visible during the fade.
    // Weight the mix of the colors by opacity to prevent this
    float colorFade = smoothstep(0.1, 1.0, flowFadeFactor);
    float colorAlpha = mix(lineColor.a, particleColor.a, colorFade);
    lineColor.rgb = colorAlpha > 0.0
      ? mix(lineColor.rgb, particleColor.rgb, colorFade * particleColor.a / colorAlpha)
      : vec3(0.0);
    lineColor.a = mix(lineColor.a, particleColor.a, flowFadeFactor);
  }

  if (lineColor.a * opacity <= 0.0) {
    discard;
  }

  Fragment frag;
  frag.depth = in_data.depth;
  frag.color = lineColor;
  frag.color.a *= opacity;

  if (usingAdditiveBlending) {
    frag.blend = BlendModeAdditive;
  }
  frag.gPosition = vec4(0.0);
  frag.gNormal = vec4(0.0, 0.0, -1.0, 1.0);
  return frag;
}
