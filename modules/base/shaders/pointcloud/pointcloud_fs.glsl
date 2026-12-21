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
  flat int textureLayer;
  flat float colorParameter;
  flat vec3 pointColor;
  vec2 texCoords;
  flat float screenSpaceDepth;
  flat vec4 positionViewSpace;
  flat vec3 velocity;
} in_data;

uniform float opacity;
uniform vec3 color;

uniform bool usePointColor;

uniform vec4 nanColor = vec4(0.5);
uniform bool useNanColor = true;

uniform vec4 aboveRangeColor;
uniform bool useAboveRangeColor;

uniform vec4 belowRangeColor;
uniform bool useBelowRangeColor;

uniform bool hasSpriteTexture;
uniform sampler2DArray spriteTexture;
uniform bool useTextureAlpha;

uniform bool useColorMap;
uniform sampler1D colorMapTexture;
uniform float cmapRangeMin;
uniform float cmapRangeMax;
uniform bool hideOutsideRange;
uniform bool enableOutline;
uniform vec3 outlineColor;
uniform float outlineWeight;

uniform float fadeInValue;

uniform bool useCmapOutline;
uniform int outlineStyle;

const int OutlineStyleRound = 0;
const int OutlineStyleSquare = 1;
const int OutlineStyleBottom = 2;


vec4 sampleColorMap(float dataValue) {
  if (useNanColor && isnan(dataValue)) {
    return nanColor;
  }

  bool isOutside = dataValue < cmapRangeMin || dataValue > cmapRangeMax;
  if (isnan(dataValue) || (hideOutsideRange && isOutside)) {
    discard;
  }

  if (useBelowRangeColor && dataValue < cmapRangeMin) {
    return belowRangeColor;
  }

  if (useAboveRangeColor && dataValue > cmapRangeMax) {
    return aboveRangeColor;
  }

  float t = (dataValue - cmapRangeMin) / (cmapRangeMax - cmapRangeMin);
  t = clamp(t, 0.0, 1.0);
  return texture(colorMapTexture, t);
}


Fragment getFragment() {
  if (fadeInValue == 0.0 || opacity == 0.0) {
    discard;
  }

  // Moving the origin to the center and calculating the length
  vec2 centeredTexCoords = (in_data.texCoords - vec2(0.5)) * 2.0;
  float lengthFromCenter = length(centeredTexCoords);

  bool shouldBeRound = (!hasSpriteTexture && !enableOutline) ||
    (enableOutline && outlineStyle == OutlineStyleRound);

  if (shouldBeRound && (lengthFromCenter > 1.0)) {
    discard;
  }

  vec4 fullColor = vec4(color, 1.0);
  vec4 cmapColor = vec4(1.0);
  if (usePointColor) {
    // Per-point RGB color from the dataset takes priority over the color map and the
    // fixed color
    fullColor = vec4(in_data.pointColor, 1.0);
  }
  else if (useColorMap) {
    cmapColor = sampleColorMap(in_data.colorParameter);
    if (!useCmapOutline) {
      fullColor = cmapColor;
    }
  }

  if (hasSpriteTexture) {
    vec4 texColor = texture(spriteTexture, vec3(in_data.texCoords, in_data.textureLayer));
    fullColor *= useTextureAlpha ? texColor : vec4(texColor.rgb, 1.0);
  }

  // Border
  if (enableOutline) {
    bool pixelIsOutline = false;
    if (outlineStyle == OutlineStyleRound) {
      pixelIsOutline = lengthFromCenter > (1.0 - outlineWeight);
    }
    else if (outlineStyle == OutlineStyleSquare) {
      bool isOutsideY = abs(centeredTexCoords.y) > (1.0 - outlineWeight);
      bool isOutsideX = abs(centeredTexCoords.x) > (1.0 - outlineWeight);
      pixelIsOutline = isOutsideY || isOutsideX;
    }
    else if (outlineStyle == OutlineStyleBottom) {
      pixelIsOutline = in_data.texCoords.y < 0.5 * outlineWeight;
    }

    if (pixelIsOutline) {
      fullColor = useColorMap && useCmapOutline ? cmapColor : vec4(outlineColor, 1.0);
    }
  }

  Fragment frag;
  frag.color = fullColor;
  frag.color.a *= opacity * fadeInValue;
  frag.depth = in_data.screenSpaceDepth;
  frag.gPosition = in_data.positionViewSpace;
  frag.gNormal = vec4(0.0, 0.0, 0.0, 1.0);
  return frag;
}
