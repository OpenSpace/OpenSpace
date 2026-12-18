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

#ifndef _FLOATOPERATIONS___GLSL_
#define _FLOATOPERATIONS___GLSL_

#include "depth.glsl"

/**
 * Convert a positive distance along the view axis to a reversed depth in (0, 1], suitable
 * for depth buffer storage. Closer fragments get larger values, and the relative
 * precision is the same at all distances.
 * Note: This needs to be a monotonic function, so that the value can still be used for
 * depth comparison.
 */
float normalizeFloat(float value) {
  return depthNear / max(value, depthNear);
}

float denormalizeFloat(float value) {
  return min(depthNear / max(value, MinReversedDepth), MaxViewDistance);
}

/**
 * Compute the length of a vector. Supporting huge vectors, where the square of any of the
 * components is too large to be represented as a float.
 */
float safeLength(vec4 v) {
  float m = max(max(max(abs(v.x), abs(v.y)), abs(v.z)), abs(v.w));
  return m > 0.0 ? length(v / m) * m : 0.0;
}

float safeLength(vec3 v) {
  return safeLength(vec4(v, 0.0));
}

float safeLength(vec2 v) {
  return safeLength(vec4(v, 0.0, 0.0));
}

/**
 * Normalize a vector. Supporting huge vectors, where the square of any of the components
 * is too large to be represented as a float.
 */
vec3 safeNormalize(vec3 v) {
  float m = max(max(abs(v.x), abs(v.y)), abs(v.z));
  return normalize(v / m);
}

/**
 * Compute the fractional part of the product `a * b`, where both values are given as the
 * unevaluated sum of a high and a low part (`x` and `y`). The result has almost single
 * precision accuracy as long as the product is smaller than 2^24, even if the product
 * itself can not be represented accurately in a float.
 */
float fractOfProduct(vec2 a, vec2 b) {
  // The product of the high parts and its exact rounding error
  precise float high = a.x * b.x;
  precise float error = fma(a.x, b.x, -high);
  // The product of the two low parts is too small to contribute
  precise float low = error + a.x * b.y + a.y * b.x;
  precise float res = fract(fract(high) + low);
  return res;
}

#endif // _FLOATOPERATIONS___GLSL_
