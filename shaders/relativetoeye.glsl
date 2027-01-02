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

#ifndef _RELATIVETOEYE___GLSL_
#define _RELATIVETOEYE___GLSL_

/**
 * Returns `position - (eyeHigh + eyeLow)`, where `eyeHigh` and `eyeLow` are the high and
 * low parts of a reference position as created by the `openspace::relativeToEye` function.
 * The difference is accurate to single precision relative to the size of the difference,
 * even if the position and the reference position are much larger than the difference.
 * The `precise` qualifier prevents the compiler from evaluating `eyeHigh + eyeLow` first,
 * which would remove the low part.
 */
vec3 relativeToEye(vec3 position, vec3 eyeHigh, vec3 eyeLow) {
  precise vec3 high = position - eyeHigh;
  precise vec3 res = high - eyeLow;
  return res;
}

#endif // _RELATIVETOEYE___GLSL_
