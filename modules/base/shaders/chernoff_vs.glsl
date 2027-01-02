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

layout(location = 0) in vec3 in_position;
layout(location = 1) in float in_faceWidth;
layout(location = 2) in float in_faceHeight;
layout(location = 3) in float in_eyeSize;
layout(location = 4) in float in_eyeSlant;
layout(location = 5) in float in_pupilSize;
layout(location = 6) in float in_browAngle;
layout(location = 7) in float in_mouthSmile;
layout(location = 8) in float in_mouthWidth;
layout(location = 9) in float in_noseSize;
layout(location = 10) in float in_color;

out Data {
  float faceWidth;
  float faceHeight;
  float eyeSize;
  float eyeSlant;
  float pupilSize;
  float browAngle;
  float mouthSmile;
  float mouthWidth;
  float noseSize;
  float color;
} out_data;

void main() {
    gl_Position = vec4(in_position, 1.0);
    out_data.faceWidth = in_faceWidth;
    out_data.faceHeight = in_faceHeight;
    out_data.eyeSize = in_eyeSize;
    out_data.eyeSlant = in_eyeSlant;
    out_data.pupilSize = in_pupilSize;
    out_data.browAngle = in_browAngle;
    out_data.mouthSmile = in_mouthSmile;
    out_data.mouthWidth = in_mouthWidth;
    out_data.noseSize = in_noseSize;
    out_data.color = in_color;
}
