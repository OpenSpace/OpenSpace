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

layout (points) in;
layout (triangle_strip, max_vertices = 4) out;

in vec4 vs_featuresA[];
in vec4 vs_featuresB[];
in vec2 vs_featuresC[];

out vec2 uv;
out vec4 positionViewSpace;
out float screenSpaceDepth;
out vec4 gs_featuresA;
out vec4 gs_featuresB;
out vec2 gs_featuresC;

uniform mat4 modelViewTransform;
uniform mat4 projectionTransform;
uniform float baseSize;
uniform float scaleExponent;

    const vec2 Corners[4] = vec2[](
        vec2(-1.0, -1.0),
        vec2( 1.0, -1.0),
        vec2(-1.0,  1.0),
        vec2( 1.0,  1.0)
    );

void main() {
    vec4 centerViewPos = modelViewTransform * gl_in[0].gl_Position;
    float dist = length(centerViewPos.xyz);

    float size = baseSize / pow(max(dist * 0.0001, 0.1), scaleExponent);

    vec2 corners[4] = vec2[](
        vec2(-1.0, -1.0),
        vec2( 1.0, -1.0),
        vec2(-1.0,  1.0),
        vec2( 1.0,  1.0)
    );

    for (int i = 0; i < 4; ++i) {
        vec4 offsetViewPos = centerViewPos + vec4(Corners[i] * size, 0.0, 0.0);
        gl_Position = z_normalization(projectionTransform * offsetViewPos);
        out_data.positionViewSpace = offsetViewPos;
        out_data.screenSpaceDepth = gl_Position.w;
        out_data.uv = corners[i];
        out_data.faceWidth = in_data[].faceWidth;
        out_data.faceHeight = in_data[].faceHeight;
        out_data.eyeSize = in_data[].eyeSize;
        out_data.eyeSlant = in_data[].eyeSlant;
        out_data.pupilSize = in_data[].pupilSize;
        out_data.browAngle = in_data[].browAngle;
        out_data.mouthSmile = in_data[].mouthSmile;
        out_data.mouthWidth = in_data[].mouthWidth;
        out_data.noseSize = in_data[].noseSize;
        out_data.color = in_data[].color;
        EmitVertex();
    }
    EndPrimitive();
}
