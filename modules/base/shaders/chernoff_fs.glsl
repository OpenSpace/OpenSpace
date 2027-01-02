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

in vec2 uv;
in vec4 positionViewSpace;
in float screenSpaceDepth;
in vec4 gs_featuresA; // faceW, faceH, eyeSize, eyeSlant
in vec4 gs_featuresB; // pupil, brow, smile, mouthW
in vec2 gs_featuresC; // nose, colorVal

uniform float opacity;

float sdfEllipse(vec2 p, vec2 r) {
    float k0 = length(p / r);
    float k1 = length(p / (r * r));
    return k0 * (k0 - 1.0) / k1;
}

float sdfSegment(vec2 p, vec2 a, vec2 b) {
    vec2 pa = p - a, ba = b - a;
    float h = clamp(dot(pa, ba) / dot(ba, ba), 0.0, 1.0);
    return length(pa - ba * h);
}

float sdfArc(vec2 p, float r, float ap, float stroke) {
    float angle = atan(p.x, p.y);
    if (abs(angle) < ap) {
        return abs(length(p) - r) - stroke;
    }
    vec2 endL = vec2(-sin(ap), cos(ap)) * r;
    vec2 endR = vec2(sin(ap), cos(ap)) * r;
    return min(length(p - endL), length(p - endR)) - stroke;
}

vec3 getChernoffColor(float t) {
    // Perceptually smooth ocean colormap (deep blue to turquoise to warm gold)
    vec3 c0 = vec3(0.08, 0.22, 0.58);
    vec3 c1 = vec3(0.12, 0.65, 0.62);
    vec3 c2 = vec3(0.85, 0.72, 0.18);
    if (t < 0.5) {
        return mix(c0, c1, t * 2.0);
    }
    else {
        return mix(c1, c2, (t - 0.5) * 2.0);
    }
}

Fragment getFragment() {
    float f_faceW    = mix(0.65, 0.95, gs_featuresA.x);
    float f_faceH    = mix(0.70, 0.98, gs_featuresA.y);
    float f_eyeSize  = mix(0.06, 0.16, gs_featuresA.z);
    float f_eyeSlant = mix(-0.35, 0.35, gs_featuresA.w);
    float f_pupil    = mix(0.25, 0.70, gs_featuresB.x);
    float f_brow     = mix(-0.45, 0.45, gs_featuresB.y);
    float f_smile    = mix(-0.55, 0.55, gs_featuresB.z);
    float f_mouthW   = mix(0.18, 0.45, gs_featuresB.w);
    float f_nose     = mix(0.06, 0.22, gs_featuresC.x);
    float f_color    = gs_featuresC.y;

    vec2 headRadius = vec2(f_faceW, f_faceH);
    float dHead = sdfEllipse(uv, headRadius);

    if (dHead > 0.01) {
        discard;
    }

    vec3 faceBaseColor = getChernoffColor(f_color);
    vec3 strokeColor = vec3(0.08, 0.08, 0.12);

    vec3 col = faceBaseColor;
    float borderFactor = smoothstep(0.0, -0.02, dHead);
    col = mix(strokeColor, col, borderFactor);

    vec2 eyeCenterL = vec2(-0.32 * f_faceW, 0.18 * f_faceH);
    vec2 eyeCenterR = vec2( 0.32 * f_faceW, 0.18 * f_faceH);

    // Left eye
    vec2 pEyeL = uv - eyeCenterL;
    float cosSlant = cos(f_eyeSlant);
    float sinSlant = sin(f_eyeSlant);
    vec2 pEyeL_rot = vec2(
        pEyeL.x * cosSlant - pEyeL.y * sinSlant,
        pEyeL.x * sinSlant + pEyeL.y * cosSlant
    );
    float dEyeL = sdfEllipse(pEyeL_rot, vec2(f_eyeSize * 1.3, f_eyeSize));
    float dPupilL = length(pEyeL_rot) - (f_eyeSize * f_pupil);

    // Right eye
    vec2 pEyeR = uv - eyeCenterR;
    vec2 pEyeR_rot = vec2(
        pEyeR.x * cosSlant + pEyeR.y * sinSlant,
        -pEyeR.x * sinSlant + pEyeR.y * cosSlant
    );
    float dEyeR = sdfEllipse(pEyeR_rot, vec2(f_eyeSize * 1.3, f_eyeSize));
    float dPupilR = length(pEyeR_rot) - (f_eyeSize * f_pupil);

    if (dEyeL < 0.0 || dEyeR < 0.0) {
        col = vec3(1.0, 1.0, 1.0);
        if (dEyeL > -0.012 || dEyeR > -0.012) {
            col = strokeColor;
        }
        if (dPupilL < 0.0 || dPupilR < 0.0) {
            col = strokeColor;
        }
    }

    vec2 browL_Start = eyeCenterL + vec2(-f_eyeSize * 1.2, f_eyeSize * 1.3 + f_brow * 0.1);
    vec2 browL_End   = eyeCenterL + vec2( f_eyeSize * 1.2, f_eyeSize * 1.3 - f_brow * 0.1);
    float dBrowL = sdfSegment(uv, browL_Start, browL_End) - 0.022;

    vec2 browR_Start = eyeCenterR + vec2(-f_eyeSize * 1.2, f_eyeSize * 1.3 - f_brow * 0.1);
    vec2 browR_End   = eyeCenterR + vec2( f_eyeSize * 1.2, f_eyeSize * 1.3 + f_brow * 0.1);
    float dBrowR = sdfSegment(uv, browR_Start, browR_End) - 0.022;

    if (dBrowL < 0.0 || dBrowR < 0.0) {
        col = strokeColor;
    }

    vec2 noseTop = vec2(0.0, 0.05);
    vec2 noseBottom = vec2(0.0, -f_nose);
    float dNoseV = sdfSegment(uv, noseTop, noseBottom) - 0.018;
    float dNoseH = sdfSegment(
        uv,
        noseBottom - vec2(f_nose * 0.5, 0.0),
        noseBottom + vec2(f_nose * 0.5, 0.0)
    ) - 0.018;
    if (dNoseV < 0.0 || dNoseH < 0.0) {
        col = strokeColor;
    }

    vec2 mouthCenter = vec2(0.0, -0.32 * f_faceH);
    float dMouth = 1.0;
    if (abs(f_smile) < 0.05) {
        dMouth = sdfSegment(
            uv,
            mouthCenter - vec2(f_mouthW, 0.0),
            mouthCenter + vec2(f_mouthW, 0.0)
        ) - 0.02;
    }
    else {
        float radius = f_mouthW * 1.2;
        float curvatureSign = sign(f_smile);
        vec2 arcCenter = mouthCenter + vec2(0.0, -curvatureSign * (radius - abs(f_smile) * 0.25));
        vec2 pArc = uv - arcCenter;
        pArc.y *= curvatureSign;
        dMouth = sdfArc(pArc, radius, 0.65, 0.018);
    }
    if (dMouth < 0.0) {
        col = strokeColor;
    }

    Fragment frag;
    frag.color = vec4(col, opacity);
    frag.depth = screenSpaceDepth;
    frag.gPosition = positionViewSpace;
    frag.gNormal = vec4(0.0, 0.0, 0.0, 1.0);
    return frag;
}