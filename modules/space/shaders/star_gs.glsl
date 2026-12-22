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
#include "powerscaling/powerscalingmath.glsl"
#include "relativetoeye.glsl"

layout(points) in;
in Data {
  vec3 bvLumAbsMag;
  vec3 velocity;
  float speed;
  float otherData;
} in_data[];

layout(triangle_strip, max_vertices = 4) out;
out Data {
  flat float bv;
  flat vec3 velocity;
  flat float speed;
  flat float otherData;
  flat float screenSpaceDepth;
  vec3 position;
  vec2 texCoords;
} out_data;

uniform float magnitudeExponent;
uniform vec3 cameraUp;
uniform int sizeComposition;
uniform float lumCent;
uniform float radiusCent;
// The view-projection matrix for world space positions relative to the camera
uniform mat4 cameraViewProjectionMatrix;
// Transforms model space positions relative to the camera into world space positions
// relative to the camera
uniform mat4 modelMatrix;
uniform vec3 eyeHigh;
uniform vec3 eyeLow;

const float Parsec = 3.08567756E16;

// FRAGILE
// All of these values have to be synchronized with the values in the optionproperty
const int SizeCompositionOptionLumSizeDistanceModulus = 0;
const int SizeCompositionOptionAppBrightness = 1;
const int SizeCompositionOptionLumSize = 2;
const int SizeCompositionOptionLumSizeAbsMagnitude = 3;
const int SizeCompositionOptionLumSizeAppMagnitude = 4;

const float SunTemperature = 5800.0;
const float SunAbsMagnitude = 4.83;
const float SunRadius = 6.957E8; // meters


float bvToKelvin(float bv) {
  float tmp = 0.92 * bv;
  return 4600 * (1.0 / (tmp + 1.7) + 1.0 / (tmp + 0.62));
}

float scaleForApparentBrightness(float distanceToStar, float luminance) {
  // Working like Partiview
  float pSize = pow(10, 29.0 + magnitudeExponent);
  float luminosity = luminance * 10.0;
  // The luminosity is divided by the distance first as the product of the point size
  // and the luminosity can be too large to be represented as a float
  return pSize * (luminosity / distanceToStar);
}

float scaleForLuminositySize(float bv, float luminance, float absMagnitude) {
  float adjustedLum = luminance + 5E9;
  float L_over_Lsun = pow(2.51, SunAbsMagnitude - absMagnitude);
  float temperature = bvToKelvin(bv);
  float relativeTemperature = SunTemperature / temperature;
  float rStar = SunRadius * pow(relativeTemperature, 2.0) * sqrt(L_over_Lsun);
  return (lumCent * adjustedLum + (radiusCent * rStar)) * pow(10.0, magnitudeExponent);
}

float scaleForAbsoluteMagnitude(float absMagnitude) {
  return (-absMagnitude + 35) * pow(10.0, magnitudeExponent + 8.5);
}

float scaleForApparentMagnitude(float distanceToStarInMeters, float absMag) {
  float distanceToStarInParsecs = distanceToStarInMeters / Parsec;
  float appMag = absMag + 5.0 * (log(distanceToStarInParsecs / 10.0) / log(2.0));
  return (-appMag + 50.0) * pow(10.0, magnitudeExponent + 7.5);
}

float scaleForDistanceModulus(float absMag) {
  return exp((-30.623 - absMag) * 0.462) * pow(10.0, magnitudeExponent + 12.5) * 2000;
}


void main() {
  vec3 pos = gl_in[0].gl_Position.xyz;
  out_data.position = pos;
  // World space position relative to the camera
  vec3 position = (modelMatrix * vec4(relativeToEye(pos, eyeHigh, eyeLow), 1.0)).xyz;

  out_data.bv = in_data[0].bvLumAbsMag.x;
  out_data.velocity = in_data[0].velocity;
  out_data.speed = in_data[0].speed;
  out_data.otherData = in_data[0].otherData;

  float scaleMultiply = 1.0;

  if (sizeComposition == SizeCompositionOptionLumSizeDistanceModulus) {
    float absMagnitude = in_data[0].bvLumAbsMag.z;

    scaleMultiply = scaleForDistanceModulus(absMagnitude);
  }
  else if (sizeComposition == SizeCompositionOptionAppBrightness) {
    float luminance = in_data[0].bvLumAbsMag.y;

    scaleMultiply = scaleForApparentBrightness(safeLength(position), luminance);
  }
  else if (sizeComposition == SizeCompositionOptionLumSize) {
    float bv = in_data[0].bvLumAbsMag.x;
    float luminance = in_data[0].bvLumAbsMag.y;
    float absMagnitude = in_data[0].bvLumAbsMag.z;

    scaleMultiply = scaleForLuminositySize(bv, luminance, absMagnitude);
  }
  else if (sizeComposition == SizeCompositionOptionLumSizeAbsMagnitude) {
    float absMagnitude = in_data[0].bvLumAbsMag.z;

    scaleMultiply = scaleForAbsoluteMagnitude(absMagnitude);
  }
  else if (sizeComposition == SizeCompositionOptionLumSizeAppMagnitude) {
    float absMagnitude = in_data[0].bvLumAbsMag.z;

    scaleMultiply = scaleForApparentMagnitude(safeLength(position), absMagnitude);
  }

  // The normal is normalized first as the cross product with the large vector to the
  // star might not be representable as a float
  vec3 normal = safeNormalize(-position);
  vec3 newRight = normalize(cross(cameraUp, normal));
  vec3 newUp = normalize(cross(normal, newRight));
  vec3 scaledRight = scaleMultiply * newRight;
  vec3 scaledUp = scaleMultiply * newUp;

  vec4 lowerLeft = z_normalization(
    cameraViewProjectionMatrix * vec4(position - scaledRight - scaledUp, 1.0)
  );

  vec4 upperRight = z_normalization(
    cameraViewProjectionMatrix * vec4(position + scaledUp + scaledRight, 1.0)
  );

  vec4 lowerRight = z_normalization(
    cameraViewProjectionMatrix * vec4(position + scaledRight - scaledUp, 1.0)
  );

  vec4 upperLeft = z_normalization(
    cameraViewProjectionMatrix * vec4(position + scaledUp - scaledRight, 1.0)
  );

  out_data.screenSpaceDepth = lowerLeft.w;

  // Build primitive
  gl_Position = lowerLeft;
  out_data.texCoords = vec2(0.0, 0.0);
  EmitVertex();

  gl_Position = lowerRight;
  out_data.texCoords = vec2(1.0, 0.0);
  EmitVertex();

  gl_Position = upperLeft;
  out_data.texCoords = vec2(0.0, 1.0);
  EmitVertex();

  gl_Position = upperRight;
  out_data.texCoords = vec2(1.0, 1.0);
  EmitVertex();

  EndPrimitive();
}
