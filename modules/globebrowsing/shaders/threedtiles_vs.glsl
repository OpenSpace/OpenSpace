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

#version __CONTEXT__

layout(location = 0) in vec3 in_position;
layout(location = 1) in vec3 in_normal;
layout(location = 2) in vec2 in_texCoord;
layout(location = 3) in vec4 in_color;
layout(location = 4) in mat4 in_instanceTransform;

out Data {
  vec4 positionViewSpace;
  vec4 positionLightSpace;
  vec4 color;
  vec3 normal;
  vec2 texCoord;
  float depth;
} out_data;

// The transform from the primitive's vertex positions to view space. It is computed in
// double precision on the CPU so that the large offsets of the tiles cancel out
uniform mat4 modelViewTransform;
uniform mat4 projectionTransform;
uniform mat3 normalTransform;
// The transform from the primitive's vertex positions into the clip space of the shadow
// map, if there is one
uniform mat4 lightTransform;
uniform mat3 textureTransform;

uniform bool isInstanced;
uniform bool hasNormals;
uniform bool hasTexCoords;
uniform bool hasColors;


void main() {
  mat4 instance = isInstanced ? in_instanceTransform : mat4(1.0);
  vec4 position = instance * vec4(in_position, 1.0);

  out_data.positionViewSpace = modelViewTransform * position;
  out_data.positionLightSpace = lightTransform * position;
  out_data.color = hasColors ? in_color : vec4(1.0);
  // The instance transforms are rotations and (mostly uniform) scales, so the upper 3x3
  // part is sufficient for the normals
  out_data.normal =
    hasNormals ? normalize(normalTransform * (mat3(instance) * in_normal)) : vec3(0.0);

  if (hasTexCoords) {
    // The transform works in the glTF convention with the origin in the upper left
    // corner, but the textures are stored with the first row at the bottom
    vec2 uv = (textureTransform * vec3(in_texCoord, 1.0)).xy;
    out_data.texCoord = vec2(uv.x, 1.0 - uv.y);
  }
  else {
    out_data.texCoord = vec2(0.0);
  }

  gl_Position = projectionTransform * out_data.positionViewSpace;
  // Set z to 0 to disable the near and far plane, unique handling for perspective in
  // space that matches the other globe renderers
  gl_Position.z = 0.0;
  out_data.depth = gl_Position.w;
}
