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
#include "geojson_drawdata.glsl"

// Expands each line segment into a screen-space quad, with the line width taken from
// the per-draw data. Replaces fixed-function glLineWidth, which cannot vary within a
// multidraw call (and whose width range is implementation-defined)

layout(lines) in;
in Data {
  vec4 positionViewSpace;
  flat int drawIndex;
} in_data[];

layout(triangle_strip, max_vertices = 4) out;
out Data {
  vec4 positionViewSpace;
  flat vec4 color;
  // Signed distance from the line's center line, in pixels, for anti-aliasing. The ends
  // of the quad have different w, so a distance on the screen needs noperspective
  noperspective float acrossLine;
  flat float halfWidth;
  float depth;
} out_data;

uniform dmat4 projectionTransform;
uniform vec2 resolution; // size of the current viewport in pixels

// Segments shorter than this (in pixels) have no usable direction
const float MinSegmentLength = 0.0001;

// Limits the part of the segment that is kept to where the signed distance to a plane,
// given at both ends of the segment, is not negative. The kept part is empty if its start
// is larger than its end
void clipToPlane(float dist0, float dist1, inout float start, inout float end) {
  if (dist0 < 0.0 && dist1 < 0.0) {
    start = 1.0;
    end = 0.0;
  }
  else if (dist0 < 0.0) {
    start = max(start, dist0 / (dist0 - dist1));
  }
  else if (dist1 < 0.0) {
    end = min(end, dist0 / (dist0 - dist1));
  }
}


void main() {
  DrawElement element = drawElements[in_data[0].drawIndex];

  vec4 clip0 = vec4(projectionTransform * dvec4(in_data[0].positionViewSpace));
  vec4 clip1 = vec4(projectionTransform * dvec4(in_data[1].positionViewSpace));

  float halfWidth = 0.5 * element.sizeOrWidth;
  // Extra half pixel on each side for the anti-aliasing feather
  float extent = halfWidth + 0.5;
  vec2 pixelToNdc = 2.0 / resolution;

  // Cut off the parts of the segment that are behind the camera or outside the view, as
  // a segment can pass the camera and have only one end in front of it. The sides are
  // moved out by more than the size of the quad's ends, so that a cut is never visible.
  // Cutting at the sides also keeps the ends close to the view. An end just in front of
  // the camera plane is so far outside that the pixel offsets are lost to rounding
  vec2 side = 1.0 + 2.0 * extent * pixelToNdc;
  vec2 low0 = side * clip0.w + clip0.xy;
  vec2 low1 = side * clip1.w + clip1.xy;
  vec2 high0 = side * clip0.w - clip0.xy;
  vec2 high1 = side * clip1.w - clip1.xy;
  float start = 0.0;
  float end = 1.0;
  clipToPlane(clip0.w - depthNear, clip1.w - depthNear, start, end);
  clipToPlane(low0.x, low1.x, start, end);
  clipToPlane(low0.y, low1.y, start, end);
  clipToPlane(high0.x, high1.x, start, end);
  clipToPlane(high0.y, high1.y, start, end);
  if (start > end) {
    return;
  }

  vec4 clipStart = mix(clip0, clip1, start);
  vec4 clipEnd = mix(clip0, clip1, end);
  vec4 positionStart =
    mix(in_data[0].positionViewSpace, in_data[1].positionViewSpace, start);
  vec4 positionEnd =
    mix(in_data[0].positionViewSpace, in_data[1].positionViewSpace, end);

  // Direction of the segment on the screen, in pixels
  vec2 direction = (clipEnd.xy / clipEnd.w - clipStart.xy / clipStart.w) / pixelToNdc;
  float segmentLength = length(direction);
  direction = (segmentLength > MinSegmentLength) ?
    direction / segmentLength :
    vec2(1.0, 0.0);
  vec2 normal = vec2(-direction.y, direction.x);

  // Extend the quad ends by the half width (square caps), to cover the notches that
  // otherwise appear at the joints between segments of a line strip
  vec2 cap = direction * halfWidth;

  // All output variables are re-assigned before every EmitVertex, since their values
  // are undefined after each emit
  for (int i = 0; i < 2; i++) {
    float across = (i == 0) ? -extent : extent;
    vec2 offset = normal * across;

    // Offset in clip space, keeping each end's own w. The clip z of z_normalization gives
    // a near plane at depthNear and no far plane
    vec2 offsetStart = (offset - cap) * pixelToNdc * clipStart.w;
    out_data.positionViewSpace = positionStart;
    out_data.color = element.color;
    out_data.acrossLine = across;
    out_data.halfWidth = halfWidth;
    out_data.depth = clipStart.w;
    gl_Position =
      z_normalization(vec4(clipStart.xy + offsetStart, 0.0, clipStart.w));
    EmitVertex();

    vec2 offsetEnd = (offset + cap) * pixelToNdc * clipEnd.w;
    out_data.positionViewSpace = positionEnd;
    out_data.color = element.color;
    out_data.acrossLine = across;
    out_data.halfWidth = halfWidth;
    out_data.depth = clipEnd.w;
    gl_Position = z_normalization(vec4(clipEnd.xy + offsetEnd, 0.0, clipEnd.w));
    EmitVertex();
  }

  EndPrimitive();
}
