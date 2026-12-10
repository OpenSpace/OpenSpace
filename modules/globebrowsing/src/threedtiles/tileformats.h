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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILEFORMATS___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILEFORMATS___H__

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <cstdint>
#include <span>

namespace openspace::threedtiles {

/**
 * Decodes a Batched 3D Model (`b3dm`) tile, including the legacy header layouts. The
 * `RTC_CENTER` of the feature table is applied to the embedded glTF. The batch table is
 * ignored.
 *
 * \throw RuntimeError If the tile is malformed
 */
TileContent decodeB3dm(std::span<const uint8_t> bytes, const ContentContext& context);

/**
 * Decodes an Instanced 3D Model (`i3dm`) tile. The glTF is either embedded or loaded
 * from a URI. Instance positions may be quantized, orientations may be given as normal
 * vectors, oct-encoded normal vectors, or east-north-up frames, and scales may be
 * uniform or non-uniform.
 *
 * \throw RuntimeError If the tile is malformed
 */
TileContent decodeI3dm(std::span<const uint8_t> bytes, const ContentContext& context);

/**
 * Decodes a Point Cloud (`pnts`) tile with float or quantized positions, RGBA, RGB,
 * RGB565, or constant colors, float or oct-encoded normals, and Draco compression
 * through the `3DTILES_draco_point_compression` extension.
 *
 * \throw RuntimeError If the tile is malformed
 */
TileContent decodePnts(std::span<const uint8_t> bytes, const ContentContext& context);

/**
 * Decodes a Composite (`cmpt`) tile by decoding each of its inner tiles.
 *
 * \throw RuntimeError If the tile is malformed
 */
TileContent decodeCmpt(std::span<const uint8_t> bytes, const ContentContext& context);

/// Decodes a unit vector from two components in oct-encoding with the given \p range
glm::vec3 octDecode(float x, float y, float range);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILEFORMATS___H__
