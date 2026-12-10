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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__QUANTIZEDMESH___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__QUANTIZEDMESH___H__

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <cstdint>
#include <span>

namespace openspace { class Ellipsoid; }

namespace openspace::threedtiles {

/**
 * Decodes a Cesium quantized-mesh-1.0 terrain tile. The vertices are placed in the
 * \p region of the tile and stored relative to the center given in the tile's header.
 * Vertex normals are taken from the oct-encoded normals extension if present and are
 * computed from the triangles otherwise. Skirts of height \p skirtHeight are added along
 * the tile's edges to hide cracks between neighboring tiles of different levels. The
 * height range of the tile and availability information from the metadata extension
 * are returned in the content.
 *
 * \param bytes The decompressed contents of the `.terrain` file
 * \param region The geographic extent of the tile
 * \param ellipsoid The reference ellipsoid of the terrain
 * \param skirtHeight The height of the skirts in meters
 * \return The decoded content
 * \throw RuntimeError If the tile is malformed
 */
TileContent decodeQuantizedMesh(std::span<const uint8_t> bytes,
    const BoundingVolume::Region& region, const Ellipsoid& ellipsoid,
    double skirtHeight);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__QUANTIZEDMESH___H__
