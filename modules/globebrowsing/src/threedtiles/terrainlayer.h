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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TERRAINLAYER___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TERRAINLAYER___H__

#include <modules/globebrowsing/src/threedtiles/boundingvolume.h>
#include <modules/globebrowsing/src/threedtiles/tile.h>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace openspace { class Ellipsoid; }

namespace openspace::threedtiles {

/**
 * The description of a quantized-mesh terrain layer as given by its `layer.json` file.
 * The layer is a quadtree in geographic coordinates (EPSG:4326) with two tiles at level
 * 0, addressed with TMS tile coordinates (`y` counted from the south) unless the layer
 * uses the `slippyMap` scheme.
 */
struct TerrainLayer {
    /// An inclusive range of available tiles on one level
    struct Range {
        int startX = 0;
        int startY = 0;
        int endX = 0;
        int endY = 0;
    };

    /// The URL templates of the tiles, containing `{z}`, `{x}`, `{y}`, `{version}`
    std::vector<std::string> tiles;
    std::string version;
    std::vector<std::string> extensions;
    int minZoom = 0;
    int maxZoom = 0;
    bool isTms = true;

    /// The available tiles per level. If this is empty, all tiles up to `maxZoom` are
    /// assumed to be available
    std::vector<std::vector<Range>> available;

    /// If present, tiles on every n-th level contain the availability of the next n
    /// levels in their metadata extension
    std::optional<int> metadataAvailability;

    /**
     * Parses the contents of a `layer.json` file.
     *
     * \throw RuntimeError If the JSON is malformed or describes an unsupported layer
     */
    static TerrainLayer fromJson(std::string_view json);

    /// Returns whether the tile is known to be available
    bool isAvailable(const TerrainTileId& id) const;

    /// Adds availability information, for example from a tile's metadata extension
    void addAvailability(int level, const Range& range);

    /**
     * Returns the URI of the tile, relative to the `layer.json`, by expanding the first
     * URL template.
     */
    std::string tileUri(const TerrainTileId& id) const;

    /// Returns the geographic extent of the tile in radians
    static BoundingVolume::Region tileRegion(const TerrainTileId& id,
        double minimumHeight, double maximumHeight);

    /// Returns the geometric error for tiles on the \p level
    static double geometricError(int level, const Ellipsoid& ellipsoid);
};

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TERRAINLAYER___H__
