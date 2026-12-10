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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILE___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILE___H__

#include <modules/globebrowsing/src/threedtiles/boundingvolume.h>
#include <openspace/glm.h>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace openspace::threedtiles {

/// The axis that is pointing up in the glTF content of a tile
enum class UpAxis {
    X,
    Y,
    Z
};

/// Identifies a tile in a quantized-mesh terrain layer, using TMS tile coordinates
struct TerrainTileId {
    int level = 0;
    int x = 0;
    int y = 0;
};

/**
 * A single tile of a 3D Tiles tile tree.
 *
 * The children of a tile are stored by value. A tile's `children` are only ever
 * assigned while the vector is empty (when an external tileset or the next level of a
 * terrain quadtree is attached), so pointers to tiles stay valid for the lifetime of the
 * tileset.
 */
struct Tile {
    /// How a tile is refined when its screen-space error exceeds the threshold
    enum class Refine {
        /// The tile is replaced by its children
        Replace,
        /// The children are rendered in addition to the tile
        Add
    };

    /// An identifier that is unique within the tileset
    uint64_t id = 0;

    /// The bounding volume in the tileset coordinate frame
    BoundingVolume boundingVolume;

    /// A sphere enclosing the `boundingVolume`, used for culling
    BoundingVolume::Sphere boundingSphere;

    /// If present, the tile is only considered when the viewer is inside this volume
    std::optional<BoundingVolume> viewerRequestVolume;

    /// The error in meters that is introduced if this tile is rendered and its
    /// children are not. The value is scaled by the `computedTransform`, so that it is
    /// expressed in the tileset coordinate frame
    double geometricError = 0.0;

    Refine refine = Refine::Replace;

    /// The transform of this tile relative to its parent, as specified in the tileset
    glm::dmat4 transform = glm::dmat4(1.0);

    /// The transform from this tile's content to the tileset coordinate frame, the
    /// product of all transforms from the root to this tile
    glm::dmat4 computedTransform = glm::dmat4(1.0);

    /// The resolved URIs of the tile's content. Most tiles have zero or one content
    std::vector<std::string> contentUris;

    /// Whether the content is an external tileset rather than renderable content
    bool isExternalTileset = false;

    /// The up axis of the glTF content of this tile
    UpAxis gltfUpAxis = UpAxis::Y;

    /// For tiles of a quantized-mesh terrain layer, the location of the tile
    std::optional<TerrainTileId> terrainId;

    std::vector<Tile> children;
};

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILE___H__
