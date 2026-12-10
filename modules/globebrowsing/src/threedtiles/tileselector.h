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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESELECTOR___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESELECTOR___H__

#include <modules/globebrowsing/src/threedtiles/tile.h>
#include <openspace/glm.h>
#include <functional>
#include <optional>
#include <vector>

namespace openspace { class Ellipsoid; }

namespace openspace::threedtiles {

class Tileset;

/// The loading state of a tile's content
enum class ContentState {
    /// The tile has no content
    None,
    /// The content has not been requested or has been unloaded
    Unloaded,
    /// The content is currently being loaded
    Loading,
    /// The content is ready to be rendered
    Ready,
    /// Loading the content failed; the tile is treated as if it were empty
    Failed
};

/// The parameters of the viewer that are needed to select tiles
struct SelectionCamera {
    /// The position of the viewer in the tileset coordinate frame
    glm::dvec3 position = glm::dvec3(0.0);

    /// The vertical field of view in radians
    double fovY = glm::radians(60.0);

    /// The height of the viewport in pixels
    double screenHeight = 1080.0;

    /// Planes in the tileset coordinate frame that bound the view frustum, with
    /// normals pointing inwards. If empty, no frustum culling is performed
    std::vector<glm::dvec4> frustumPlanes;

    /// If present, tiles that are hidden behind a sphere of this radius centered at the
    /// origin are culled
    std::optional<double> horizonOccluderRadius;
};

/// A request to load the content of a tile
struct LoadRequest {
    Tile* tile = nullptr;
    /// Requests with a lower priority value should be loaded first
    double priority = 0.0;
};

struct SelectionResult {
    /// The tiles whose content should be rendered this frame
    std::vector<const Tile*> tilesToRender;
    /// The tiles whose content is needed but not loaded yet
    std::vector<LoadRequest> tilesToLoad;
    /// The tiles that were considered during the traversal
    std::vector<const Tile*> visitedTiles;
    int numberCulled = 0;
};

/**
 * Selects the tiles to render using the screen-space error refinement of the 3D Tiles
 * specification. A tile is refined into its children if its screen-space error exceeds
 * the threshold. With `REPLACE` refinement, the children only replace their parent once
 * the content of all visible children is ready; until then, the parent is rendered and
 * the content of the children is requested. Tiles that are outside the view frustum,
 * behind the horizon, or whose viewer request volume does not contain the viewer are
 * not considered.
 */
class TileSelector {
public:
    using ContentStateFunction = std::function<ContentState(const Tile&)>;

    /**
     * Selects the tiles of the \p tileset to render.
     *
     * \param tileset The tileset to select from
     * \param camera The viewer parameters
     * \param sseThreshold The maximum screen-space error in pixels
     * \param contentState Returns the loading state of a tile's content
     * \return The tiles to render and the tiles whose content should be loaded
     */
    static SelectionResult select(Tileset& tileset, const SelectionCamera& camera,
        double sseThreshold, const ContentStateFunction& contentState);

    /// Computes the screen-space error of the \p tile in pixels
    static double screenSpaceError(const Tile& tile, const SelectionCamera& camera,
        const Ellipsoid& ellipsoid);

    /// Returns whether the \p tile is outside the view frustum or behind the horizon
    static bool isCulled(const Tile& tile, const SelectionCamera& camera,
        const Ellipsoid& ellipsoid);
};

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESELECTOR___H__
