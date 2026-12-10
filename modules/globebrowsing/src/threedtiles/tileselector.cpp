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

#include <modules/globebrowsing/src/threedtiles/tileselector.h>

#include <modules/globebrowsing/src/threedtiles/tileset.h>
#include <openspace/util/ellipsoid.h>
#include <algorithm>
#include <cmath>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;

    // Avoids a division by zero in the screen-space error when the viewer is inside of
    // a bounding volume
    constexpr double MinimumDistance = 1e-3;

    struct Traversal {
        const SelectionCamera& camera;
        double sseThreshold;
        const TileSelector::ContentStateFunction& contentState;
        const Ellipsoid& ellipsoid;
        SelectionResult& result;
    };

    void requestContent(Tile& tile, double distance, Traversal& t) {
        t.result.tilesToLoad.push_back({ .tile = &tile, .priority = distance });
    }

    // Returns whether the content selected for this subtree completely covers it, that
    // is, whether nothing is missing because content is still loading
    bool traverse(Tile& tile, Traversal& t) {
        if (TileSelector::isCulled(tile, t.camera, t.ellipsoid)) {
            t.result.numberCulled++;
            return true;
        }
        if (tile.viewerRequestVolume.has_value() &&
            !tile.viewerRequestVolume->contains(t.camera.position, t.ellipsoid))
        {
            return true;
        }
        t.result.visitedTiles.push_back(&tile);

        const double distance = std::max(
            tile.boundingVolume.distanceTo(t.camera.position, t.ellipsoid),
            MinimumDistance
        );
        const ContentState state = t.contentState(tile);
        // Tiles without content and tiles whose content failed to load are treated as
        // ready so that they do not block the refinement, but they are not rendered
        const bool canRender = state == ContentState::Ready;
        const bool isReady = state == ContentState::Ready ||
            state == ContentState::Failed || state == ContentState::None;
        const bool needsRequest = state == ContentState::Unloaded;

        if (tile.isExternalTileset && state != ContentState::Failed) {
            // An external tileset does not render anything itself, it only provides the
            // children of this tile once it is loaded
            if (state != ContentState::Ready) {
                if (needsRequest) {
                    requestContent(tile, distance, t);
                }
                return false;
            }
            bool isComplete = true;
            for (Tile& child : tile.children) {
                isComplete &= traverse(child, t);
            }
            return isComplete;
        }

        const double sse = TileSelector::screenSpaceError(tile, t.camera, t.ellipsoid);
        const bool shouldRefine = !tile.children.empty() && sse > t.sseThreshold;
        if (!shouldRefine) {
            if (canRender) {
                t.result.tilesToRender.push_back(&tile);
            }
            else if (needsRequest) {
                requestContent(tile, distance, t);
            }
            return isReady;
        }

        if (tile.refine == Tile::Refine::Add) {
            if (canRender) {
                t.result.tilesToRender.push_back(&tile);
            }
            else if (needsRequest) {
                requestContent(tile, distance, t);
            }
            bool childrenComplete = true;
            for (Tile& child : tile.children) {
                childrenComplete &= traverse(child, t);
            }
            return isReady && childrenComplete;
        }

        // Replacement refinement
        const size_t firstChildTile = t.result.tilesToRender.size();
        bool childrenComplete = true;
        for (Tile& child : tile.children) {
            childrenComplete &= traverse(child, t);
        }
        if (childrenComplete) {
            return true;
        }

        // Some children are not ready yet, so we render this tile instead if we can. The
        // children's content is still requested so that they can replace this tile soon
        if (canRender) {
            t.result.tilesToRender.resize(firstChildTile);
            t.result.tilesToRender.push_back(&tile);
            return true;
        }
        if (needsRequest) {
            requestContent(tile, distance, t);
        }
        return false;
    }
} // namespace

namespace openspace::threedtiles {

SelectionResult TileSelector::select(Tileset& tileset, const SelectionCamera& camera,
                                     double sseThreshold,
                                     const ContentStateFunction& contentState)
{
    SelectionResult result;
    Traversal traversal = {
        .camera = camera,
        .sseThreshold = sseThreshold,
        .contentState = contentState,
        .ellipsoid = tileset.ellipsoid(),
        .result = result
    };
    traverse(tileset.root(), traversal);

    std::sort(
        result.tilesToLoad.begin(),
        result.tilesToLoad.end(),
        [](const LoadRequest& a, const LoadRequest& b) { return a.priority < b.priority; }
    );
    return result;
}

double TileSelector::screenSpaceError(const Tile& tile, const SelectionCamera& camera,
                                      const Ellipsoid& ellipsoid)
{
    const double distance = std::max(
        tile.boundingVolume.distanceTo(camera.position, ellipsoid),
        MinimumDistance
    );
    return (tile.geometricError * camera.screenHeight) /
        (2.0 * distance * std::tan(0.5 * camera.fovY));
}

bool TileSelector::isCulled(const Tile& tile, const SelectionCamera& camera,
                            const Ellipsoid& ellipsoid)
{
    if (camera.horizonOccluderRadius.has_value() &&
        isOccludedByHorizon(
            tile.boundingSphere,
            camera.position,
            *camera.horizonOccluderRadius
        ))
    {
        return true;
    }

    const BoundingVolume::Sphere& sphere = tile.boundingSphere;
    for (const glm::dvec4& plane : camera.frustumPlanes) {
        // Boxes have a tighter test, all other volumes use the cached bounding sphere
        const bool isOutside = tile.boundingVolume.box() ?
            tile.boundingVolume.isOutsidePlane(plane, ellipsoid) :
            glm::dot(glm::dvec3(plane), sphere.center) + plane.w < -sphere.radius;
        if (isOutside) {
            return true;
        }
    }
    return false;
}

} // namespace openspace::threedtiles
