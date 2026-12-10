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

#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>

#include <modules/globebrowsing/src/threedtiles/tileselector.h>
#include <modules/globebrowsing/src/threedtiles/tileset.h>
#include <openspace/util/ellipsoid.h>
#include <algorithm>
#include <map>
#include <string>

using namespace openspace;
using namespace openspace::threedtiles;

namespace {
    const Ellipsoid Wgs84 = Ellipsoid(glm::dvec3(6378137.0, 6378137.0, 6356752.3142));

    // A root with geometric error 100 and two children with geometric error 10, side by
    // side along the x axis
    constexpr std::string_view TilesetJson = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "box": [0,0,0, 20,0,0, 0,10,0, 0,0,10] },
        "geometricError": 100,
        "refine": "REPLACE",
        "content": { "uri": "root.glb" },
        "children": [
          {
            "boundingVolume": { "box": [-10,0,0, 10,0,0, 0,10,0, 0,0,10] },
            "geometricError": 10,
            "content": { "uri": "left.glb" }
          },
          {
            "boundingVolume": { "box": [10,0,0, 10,0,0, 0,10,0, 0,0,10] },
            "geometricError": 10,
            "content": { "uri": "right.glb" }
          }
        ]
      }
    })";

    struct States {
        std::map<uint64_t, ContentState> states;

        ContentState operator()(const Tile& tile) const {
            if (tile.contentUris.empty()) {
                return ContentState::None;
            }
            const auto it = states.find(tile.id);
            return it != states.end() ? it->second : ContentState::Unloaded;
        }
    };

    SelectionCamera cameraAt(const glm::dvec3& position) {
        SelectionCamera camera;
        camera.position = position;
        camera.fovY = glm::radians(60.0);
        camera.screenHeight = 1000.0;
        return camera;
    }

    bool contains(const std::vector<const Tile*>& tiles, const Tile& tile) {
        return std::find(tiles.begin(), tiles.end(), &tile) != tiles.end();
    }
} // namespace

TEST_CASE("ThreedTiles TileSelector: Screen-space error", "[threedtiles]") {
    Tileset tileset = Tileset::fromJson(TilesetJson, "tileset.json", Wgs84);
    const Tile& root = tileset.root();

    // At a distance of 990 m from the box surface, 100 m of error at 1000 pixels and a
    // field of view of 60 degrees: 100 * 1000 / (2 * 990 * tan(30))
    const SelectionCamera camera = cameraAt(glm::dvec3(0.0, 0.0, 1000.0));
    const double expected = 100.0 * 1000.0 / (2.0 * 990.0 * std::tan(glm::radians(30.0)));
    CHECK(TileSelector::screenSpaceError(root, camera, Wgs84) == Catch::Approx(expected));
}

TEST_CASE("ThreedTiles TileSelector: Coarse tile when far away", "[threedtiles]") {
    Tileset tileset = Tileset::fromJson(TilesetJson, "tileset.json", Wgs84);
    States states;
    states.states[tileset.root().id] = ContentState::Ready;

    // From far away the root's error is below the threshold
    const SelectionResult result = TileSelector::select(
        tileset,
        cameraAt(glm::dvec3(0.0, 0.0, 1e6)),
        16.0,
        states
    );
    REQUIRE(result.tilesToRender.size() == 1);
    CHECK(result.tilesToRender[0] == &tileset.root());
    CHECK(result.tilesToLoad.empty());
}

TEST_CASE("ThreedTiles TileSelector: Replace only when children are ready",
          "[threedtiles]")
{
    Tileset tileset = Tileset::fromJson(TilesetJson, "tileset.json", Wgs84);
    const Tile& root = tileset.root();
    const Tile& left = root.children[0];
    const Tile& right = root.children[1];
    const SelectionCamera camera = cameraAt(glm::dvec3(0.0, 0.0, 50.0));

    States states;
    states.states[root.id] = ContentState::Ready;

    // The children are not loaded, so the parent is rendered while they load
    SelectionResult result = TileSelector::select(tileset, camera, 16.0, states);
    REQUIRE(result.tilesToRender.size() == 1);
    CHECK(result.tilesToRender[0] == &root);
    CHECK(result.tilesToLoad.size() == 2);

    // One child being ready is not enough to replace the parent
    states.states[left.id] = ContentState::Ready;
    states.states[right.id] = ContentState::Loading;
    result = TileSelector::select(tileset, camera, 16.0, states);
    REQUIRE(result.tilesToRender.size() == 1);
    CHECK(result.tilesToRender[0] == &root);
    CHECK(result.tilesToLoad.empty());

    // Once both are ready, they replace the parent
    states.states[right.id] = ContentState::Ready;
    result = TileSelector::select(tileset, camera, 16.0, states);
    CHECK(result.tilesToRender.size() == 2);
    CHECK(contains(result.tilesToRender, left));
    CHECK(contains(result.tilesToRender, right));

    // A failed child counts as ready so that it does not block the refinement
    states.states[right.id] = ContentState::Failed;
    result = TileSelector::select(tileset, camera, 16.0, states);
    CHECK(result.tilesToRender.size() == 1);
    CHECK(contains(result.tilesToRender, left));
}

TEST_CASE("ThreedTiles TileSelector: Load requests are sorted", "[threedtiles]") {
    Tileset tileset = Tileset::fromJson(TilesetJson, "tileset.json", Wgs84);
    States states;
    states.states[tileset.root().id] = ContentState::Ready;

    // The camera is close to the right child, which therefore has to be loaded first
    const SelectionResult result = TileSelector::select(
        tileset,
        cameraAt(glm::dvec3(15.0, 0.0, 20.0)),
        16.0,
        states
    );
    REQUIRE(result.tilesToLoad.size() == 2);
    CHECK(result.tilesToLoad[0].tile == &tileset.root().children[1]);
    CHECK(result.tilesToLoad[0].priority < result.tilesToLoad[1].priority);
}

TEST_CASE("ThreedTiles TileSelector: Frustum culling", "[threedtiles]") {
    Tileset tileset = Tileset::fromJson(TilesetJson, "tileset.json", Wgs84);
    const Tile& root = tileset.root();
    States states;
    states.states[root.id] = ContentState::Ready;
    states.states[root.children[0].id] = ContentState::Ready;
    states.states[root.children[1].id] = ContentState::Ready;

    // Only the half space x > 5 is visible, which contains the right child only
    SelectionCamera camera = cameraAt(glm::dvec3(0.0, 0.0, 50.0));
    camera.frustumPlanes = { glm::dvec4(1.0, 0.0, 0.0, -5.0) };
    CHECK(TileSelector::isCulled(root.children[0], camera, Wgs84));
    CHECK_FALSE(TileSelector::isCulled(root.children[1], camera, Wgs84));

    const SelectionResult result = TileSelector::select(tileset, camera, 16.0, states);
    REQUIRE(result.tilesToRender.size() == 1);
    CHECK(result.tilesToRender[0] == &root.children[1]);
    CHECK(result.numberCulled == 1);
}

TEST_CASE("ThreedTiles TileSelector: Horizon culling", "[threedtiles]") {
    constexpr std::string_view Json = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [-6378137,0,0, 100] },
        "geometricError": 10,
        "content": { "uri": "tile.glb" }
      }
    })";
    Tileset tileset = Tileset::fromJson(Json, "tileset.json", Wgs84);
    States states;

    SelectionCamera camera = cameraAt(glm::dvec3(6378137.0 + 1000.0, 0.0, 0.0));
    camera.horizonOccluderRadius = Wgs84.minimumRadius();
    SelectionResult result = TileSelector::select(tileset, camera, 16.0, states);
    CHECK(result.tilesToLoad.empty());
    CHECK(result.numberCulled == 1);

    camera.horizonOccluderRadius = std::nullopt;
    result = TileSelector::select(tileset, camera, 16.0, states);
    CHECK(result.tilesToLoad.size() == 1);
}

TEST_CASE("ThreedTiles TileSelector: Viewer request volume", "[threedtiles]") {
    constexpr std::string_view Json = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 10] },
        "geometricError": 10,
        "viewerRequestVolume": { "sphere": [0,0,0, 100] },
        "content": { "uri": "tile.glb" }
      }
    })";
    Tileset tileset = Tileset::fromJson(Json, "tileset.json", Wgs84);
    States states;

    SelectionResult result = TileSelector::select(
        tileset,
        cameraAt(glm::dvec3(0.0, 0.0, 500.0)),
        16.0,
        states
    );
    CHECK(result.tilesToLoad.empty());

    result = TileSelector::select(
        tileset,
        cameraAt(glm::dvec3(0.0, 0.0, 50.0)),
        16.0,
        states
    );
    CHECK(result.tilesToLoad.size() == 1);
}

TEST_CASE("ThreedTiles TileSelector: External tilesets", "[threedtiles]") {
    constexpr std::string_view Json = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 10] },
        "geometricError": 1,
        "content": { "uri": "external.json" }
      }
    })";
    constexpr std::string_view External = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 10] },
        "geometricError": 1,
        "content": { "uri": "tile.glb" }
      }
    })";
    Tileset tileset = Tileset::fromJson(Json, "tileset.json", Wgs84);
    Tile& root = tileset.root();
    States states;

    // Even though the error is small, the external tileset has to be loaded
    const SelectionCamera camera = cameraAt(glm::dvec3(0.0, 0.0, 1e5));
    SelectionResult result = TileSelector::select(tileset, camera, 16.0, states);
    REQUIRE(result.tilesToLoad.size() == 1);
    CHECK(result.tilesToLoad[0].tile == &root);

    tileset.attachExternalTileset(root, External, root.contentUris[0]);
    states.states[root.id] = ContentState::Ready;
    states.states[root.children[0].id] = ContentState::Ready;
    result = TileSelector::select(tileset, camera, 16.0, states);
    REQUIRE(result.tilesToRender.size() == 1);
    CHECK(result.tilesToRender[0] == &root.children[0]);
}
