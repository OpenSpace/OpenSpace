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

#include <modules/globebrowsing/src/threedtiles/terrainlayer.h>
#include <modules/globebrowsing/src/threedtiles/tileset.h>
#include <openspace/misc/exception.h>
#include <openspace/util/ellipsoid.h>
#include <string>

using namespace openspace;
using namespace openspace::threedtiles;

namespace {
    const Ellipsoid Wgs84 = Ellipsoid(glm::dvec3(6378137.0, 6378137.0, 6356752.3142));

    constexpr std::string_view TilesetJson = R"({
      "asset": { "version": "1.1", "gltfUpAxis": "Z" },
      "geometricError": 500,
      "root": {
        "boundingVolume": { "box": [0,0,0, 10,0,0, 0,10,0, 0,0,10] },
        "geometricError": 100,
        "refine": "ADD",
        "transform": [1,0,0,0, 0,1,0,0, 0,0,1,0, 1000,0,0,1],
        "content": { "uri": "root.b3dm" },
        "children": [
          {
            "boundingVolume": { "sphere": [0,0,0, 5] },
            "geometricError": 10,
            "transform": [2,0,0,0, 0,2,0,0, 0,0,2,0, 0,100,0,1],
            "viewerRequestVolume": { "sphere": [0,0,0, 50] },
            "contents": [ { "uri": "a.glb" }, { "uri": "b.glb" } ]
          },
          {
            "boundingVolume": { "box": [0,0,0, 5,0,0, 0,5,0, 0,0,5] },
            "geometricError": 10,
            "refine": "replace",
            "content": { "url": "external/tileset.json" },
            "children": [
              {
                "boundingVolume": { "box": [0,0,0, 1,0,0, 0,1,0, 0,0,1] },
                "geometricError": 0
              }
            ]
          }
        ]
      }
    })";
} // namespace

TEST_CASE("ThreedTiles Tileset: Parse a tileset", "[threedtiles]") {
    Tileset tileset =
        Tileset::fromJson(TilesetJson, "https://example.com/data/tileset.json", Wgs84);
    CHECK(tileset.version() == "1.1");
    CHECK(tileset.uri() == "https://example.com/data/tileset.json");
    CHECK(tileset.terrainLayer() == nullptr);

    const Tile& root = tileset.root();
    CHECK(root.geometricError == 100.0);
    CHECK(root.refine == Tile::Refine::Add);
    CHECK(root.gltfUpAxis == UpAxis::Z);
    REQUIRE(root.contentUris.size() == 1);
    CHECK(root.contentUris[0] == "https://example.com/data/root.b3dm");
    CHECK_FALSE(root.isExternalTileset);

    // The bounding volume is transformed into the tileset frame
    REQUIRE(root.boundingVolume.box());
    CHECK(root.boundingVolume.box()->center.x == Catch::Approx(1000.0));
    CHECK(root.boundingSphere.center.x == Catch::Approx(1000.0));
    REQUIRE(root.children.size() == 2);

    // Transforms are accumulated and the refinement is inherited
    const Tile& first = root.children[0];
    CHECK(first.refine == Tile::Refine::Add);
    CHECK(first.computedTransform[3].x == Catch::Approx(1000.0));
    CHECK(first.computedTransform[3].y == Catch::Approx(100.0));
    REQUIRE(first.boundingVolume.sphere());
    CHECK(first.boundingVolume.sphere()->radius == Catch::Approx(10.0));
    REQUIRE(first.viewerRequestVolume.has_value());
    CHECK(first.viewerRequestVolume->contains(glm::dvec3(1000.0, 150.0, 0.0), Wgs84));
    CHECK(first.contentUris.size() == 2);
    CHECK_FALSE(first.isExternalTileset);

    const Tile& second = root.children[1];
    CHECK(second.refine == Tile::Refine::Replace);
    REQUIRE(second.contentUris.size() == 1);
    CHECK(second.contentUris[0] == "https://example.com/data/external/tileset.json");
    CHECK(second.isExternalTileset);
    REQUIRE(second.children.size() == 1);
    CHECK(second.children[0].refine == Tile::Refine::Replace);
    CHECK(second.children[0].contentUris.empty());

    // All tiles have distinct identifiers
    CHECK(root.id != first.id);
    CHECK(first.id != second.id);
    CHECK(second.id != second.children[0].id);
}

TEST_CASE("ThreedTiles Tileset: Attach an external tileset", "[threedtiles]") {
    constexpr std::string_view Root = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 100] },
        "geometricError": 100,
        "refine": "ADD",
        "transform": [1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,500,1],
        "content": { "uri": "sub/tileset.json" }
      }
    })";
    constexpr std::string_view External = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 10] },
        "geometricError": 10,
        "content": { "uri": "tile.glb" }
      }
    })";

    Tileset tileset = Tileset::fromJson(Root, "C:/data/tileset.json", Wgs84);
    Tile& root = tileset.root();
    REQUIRE(root.isExternalTileset);
    tileset.attachExternalTileset(root, External, root.contentUris[0]);
    REQUIRE(root.children.size() == 1);

    const Tile& child = root.children[0];
    CHECK(child.refine == Tile::Refine::Add);
    CHECK(child.computedTransform[3].z == Catch::Approx(500.0));
    REQUIRE(child.contentUris.size() == 1);
    CHECK(child.contentUris[0] == "C:/data/sub/tile.glb");
    CHECK(child.id != root.id);
}

TEST_CASE("ThreedTiles Tileset: Geometric error is scaled by transform", "[threedtiles]") {
    // The root is scaled by 100 in x and 50 in y and z, the child by another 2
    constexpr std::string_view Json = R"({
      "asset": { "version": "1.0" },
      "root": {
        "boundingVolume": { "sphere": [0,0,0, 10] },
        "geometricError": 1,
        "transform": [100,0,0,0, 0,50,0,0, 0,0,50,0, 0,0,0,1],
        "children": [
          {
            "boundingVolume": { "sphere": [0,0,0, 10] },
            "geometricError": 0.5,
            "transform": [2,0,0,0, 0,2,0,0, 0,0,2,0, 0,0,0,1]
          }
        ]
      }
    })";

    const Tileset tileset = Tileset::fromJson(Json, "a.json", Wgs84);
    const Tile& root = tileset.root();
    CHECK(root.geometricError == Catch::Approx(100.0));
    REQUIRE(root.children.size() == 1);
    CHECK(root.children[0].geometricError == Catch::Approx(100.0));
}

TEST_CASE("ThreedTiles Tileset: Invalid tilesets", "[threedtiles]") {
    CHECK_THROWS_AS(Tileset::fromJson("{", "a.json", Wgs84), RuntimeError);
    CHECK_THROWS_AS(
        Tileset::fromJson(R"({ "asset": { "version": "1.0" } })", "a.json", Wgs84),
        RuntimeError
    );
    // Missing geometric error
    CHECK_THROWS_AS(
        Tileset::fromJson(
            R"({ "root": { "boundingVolume": { "sphere": [0,0,0,1] } } })",
            "a.json",
            Wgs84
        ),
        RuntimeError
    );
    // Missing bounding volume
    CHECK_THROWS_AS(
        Tileset::fromJson(R"({ "root": { "geometricError": 1 } })", "a.json", Wgs84),
        RuntimeError
    );
    // Implicit tiling is not supported
    CHECK_THROWS_AS(
        Tileset::fromJson(
            R"({ "root": { "geometricError": 1,
                 "boundingVolume": { "sphere": [0,0,0,1] },
                 "implicitTiling": { "subdivisionScheme": "QUADTREE" } } })",
            "a.json",
            Wgs84
        ),
        RuntimeError
    );
}

TEST_CASE("ThreedTiles TerrainLayer: Parse a layer.json", "[threedtiles]") {
    constexpr std::string_view Layer = R"({
      "tilejson": "2.1.0",
      "format": "quantized-mesh-1.0",
      "version": "1.2.0",
      "scheme": "tms",
      "tiles": [ "{z}/{x}/{y}.terrain?v={version}" ],
      "extensions": [ "octvertexnormals", "metadata" ],
      "metadataAvailability": 10,
      "available": [
        [ { "startX": 0, "startY": 0, "endX": 1, "endY": 0 } ],
        [ { "startX": 0, "startY": 0, "endX": 1, "endY": 1 } ]
      ]
    })";
    TerrainLayer layer = TerrainLayer::fromJson(Layer);
    CHECK(layer.version == "1.2.0");
    CHECK(layer.isTms);
    CHECK(layer.extensions.size() == 2);
    CHECK(layer.metadataAvailability == 10);

    CHECK(layer.isAvailable({ .level = 0, .x = 1, .y = 0 }));
    CHECK(layer.isAvailable({ .level = 1, .x = 1, .y = 1 }));
    CHECK_FALSE(layer.isAvailable({ .level = 1, .x = 2, .y = 0 }));
    CHECK_FALSE(layer.isAvailable({ .level = 2, .x = 0, .y = 0 }));
    layer.addAvailability(2, { .startX = 0, .startY = 0, .endX = 0, .endY = 0 });
    CHECK(layer.isAvailable({ .level = 2, .x = 0, .y = 0 }));

    CHECK(layer.tileUri({ .level = 3, .x = 4, .y = 5 }) == "3/4/5.terrain?v=1.2.0");

    const BoundingVolume::Region region =
        TerrainLayer::tileRegion({ .level = 1, .x = 3, .y = 0 }, -10.0, 20.0);
    CHECK(region.west == Catch::Approx(glm::half_pi<double>()));
    CHECK(region.east == Catch::Approx(glm::pi<double>()));
    CHECK(region.south == Catch::Approx(-glm::half_pi<double>()));
    CHECK(region.north == Catch::Approx(0.0).margin(1e-12));
    CHECK(region.minimumHeight == -10.0);

    CHECK(
        TerrainLayer::geometricError(1, Wgs84) ==
        Catch::Approx(TerrainLayer::geometricError(0, Wgs84) / 2.0)
    );

    CHECK_THROWS_AS(
        TerrainLayer::fromJson(R"({ "format": "heightmap-1.0", "tiles": ["a"] })"),
        RuntimeError
    );
    CHECK_THROWS_AS(
        TerrainLayer::fromJson(R"({ "projection": "EPSG:3857", "tiles": ["a"] })"),
        RuntimeError
    );
}

TEST_CASE("ThreedTiles TerrainLayer: Slippy map scheme", "[threedtiles]") {
    TerrainLayer layer = TerrainLayer::fromJson(
        R"({ "scheme": "slippyMap", "tiles": [ "{z}/{x}/{y}.terrain" ], "maxzoom": 4 })"
    );
    CHECK_FALSE(layer.isTms);
    // The y coordinate is flipped for slippy map tiles
    CHECK(layer.tileUri({ .level = 2, .x = 1, .y = 0 }) == "2/1/3.terrain");
    CHECK(layer.isAvailable({ .level = 4, .x = 0, .y = 0 }));
    CHECK_FALSE(layer.isAvailable({ .level = 5, .x = 0, .y = 0 }));
}

TEST_CASE("ThreedTiles Tileset: Terrain tileset", "[threedtiles]") {
    TerrainLayer layer = TerrainLayer::fromJson(R"({
      "tiles": [ "{z}/{x}/{y}.terrain" ],
      "available": [
        [ { "startX": 0, "startY": 0, "endX": 1, "endY": 0 } ],
        [ { "startX": 0, "startY": 0, "endX": 1, "endY": 1 } ]
      ]
    })");
    Tileset tileset = Tileset::fromTerrainLayer(
        std::move(layer),
        "https://example.com/terrain/layer.json",
        Wgs84
    );
    REQUIRE(tileset.terrainLayer() != nullptr);

    Tile& root = tileset.root();
    CHECK(root.contentUris.empty());
    REQUIRE(root.children.size() == 2);

    Tile& west = root.children[0];
    REQUIRE(west.terrainId.has_value());
    CHECK(west.terrainId->level == 0);
    REQUIRE(west.contentUris.size() == 1);
    CHECK(west.contentUris[0] == "https://example.com/terrain/0/0/0.terrain");
    REQUIRE(west.boundingVolume.region());
    CHECK(west.geometricError == Catch::Approx(TerrainLayer::geometricError(0, Wgs84)));

    tileset.setTerrainTileHeights(west, 100.0, 200.0);
    CHECK(west.boundingVolume.region()->minimumHeight == 100.0);
    CHECK(west.boundingVolume.region()->maximumHeight == 200.0);

    // Only the western half of level 1 is available below the western level 0 tile
    tileset.createTerrainChildren(west);
    REQUIRE(west.children.size() == 4);
    for (const Tile& child : west.children) {
        REQUIRE(child.terrainId.has_value());
        CHECK(child.terrainId->level == 1);
        CHECK(child.terrainId->x < 2);
    }

    // Level 2 is not available, so the children remain leaves
    tileset.createTerrainChildren(west.children[0]);
    CHECK(west.children[0].children.empty());
}
