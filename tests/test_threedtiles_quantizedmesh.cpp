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

#include <modules/globebrowsing/src/threedtiles/quantizedmesh.h>
#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <openspace/misc/exception.h>
#include <openspace/util/ellipsoid.h>
#include <openspace/util/geodetic.h>
#include <cstdint>
#include <cstring>
#include <string>
#include <type_traits>
#include <vector>

using namespace openspace;
using namespace openspace::threedtiles;

namespace {
    const Ellipsoid Wgs84 = Ellipsoid(glm::dvec3(6378137.0, 6378137.0, 6356752.3142));

    const BoundingVolume::Region Region = {
        .west = 0.0,
        .south = 0.0,
        .east = 0.1,
        .north = 0.1,
        .minimumHeight = 100.0,
        .maximumHeight = 200.0
    };

    struct Writer {
        std::vector<uint8_t> bytes;

        template <typename T>
            requires std::is_arithmetic_v<T>
        void add(T value) {
            const size_t offset = bytes.size();
            bytes.resize(offset + sizeof(T));
            std::memcpy(bytes.data() + offset, &value, sizeof(T));
        }
    };

    struct Extension {
        uint8_t id = 0;
        std::vector<uint8_t> data;
    };

    // A quad covering the whole tile, made of the vertices at the south-west, south-east,
    // north-east, and north-west corners
    std::vector<uint8_t> makeTile(const std::vector<Extension>& extensions) {
        Writer w;
        const glm::dvec3 center = Wgs84.cartesianPosition(
            Geodetic3{ { 0.05, 0.05 }, 150.0 }
        );
        w.add(center.x);
        w.add(center.y);
        w.add(center.z);
        w.add(100.f);
        w.add(200.f);
        // Bounding sphere and horizon occlusion point are not used
        for (int i = 0; i < 7; i++) {
            w.add(0.0);
        }

        // Zig-zag encoded deltas of u = [0, max, max, 0], v = [0, 0, max, max], and
        // h = [0, 0, max, max]
        w.add<uint32_t>(4);
        for (const int u : { 0, 65534, 0, 65533 }) {
            w.add(static_cast<uint16_t>(u));
        }
        for (const int v : { 0, 0, 65534, 0 }) {
            w.add(static_cast<uint16_t>(v));
        }
        for (const int h : { 0, 0, 65534, 0 }) {
            w.add(static_cast<uint16_t>(h));
        }

        // Triangles (0, 1, 2) and (0, 2, 3) with high-water-mark encoding
        w.add<uint32_t>(2);
        for (const int i : { 0, 0, 0, 3, 1, 0 }) {
            w.add(static_cast<uint16_t>(i));
        }

        // Edge vertices: west, south, east, north
        for (const std::vector<uint16_t>& edge : std::vector<std::vector<uint16_t>>{
                { 3, 0 }, { 0, 1 }, { 1, 2 }, { 2, 3 } })
        {
            w.add(static_cast<uint32_t>(edge.size()));
            for (const uint16_t i : edge) {
                w.add(i);
            }
        }

        for (const Extension& e : extensions) {
            w.add(e.id);
            w.add(static_cast<uint32_t>(e.data.size()));
            w.bytes.insert(w.bytes.end(), e.data.begin(), e.data.end());
        }
        return w.bytes;
    }

    glm::dvec3 position(const Primitive& primitive, size_t vertex) {
        return glm::dvec3(
            primitive.transform * glm::dvec4(glm::dvec3(primitive.positions[vertex]), 1.0)
        );
    }

    glm::dvec3 expected(double lat, double lon, double height) {
        return Wgs84.cartesianPosition(Geodetic3{ { lat, lon }, height });
    }
} // namespace

TEST_CASE("ThreedTiles QuantizedMesh: Decode a tile", "[threedtiles]") {
    constexpr double SkirtHeight = 50.0;
    const TileContent content =
        decodeQuantizedMesh(makeTile({}), Region, Wgs84, SkirtHeight);

    REQUIRE(content.terrainHeights.has_value());
    CHECK(content.terrainHeights->x == 100.0);
    CHECK(content.terrainHeights->y == 200.0);
    CHECK(content.terrainAvailability.empty());

    REQUIRE(content.primitives.size() == 1);
    const Primitive& primitive = content.primitives[0];
    CHECK(primitive.mode == PrimitiveMode::Triangles);

    // Four vertices plus two skirt vertices for each of the four edges
    REQUIRE(primitive.positions.size() == 12);
    REQUIRE(primitive.normals.size() == 12);
    // Two surface triangles plus two skirt triangles per edge
    REQUIRE(primitive.indices.size() == 30);
    CHECK(
        std::vector<uint32_t>(primitive.indices.begin(), primitive.indices.begin() + 6) ==
        std::vector<uint32_t>{ 0, 1, 2, 0, 2, 3 }
    );

    constexpr double Margin = 0.05;
    const glm::dvec3 southWest = position(primitive, 0);
    const glm::dvec3 northEast = position(primitive, 2);
    CHECK(glm::distance(southWest, expected(0.0, 0.0, 100.0)) < Margin);
    CHECK(glm::distance(northEast, expected(0.1, 0.1, 200.0)) < Margin);

    // The skirt vertices are below the corresponding edge vertices
    bool hasSkirtBelowSouthWest = false;
    for (size_t i = 4; i < primitive.positions.size(); i++) {
        if (glm::distance(position(primitive, i), expected(0.0, 0.0, 50.0)) < Margin) {
            hasSkirtBelowSouthWest = true;
        }
    }
    CHECK(hasSkirtBelowSouthWest);

    // The computed normals of a flat-ish tile point away from the ellipsoid
    const glm::dvec3 up = Wgs84.geodeticSurfaceNormal(Geodetic2{ 0.05, 0.05 });
    CHECK(glm::dot(glm::dvec3(primitive.normals[0]), up) > 0.9);

    REQUIRE(primitive.material == 0);
    CHECK(content.materials[0].isDoubleSided);
}

TEST_CASE("ThreedTiles QuantizedMesh: Extensions", "[threedtiles]") {
    // Oct-encoded normals, all pointing along +x
    Extension normals = { .id = 1 };
    for (int i = 0; i < 4; i++) {
        normals.data.push_back(255);
        normals.data.push_back(128);
    }

    // Metadata with the availability of the next level
    const std::string json =
        R"({"available":[[{"startX":0,"startY":0,"endX":1,"endY":1}]]})";
    Extension metadata = { .id = 4 };
    const uint32_t length = static_cast<uint32_t>(json.size());
    metadata.data.resize(4);
    std::memcpy(metadata.data.data(), &length, 4);
    metadata.data.insert(metadata.data.end(), json.begin(), json.end());

    const TileContent content =
        decodeQuantizedMesh(makeTile({ normals, metadata }), Region, Wgs84, 10.0);
    REQUIRE(content.primitives.size() == 1);
    const Primitive& primitive = content.primitives[0];
    REQUIRE(primitive.normals.size() == 12);
    CHECK(primitive.normals[0].x == Catch::Approx(1.f).margin(0.02));

    REQUIRE(content.terrainAvailability.size() == 1);
    CHECK(content.terrainAvailability[0].first == 1);
    CHECK(content.terrainAvailability[0].second.endX == 1);
    CHECK(content.terrainAvailability[0].second.endY == 1);
}

TEST_CASE("ThreedTiles QuantizedMesh: Decode through the content context",
          "[threedtiles]")
{
    ContentContext context;
    context.ellipsoid = Wgs84;
    context.terrainRegion = Region;
    context.terrainSkirtHeight = 10.0;
    const TileContent content = decodeContent(makeTile({}), context);
    REQUIRE(content.primitives.size() == 1);
    CHECK(content.primitives[0].positions.size() == 12);
}

TEST_CASE("ThreedTiles QuantizedMesh: Truncated tile", "[threedtiles]") {
    std::vector<uint8_t> tile = makeTile({});
    tile.resize(100);
    CHECK_THROWS_AS(decodeQuantizedMesh(tile, Region, Wgs84, 10.0), RuntimeError);
}
