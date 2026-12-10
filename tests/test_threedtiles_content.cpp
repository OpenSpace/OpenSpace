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

#include <modules/globebrowsing/src/threedtiles/gltfloader.h>
#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <modules/globebrowsing/src/threedtiles/tileformats.h>
#include <openspace/misc/exception.h>
#include <cstdint>
#include <cstring>
#include <format>
#include <string>
#include <type_traits>
#include <vector>

using namespace openspace;
using namespace openspace::threedtiles;

namespace {
    // Little-endian binary writer for the synthetic test files
    struct Writer {
        std::vector<uint8_t> bytes;

        template <typename T>
            requires std::is_arithmetic_v<T>
        void add(T value) {
            const size_t offset = bytes.size();
            bytes.resize(offset + sizeof(T));
            std::memcpy(bytes.data() + offset, &value, sizeof(T));
        }

        void addText(std::string_view text) {
            bytes.insert(bytes.end(), text.begin(), text.end());
        }

        void addBytes(const std::vector<uint8_t>& data) {
            bytes.insert(bytes.end(), data.begin(), data.end());
        }

        void pad(size_t alignment, uint8_t value = 0) {
            while (bytes.size() % alignment != 0) {
                bytes.push_back(value);
            }
        }
    };

    std::vector<uint8_t> makeGlb(std::string json, std::vector<uint8_t> binary) {
        while (json.size() % 4 != 0) {
            json += ' ';
        }
        while (binary.size() % 4 != 0) {
            binary.push_back(0);
        }
        const uint32_t total = static_cast<uint32_t>(
            12 + 8 + json.size() + (binary.empty() ? 0 : 8 + binary.size())
        );

        Writer w;
        w.add<uint32_t>(0x46546C67); // glTF
        w.add<uint32_t>(2);
        w.add<uint32_t>(total);
        w.add<uint32_t>(static_cast<uint32_t>(json.size()));
        w.add<uint32_t>(0x4E4F534A); // JSON
        w.addText(json);
        if (!binary.empty()) {
            w.add<uint32_t>(static_cast<uint32_t>(binary.size()));
            w.add<uint32_t>(0x004E4942); // BIN
            w.addBytes(binary);
        }
        return w.bytes;
    }

    // A single triangle (0,0,0), (1,0,0), (0,1,0) in a node translated by (1,2,3)
    std::vector<uint8_t> triangleGlb() {
        Writer bin;
        for (const float v : { 0.f, 0.f, 0.f, 1.f, 0.f, 0.f, 0.f, 1.f, 0.f }) {
            bin.add(v);
        }
        for (const int i : { 0, 1, 2 }) {
            bin.add(static_cast<uint16_t>(i));
        }
        const std::string json = R"({
          "asset": { "version": "2.0" },
          "scene": 0,
          "scenes": [ { "nodes": [0] } ],
          "nodes": [ { "mesh": 0, "translation": [1, 2, 3] } ],
          "meshes": [ { "primitives": [ {
            "attributes": { "POSITION": 0 }, "indices": 1, "material": 0
          } ] } ],
          "materials": [ {
            "pbrMetallicRoughness": { "baseColorFactor": [1, 0, 0, 0.5] },
            "alphaMode": "BLEND",
            "doubleSided": true,
            "extensions": { "KHR_materials_unlit": {} }
          } ],
          "buffers": [ { "byteLength": 42 } ],
          "bufferViews": [
            { "buffer": 0, "byteOffset": 0, "byteLength": 36 },
            { "buffer": 0, "byteOffset": 36, "byteLength": 6 }
          ],
          "accessors": [
            { "bufferView": 0, "componentType": 5126, "count": 3, "type": "VEC3",
              "min": [0, 0, 0], "max": [1, 1, 0] },
            { "bufferView": 1, "componentType": 5123, "count": 3, "type": "SCALAR" }
          ]
        })";
        return makeGlb(json, bin.bytes);
    }

    // Writes the feature table JSON so that the following section is aligned to 8 bytes
    std::string paddedJson(std::string json, size_t offset) {
        while ((offset + json.size()) % 8 != 0) {
            json += ' ';
        }
        return json;
    }

    std::vector<uint8_t> makePnts(const std::vector<glm::vec3>& positions,
                                  const std::vector<glm::u8vec3>& colors,
                                  const glm::dvec3& rtc)
    {
        const size_t colorOffset = positions.size() * sizeof(glm::vec3);
        const std::string json = paddedJson(
            std::format(
                R"({{"POINTS_LENGTH":{},"RTC_CENTER":[{},{},{}],)"
                R"("POSITION":{{"byteOffset":0}},"RGB":{{"byteOffset":{}}}}})",
                positions.size(), rtc.x, rtc.y, rtc.z, colorOffset
            ),
            28
        );
        Writer binary;
        for (const glm::vec3& p : positions) {
            binary.add(p.x);
            binary.add(p.y);
            binary.add(p.z);
        }
        for (const glm::u8vec3& c : colors) {
            binary.add(c.r);
            binary.add(c.g);
            binary.add(c.b);
        }
        binary.pad(8);

        Writer w;
        w.addText("pnts");
        w.add<uint32_t>(1);
        w.add<uint32_t>(static_cast<uint32_t>(28 + json.size() + binary.bytes.size()));
        w.add<uint32_t>(static_cast<uint32_t>(json.size()));
        w.add<uint32_t>(static_cast<uint32_t>(binary.bytes.size()));
        w.add<uint32_t>(0);
        w.add<uint32_t>(0);
        w.addText(json);
        w.addBytes(binary.bytes);
        return w.bytes;
    }

    glm::dvec3 transformed(const Primitive& primitive, size_t vertex,
                           const glm::mat4& instance = glm::mat4(1.f))
    {
        const glm::vec4 p = instance * glm::vec4(primitive.positions[vertex], 1.f);
        return glm::dvec3(primitive.transform * glm::dvec4(p));
    }

    void checkVector(const glm::dvec3& actual, const glm::dvec3& expected) {
        CHECK(actual.x == Catch::Approx(expected.x).margin(1e-5));
        CHECK(actual.y == Catch::Approx(expected.y).margin(1e-5));
        CHECK(actual.z == Catch::Approx(expected.z).margin(1e-5));
    }
} // namespace

TEST_CASE("ThreedTiles Content: Binary glTF", "[threedtiles]") {
    const std::vector<uint8_t> glb = triangleGlb();
    const GlbChunks chunks = parseGlb(glb);
    CHECK(chunks.json.starts_with("{"));
    CHECK(chunks.binary.size() == 44);

    const TileContent content = decodeContent(glb, ContentContext());
    REQUIRE(content.primitives.size() == 1);
    const Primitive& primitive = content.primitives[0];
    CHECK(primitive.mode == PrimitiveMode::Triangles);
    REQUIRE(primitive.positions.size() == 3);
    CHECK(primitive.indices == std::vector<uint32_t>{ 0, 1, 2 });
    CHECK(primitive.normals.empty());
    CHECK(primitive.texcoords.empty());

    // The node translation is applied first, then the conversion from Y-up to Z-up
    checkVector(transformed(primitive, 0), glm::dvec3(1.0, -3.0, 2.0));
    checkVector(transformed(primitive, 2), glm::dvec3(1.0, -3.0, 3.0));

    REQUIRE(primitive.material == 0);
    const Material& material = content.materials[0];
    CHECK(material.baseColorFactor.r == 1.f);
    CHECK(material.baseColorFactor.a == 0.5f);
    CHECK(material.alphaMode == AlphaMode::Blend);
    CHECK(material.isDoubleSided);
    CHECK(material.isUnlit);
}

TEST_CASE("ThreedTiles Content: glTF up axis", "[threedtiles]") {
    ContentContext context;
    context.gltfUpAxis = UpAxis::Z;
    const TileContent content = decodeContent(triangleGlb(), context);
    REQUIRE(content.primitives.size() == 1);
    checkVector(transformed(content.primitives[0], 2), glm::dvec3(1.0, 3.0, 3.0));
}

TEST_CASE("ThreedTiles Content: Quantized and sparse glTF attributes", "[threedtiles]") {
    // Positions as shorts with a stride of 8 bytes, texture coordinates as normalized
    // unsigned bytes with a stride of 4 bytes
    Writer bin;
    for (const int v : { 0, 0, 0, 0, 100, 0, 0, 0, 0, 100, 0, 0 }) {
        bin.add(static_cast<int16_t>(v));
    }
    for (const int v : { 0, 0, 0, 0, 255, 0, 0, 0, 0, 255, 0, 0 }) {
        bin.add(static_cast<uint8_t>(v));
    }
    // Sparse normals: only vertex 2 is overridden
    bin.add<uint32_t>(2);
    for (const float v : { 0.f, 0.f, 1.f }) {
        bin.add(v);
    }
    const std::string json = R"({
      "asset": { "version": "2.0" },
      "extensionsUsed": [ "KHR_mesh_quantization" ],
      "extensionsRequired": [ "KHR_mesh_quantization" ],
      "nodes": [ { "mesh": 0 } ],
      "meshes": [ { "primitives": [ { "attributes": {
        "POSITION": 0, "TEXCOORD_0": 1, "NORMAL": 2
      } } ] } ],
      "buffers": [ { "byteLength": 52 } ],
      "bufferViews": [
        { "buffer": 0, "byteOffset": 0, "byteLength": 24, "byteStride": 8 },
        { "buffer": 0, "byteOffset": 24, "byteLength": 12, "byteStride": 4 },
        { "buffer": 0, "byteOffset": 36, "byteLength": 4 },
        { "buffer": 0, "byteOffset": 40, "byteLength": 12 }
      ],
      "accessors": [
        { "bufferView": 0, "componentType": 5122, "count": 3, "type": "VEC3" },
        { "bufferView": 1, "componentType": 5121, "normalized": true, "count": 3,
          "type": "VEC2" },
        { "componentType": 5126, "count": 3, "type": "VEC3",
          "sparse": {
            "count": 1,
            "indices": { "bufferView": 2, "componentType": 5125 },
            "values": { "bufferView": 3 }
          } }
      ]
    })";

    ContentContext context;
    context.gltfUpAxis = UpAxis::Z;
    const TileContent content = decodeContent(makeGlb(json, bin.bytes), context);
    REQUIRE(content.primitives.size() == 1);
    const Primitive& primitive = content.primitives[0];
    CHECK(primitive.indices.empty());
    REQUIRE(primitive.positions.size() == 3);
    CHECK(primitive.positions[1] == glm::vec3(100.f, 0.f, 0.f));
    REQUIRE(primitive.texcoords.size() == 3);
    CHECK(primitive.texcoords[1].x == Catch::Approx(1.f));
    CHECK(primitive.texcoords[2].y == Catch::Approx(1.f));
    REQUIRE(primitive.normals.size() == 3);
    CHECK(primitive.normals[2] == glm::vec3(0.f, 0.f, 1.f));
}

TEST_CASE("ThreedTiles Content: Unsupported required extension", "[threedtiles]") {
    const std::string json = R"({
      "asset": { "version": "2.0" },
      "extensionsRequired": [ "EXT_unknown_extension" ]
    })";
    CHECK_THROWS_AS(decodeContent(makeGlb(json, {}), ContentContext()), RuntimeError);
}

TEST_CASE("ThreedTiles Content: External tileset", "[threedtiles]") {
    const std::string json = R"({
      "asset": { "version": "1.0" },
      "geometricError": 10,
      "root": { "boundingVolume": { "sphere": [0,0,0,1] }, "geometricError": 0 }
    })";
    const std::vector<uint8_t> bytes(json.begin(), json.end());
    const TileContent content = decodeContent(bytes, ContentContext());
    REQUIRE(content.externalTileset.has_value());
    CHECK(content.primitives.empty());
}

TEST_CASE("ThreedTiles Content: Batched 3D Model", "[threedtiles]") {
    const std::vector<uint8_t> glb = triangleGlb();
    const std::string json =
        paddedJson(R"({"BATCH_LENGTH":0,"RTC_CENTER":[10,20,30]})", 28);

    Writer w;
    w.addText("b3dm");
    w.add<uint32_t>(1);
    w.add<uint32_t>(static_cast<uint32_t>(28 + json.size() + glb.size()));
    w.add<uint32_t>(static_cast<uint32_t>(json.size()));
    w.add<uint32_t>(0);
    w.add<uint32_t>(0);
    w.add<uint32_t>(0);
    w.addText(json);
    w.addBytes(glb);

    const TileContent content = decodeContent(w.bytes, ContentContext());
    REQUIRE(content.primitives.size() == 1);
    // The RTC center is applied after the glTF transforms
    checkVector(transformed(content.primitives[0], 0), glm::dvec3(11.0, 17.0, 32.0));
}

TEST_CASE("ThreedTiles Content: Point cloud", "[threedtiles]") {
    const std::vector<uint8_t> pnts = makePnts(
        { glm::vec3(1.f, 0.f, 0.f), glm::vec3(3.f, 0.f, 0.f) },
        { glm::u8vec3(255, 0, 0), glm::u8vec3(0, 255, 0) },
        glm::dvec3(100.0, 0.0, 0.0)
    );
    const TileContent content = decodeContent(pnts, ContentContext());
    REQUIRE(content.primitives.size() == 1);
    const Primitive& points = content.primitives[0];
    CHECK(points.mode == PrimitiveMode::Points);
    REQUIRE(points.positions.size() == 2);
    checkVector(transformed(points, 0), glm::dvec3(101.0, 0.0, 0.0));
    checkVector(transformed(points, 1), glm::dvec3(103.0, 0.0, 0.0));
    REQUIRE(points.colors.size() == 2);
    CHECK(points.colors[0] == glm::vec4(1.f, 0.f, 0.f, 1.f));
    CHECK(points.colors[1] == glm::vec4(0.f, 1.f, 0.f, 1.f));
    REQUIRE(points.material == 0);
    CHECK(content.materials[0].isUnlit);
}

TEST_CASE("ThreedTiles Content: Composite", "[threedtiles]") {
    const std::vector<uint8_t> a = makePnts(
        { glm::vec3(0.f) },
        { glm::u8vec3(255) },
        glm::dvec3(0.0)
    );
    const std::vector<uint8_t> b = makePnts(
        { glm::vec3(1.f), glm::vec3(2.f) },
        { glm::u8vec3(0), glm::u8vec3(0) },
        glm::dvec3(0.0)
    );

    Writer w;
    w.addText("cmpt");
    w.add<uint32_t>(1);
    w.add<uint32_t>(static_cast<uint32_t>(16 + a.size() + b.size()));
    w.add<uint32_t>(2);
    w.addBytes(a);
    w.addBytes(b);

    const TileContent content = decodeContent(w.bytes, ContentContext());
    REQUIRE(content.primitives.size() == 2);
    CHECK(content.primitives[0].positions.size() == 1);
    CHECK(content.primitives[1].positions.size() == 2);
    // The material indices are adjusted when the contents are combined
    CHECK(content.primitives[0].material != content.primitives[1].material);
}

TEST_CASE("ThreedTiles Content: Instanced 3D Model", "[threedtiles]") {
    const std::vector<uint8_t> glb = triangleGlb();
    const std::string json = paddedJson(
        R"({"INSTANCES_LENGTH":2,"POSITION":{"byteOffset":0}})",
        32
    );
    Writer binary;
    for (const float v : { 10.f, 0.f, 0.f, 20.f, 0.f, 0.f }) {
        binary.add(v);
    }
    binary.pad(8);

    Writer w;
    w.addText("i3dm");
    w.add<uint32_t>(1);
    w.add<uint32_t>(
        static_cast<uint32_t>(32 + json.size() + binary.bytes.size() + glb.size())
    );
    w.add<uint32_t>(static_cast<uint32_t>(json.size()));
    w.add<uint32_t>(static_cast<uint32_t>(binary.bytes.size()));
    w.add<uint32_t>(0);
    w.add<uint32_t>(0);
    w.add<uint32_t>(1); // The glTF is embedded
    w.addText(json);
    w.addBytes(binary.bytes);
    w.addBytes(glb);

    const TileContent content = decodeContent(w.bytes, ContentContext());
    REQUIRE(content.primitives.size() == 1);
    const Primitive& primitive = content.primitives[0];
    REQUIRE(primitive.instanceTransforms.size() == 2);
    // The glTF transforms are applied before the instance transforms
    checkVector(
        transformed(primitive, 0, primitive.instanceTransforms[0]),
        glm::dvec3(11.0, -3.0, 2.0)
    );
    checkVector(
        transformed(primitive, 0, primitive.instanceTransforms[1]),
        glm::dvec3(21.0, -3.0, 2.0)
    );
}

TEST_CASE("ThreedTiles Content: Oct-encoded normals", "[threedtiles]") {
    const glm::vec3 up = octDecode(127.5f, 127.5f, 255.f);
    CHECK(up.z == Catch::Approx(1.f).margin(1e-2));
    const glm::vec3 x = octDecode(255.f, 127.5f, 255.f);
    CHECK(x.x == Catch::Approx(1.f).margin(1e-2));
}

TEST_CASE("ThreedTiles Content: Invalid content", "[threedtiles]") {
    const std::vector<uint8_t> garbage = { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12 };
    CHECK_THROWS_AS(decodeContent(garbage, ContentContext()), RuntimeError);

    // A b3dm whose sections exceed the tile
    Writer w;
    w.addText("b3dm");
    w.add<uint32_t>(1);
    w.add<uint32_t>(28);
    w.add<uint32_t>(1000);
    w.add<uint32_t>(0);
    w.add<uint32_t>(0);
    w.add<uint32_t>(0);
    CHECK_THROWS_AS(decodeContent(w.bytes, ContentContext()), RuntimeError);
}
