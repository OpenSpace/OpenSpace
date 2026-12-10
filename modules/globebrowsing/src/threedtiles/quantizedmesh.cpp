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

#include <modules/globebrowsing/src/threedtiles/quantizedmesh.h>

#include <modules/globebrowsing/src/threedtiles/tileformats.h>
#include <openspace/json.h>
#include <openspace/misc/exception.h>
#include <openspace/util/ellipsoid.h>
#include <openspace/util/geodetic.h>
#include <algorithm>
#include <cstring>
#include <format>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;

    constexpr double MaximumQuantizedValue = 32767.0;

    constexpr uint8_t ExtensionOctNormals = 1;
    constexpr uint8_t ExtensionMetadata = 4;

    // The default color of terrain, which has no material of its own
    constexpr glm::vec4 TerrainColor = glm::vec4(0.8f, 0.8f, 0.8f, 1.f);

    class Reader {
    public:
        explicit Reader(std::span<const uint8_t> bytes)
            : _bytes(bytes)
        {}

        template <typename T>
        T read() {
            if (_offset + sizeof(T) > _bytes.size()) {
                throw RuntimeError("The quantized-mesh tile is truncated", "ThreedTiles");
            }
            T value;
            std::memcpy(&value, _bytes.data() + _offset, sizeof(T));
            _offset += sizeof(T);
            return value;
        }

        std::span<const uint8_t> readBytes(size_t n) {
            if (_offset + n > _bytes.size()) {
                throw RuntimeError("The quantized-mesh tile is truncated", "ThreedTiles");
            }
            const std::span<const uint8_t> result = _bytes.subspan(_offset, n);
            _offset += n;
            return result;
        }

        void align(size_t alignment) {
            _offset = (_offset + alignment - 1) / alignment * alignment;
        }

        size_t remaining() const {
            return _offset < _bytes.size() ? _bytes.size() - _offset : 0;
        }

    private:
        std::span<const uint8_t> _bytes;
        size_t _offset = 0;
    };

    int zigZagDecode(uint16_t value) {
        return static_cast<int>(value >> 1) ^ -static_cast<int>(value & 1);
    }

    std::vector<uint32_t> readIndexList(Reader& reader, size_t count, bool is32Bit) {
        std::vector<uint32_t> indices(count);
        for (size_t i = 0; i < count; i++) {
            indices[i] = is32Bit ? reader.read<uint32_t>() : reader.read<uint16_t>();
        }
        return indices;
    }

    std::vector<glm::vec3> computeNormals(const std::vector<glm::vec3>& positions,
                                          const std::vector<uint32_t>& indices)
    {
        std::vector<glm::vec3> normals(positions.size(), glm::vec3(0.f));
        for (size_t i = 0; i + 2 < indices.size(); i += 3) {
            const glm::vec3& a = positions[indices[i]];
            const glm::vec3& b = positions[indices[i + 1]];
            const glm::vec3& c = positions[indices[i + 2]];
            // The length of the cross product weights the normal by the triangle's area
            const glm::vec3 n = glm::cross(b - a, c - a);
            normals[indices[i]] += n;
            normals[indices[i + 1]] += n;
            normals[indices[i + 2]] += n;
        }
        for (glm::vec3& n : normals) {
            const float length = glm::length(n);
            n = length > 0.f ? n / length : glm::vec3(0.f, 0.f, 1.f);
        }
        return normals;
    }
} // namespace

namespace openspace::threedtiles {

TileContent decodeQuantizedMesh(std::span<const uint8_t> bytes,
                                const BoundingVolume::Region& region,
                                const Ellipsoid& ellipsoid, double skirtHeight)
{
    Reader reader = Reader(bytes);

    // Header
    const double centerX = reader.read<double>();
    const double centerY = reader.read<double>();
    const double centerZ = reader.read<double>();
    const glm::dvec3 center = glm::dvec3(centerX, centerY, centerZ);
    const double minimumHeight = reader.read<float>();
    const double maximumHeight = reader.read<float>();
    // Bounding sphere (4 doubles) and horizon occlusion point (3 doubles)
    reader.readBytes(7 * sizeof(double));

    // Vertex data
    const uint32_t vertexCount = reader.read<uint32_t>();
    std::vector<uint16_t> u(vertexCount);
    std::vector<uint16_t> v(vertexCount);
    std::vector<uint16_t> h(vertexCount);
    for (uint16_t& value : u) {
        value = reader.read<uint16_t>();
    }
    for (uint16_t& value : v) {
        value = reader.read<uint16_t>();
    }
    for (uint16_t& value : h) {
        value = reader.read<uint16_t>();
    }
    int uAccumulated = 0;
    int vAccumulated = 0;
    int hAccumulated = 0;
    for (uint32_t i = 0; i < vertexCount; i++) {
        uAccumulated += zigZagDecode(u[i]);
        vAccumulated += zigZagDecode(v[i]);
        hAccumulated += zigZagDecode(h[i]);
        u[i] = static_cast<uint16_t>(uAccumulated);
        v[i] = static_cast<uint16_t>(vAccumulated);
        h[i] = static_cast<uint16_t>(hAccumulated);
    }

    // Index data, which is padded to the size of the indices
    const bool is32Bit = vertexCount > 65536;
    reader.align(is32Bit ? 4 : 2);
    const uint32_t triangleCount = reader.read<uint32_t>();
    std::vector<uint32_t> indices =
        readIndexList(reader, static_cast<size_t>(triangleCount) * 3, is32Bit);
    // The indices are encoded with the high-water-mark encoding
    uint32_t highest = 0;
    for (uint32_t& index : indices) {
        const uint32_t code = index;
        index = highest - code;
        if (code == 0) {
            highest++;
        }
        if (index >= vertexCount) {
            throw RuntimeError("Quantized-mesh index out of range", "ThreedTiles");
        }
    }

    // Edge indices in the order west, south, east, north
    std::array<std::vector<uint32_t>, 4> edges;
    for (std::vector<uint32_t>& edge : edges) {
        const uint32_t count = reader.read<uint32_t>();
        edge = readIndexList(reader, count, is32Bit);
        for (uint32_t index : edge) {
            if (index >= vertexCount) {
                throw RuntimeError(
                    "Quantized-mesh edge index out of range",
                    "ThreedTiles"
                );
            }
        }
    }

    TileContent content;
    content.terrainHeights = glm::dvec2(minimumHeight, maximumHeight);

    // Extensions
    std::vector<glm::vec3> octNormals;
    while (reader.remaining() >= 5) {
        const uint8_t id = reader.read<uint8_t>();
        const uint32_t length = reader.read<uint32_t>();
        const std::span<const uint8_t> data = reader.readBytes(length);
        if (id == ExtensionOctNormals && data.size() >= vertexCount * 2) {
            octNormals.resize(vertexCount);
            for (uint32_t i = 0; i < vertexCount; i++) {
                octNormals[i] = octDecode(data[i * 2], data[i * 2 + 1], 255.f);
            }
        }
        else if (id == ExtensionMetadata && data.size() >= 4) {
            uint32_t jsonLength = 0;
            std::memcpy(&jsonLength, data.data(), 4);
            if (4 + jsonLength > data.size()) {
                throw RuntimeError("Malformed quantized-mesh metadata", "ThreedTiles");
            }
            const std::string_view text = std::string_view(
                reinterpret_cast<const char*>(data.data() + 4),
                jsonLength
            );
            try {
                const nlohmann::json metadata = nlohmann::json::parse(text);
                if (metadata.contains("available")) {
                    int levelOffset = 1;
                    for (const nlohmann::json& ranges : metadata["available"]) {
                        for (const nlohmann::json& r : ranges) {
                            content.terrainAvailability.emplace_back(
                                levelOffset,
                                TerrainLayer::Range {
                                    .startX = r.at("startX").get<int>(),
                                    .startY = r.at("startY").get<int>(),
                                    .endX = r.at("endX").get<int>(),
                                    .endY = r.at("endY").get<int>()
                                }
                            );
                        }
                        levelOffset++;
                    }
                }
            }
            catch (const nlohmann::json::exception& e) {
                throw RuntimeError(
                    std::format("Invalid quantized-mesh metadata: {}", e.what()),
                    "ThreedTiles"
                );
            }
        }
    }

    // Convert the quantized coordinates into positions relative to the tile center
    const double east = region.east < region.west ?
        region.east + 2.0 * glm::pi<double>() :
        region.east;
    Primitive primitive;
    primitive.transform = glm::translate(glm::dmat4(1.0), center);
    primitive.positions.resize(vertexCount);
    std::vector<glm::dvec3> surfaceNormals(vertexCount);
    for (uint32_t i = 0; i < vertexCount; i++) {
        const Geodetic2 geodetic = {
            .lat = region.south +
                v[i] / MaximumQuantizedValue * (region.north - region.south),
            .lon = region.west + u[i] / MaximumQuantizedValue * (east - region.west)
        };
        const double height =
            minimumHeight +
            h[i] / MaximumQuantizedValue * (maximumHeight - minimumHeight);
        const glm::dvec3 p = ellipsoid.cartesianPosition({ geodetic, height });
        primitive.positions[i] = glm::vec3(p - center);
        surfaceNormals[i] = ellipsoid.geodeticSurfaceNormal(geodetic);
    }
    primitive.indices = std::move(indices);
    primitive.normals = octNormals.empty() ?
        computeNormals(primitive.positions, primitive.indices) :
        std::move(octNormals);

    // Skirts. The edge vertices are sorted so that the skirt triangles face outwards
    const auto byU = [&u](uint32_t a, uint32_t b) { return u[a] < u[b]; };
    const auto byV = [&v](uint32_t a, uint32_t b) { return v[a] < v[b]; };
    std::sort(edges[0].begin(), edges[0].end(), byV); // West, south to north
    std::sort(edges[1].rbegin(), edges[1].rend(), byU); // South, east to west
    std::sort(edges[2].rbegin(), edges[2].rend(), byV); // East, north to south
    std::sort(edges[3].begin(), edges[3].end(), byU); // North, west to east
    for (const std::vector<uint32_t>& edge : edges) {
        const uint32_t firstSkirtVertex =
            static_cast<uint32_t>(primitive.positions.size());
        for (uint32_t index : edge) {
            const glm::dvec3 offset = surfaceNormals[index] * skirtHeight;
            primitive.positions.push_back(primitive.positions[index] - glm::vec3(offset));
            primitive.normals.push_back(primitive.normals[index]);
        }
        for (size_t j = 0; j + 1 < edge.size(); j++) {
            const uint32_t a = edge[j];
            const uint32_t b = edge[j + 1];
            const uint32_t skirtA = firstSkirtVertex + static_cast<uint32_t>(j);
            const uint32_t skirtB = skirtA + 1;
            primitive.indices.insert(primitive.indices.end(), { a, b, skirtB });
            primitive.indices.insert(primitive.indices.end(), { a, skirtB, skirtA });
        }
    }

    Material material;
    material.baseColorFactor = TerrainColor;
    // Rendering both sides keeps the skirts visible regardless of their winding
    material.isDoubleSided = true;
    content.materials.push_back(material);
    primitive.material = 0;
    content.primitives.push_back(std::move(primitive));
    return content;
}

} // namespace openspace::threedtiles
