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

#include <modules/globebrowsing/src/threedtiles/tileformats.h>

#include <modules/globebrowsing/src/threedtiles/dracodecoder.h>
#include <modules/globebrowsing/src/threedtiles/gltfloader.h>
#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/json.h>
#include <openspace/misc/exception.h>
#include <openspace/util/geodetic.h>
#include <algorithm>
#include <cstring>
#include <format>
#include <optional>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;
    using json = nlohmann::json;

    // See the comment in `readB3dmHeader`
    constexpr uint32_t LegacyHeaderThreshold = 570425344;

    uint32_t readU32(std::span<const uint8_t> bytes, size_t offset) {
        if (offset + 4 > bytes.size()) {
            throw RuntimeError("Unexpected end of tile data", "ThreedTiles");
        }
        uint32_t value = 0;
        std::memcpy(&value, bytes.data() + offset, 4);
        return value;
    }

    // The sections of a tile with feature and batch tables
    struct Sections {
        json featureTable;
        std::span<const uint8_t> featureTableBinary;
        std::span<const uint8_t> body;
    };

    Sections readSections(std::span<const uint8_t> bytes, size_t headerSize,
                          uint32_t ftJsonLength, uint32_t ftBinaryLength,
                          uint32_t btJsonLength, uint32_t btBinaryLength)
    {
        const size_t length = std::min<size_t>(readU32(bytes, 8), bytes.size());
        const size_t ftJsonStart = headerSize;
        const size_t ftBinaryStart = ftJsonStart + ftJsonLength;
        const size_t bodyStart = ftBinaryStart + ftBinaryLength + btJsonLength +
            btBinaryLength;
        if (bodyStart > length) {
            throw RuntimeError("Tile sections exceed the tile size", "ThreedTiles");
        }

        Sections result;
        if (ftJsonLength > 0) {
            const std::string_view text = std::string_view(
                reinterpret_cast<const char*>(bytes.data() + ftJsonStart),
                ftJsonLength
            );
            try {
                result.featureTable = json::parse(text);
            }
            catch (const json::exception& e) {
                throw RuntimeError(
                    std::format("Invalid feature table: {}", e.what()),
                    "ThreedTiles"
                );
            }
        }
        else {
            result.featureTable = json::object();
        }
        result.featureTableBinary = bytes.subspan(ftBinaryStart, ftBinaryLength);
        result.body = bytes.subspan(bodyStart, length - bodyStart);
        return result;
    }

    size_t featureComponentSize(const std::string& type) {
        if (type == "BYTE" || type == "UNSIGNED_BYTE") {
            return 1;
        }
        if (type == "SHORT" || type == "UNSIGNED_SHORT") {
            return 2;
        }
        if (type == "INT" || type == "UNSIGNED_INT" || type == "FLOAT") {
            return 4;
        }
        if (type == "DOUBLE") {
            return 8;
        }
        throw RuntimeError(
            std::format("Invalid component type '{}'", type),
            "ThreedTiles"
        );
    }

    double readFeatureComponent(const uint8_t* data, const std::string& type) {
        if (type == "BYTE") {
            int8_t v = 0;
            std::memcpy(&v, data, 1);
            return v;
        }
        if (type == "UNSIGNED_BYTE") {
            return *data;
        }
        if (type == "SHORT") {
            int16_t v = 0;
            std::memcpy(&v, data, 2);
            return v;
        }
        if (type == "UNSIGNED_SHORT") {
            uint16_t v = 0;
            std::memcpy(&v, data, 2);
            return v;
        }
        if (type == "INT") {
            int32_t v = 0;
            std::memcpy(&v, data, 4);
            return v;
        }
        if (type == "UNSIGNED_INT") {
            uint32_t v = 0;
            std::memcpy(&v, data, 4);
            return v;
        }
        if (type == "FLOAT") {
            float v = 0.f;
            std::memcpy(&v, data, 4);
            return v;
        }
        double v = 0.0;
        std::memcpy(&v, data, 8);
        return v;
    }

    // Reads a feature table property that is either given inline in the JSON or as a
    // reference into the binary body. Returns `count * nComponents` values, or nothing
    // if the property does not exist
    std::optional<std::vector<double>> readProperty(const Sections& s,
                                                    const std::string& name,
                                                    size_t count, int nComponents,
                                                    const std::string& defaultType)
    {
        if (!s.featureTable.contains(name)) {
            return std::nullopt;
        }
        const json& property = s.featureTable[name];
        const size_t nValues = count * nComponents;
        std::vector<double> values(nValues);
        if (property.is_array()) {
            if (property.size() < nValues) {
                throw RuntimeError(
                    std::format("Feature table property '{}' is too short", name),
                    "ThreedTiles"
                );
            }
            for (size_t i = 0; i < nValues; i++) {
                values[i] = property[i].get<double>();
            }
            return values;
        }
        if (property.is_number()) {
            values[0] = property.get<double>();
            return values;
        }
        if (property.is_boolean()) {
            values[0] = property.get<bool>() ? 1.0 : 0.0;
            return values;
        }

        const size_t offset = property.at("byteOffset").get<size_t>();
        const std::string type = property.value("componentType", defaultType);
        const size_t size = featureComponentSize(type);
        if (offset + nValues * size > s.featureTableBinary.size()) {
            throw RuntimeError(
                std::format("Feature table property '{}' exceeds the binary body", name),
                "ThreedTiles"
            );
        }
        for (size_t i = 0; i < nValues; i++) {
            values[i] =
                readFeatureComponent(
                    s.featureTableBinary.data() + offset + i * size,
                    type
                );
        }
        return values;
    }

    glm::dvec3 readVec3(const Sections& s, const std::string& name,
                        const glm::dvec3& defaultValue)
    {
        const std::optional<std::vector<double>> v = readProperty(s, name, 1, 3, "FLOAT");
        return v.has_value() ? glm::dvec3((*v)[0], (*v)[1], (*v)[2]) : defaultValue;
    }

    size_t readCount(const Sections& s, const std::string& name) {
        const std::optional<std::vector<double>> v =
            readProperty(s, name, 1, 1, "UNSIGNED_INT");
        if (!v.has_value()) {
            throw RuntimeError(
                std::format("Feature table is missing '{}'", name),
                "ThreedTiles"
            );
        }
        return static_cast<size_t>((*v)[0]);
    }

    // Reads per-feature positions, either as floats or quantized
    std::vector<glm::dvec3> readPositions(const Sections& s, size_t count) {
        std::vector<glm::dvec3> positions(count);
        if (std::optional<std::vector<double>> p =
                readProperty(s, "POSITION", count, 3, "FLOAT"))
        {
            for (size_t i = 0; i < count; i++) {
                positions[i] = glm::dvec3((*p)[i * 3], (*p)[i * 3 + 1], (*p)[i * 3 + 2]);
            }
            return positions;
        }
        if (std::optional<std::vector<double>> q =
                readProperty(s, "POSITION_QUANTIZED", count, 3, "UNSIGNED_SHORT"))
        {
            const glm::dvec3 offset =
                readVec3(s, "QUANTIZED_VOLUME_OFFSET", glm::dvec3(0.0));
            const glm::dvec3 scale =
                readVec3(s, "QUANTIZED_VOLUME_SCALE", glm::dvec3(1.0));
            for (size_t i = 0; i < count; i++) {
                const glm::dvec3 v =
                    glm::dvec3((*q)[i * 3], (*q)[i * 3 + 1], (*q)[i * 3 + 2]);
                positions[i] = offset + v / 65535.0 * scale;
            }
            return positions;
        }
        throw RuntimeError("Feature table has no positions", "ThreedTiles");
    }

    glm::dvec3 centroid(const std::vector<glm::dvec3>& positions) {
        glm::dvec3 sum = glm::dvec3(0.0);
        for (const glm::dvec3& p : positions) {
            sum += p;
        }
        return positions.empty() ? sum : sum / static_cast<double>(positions.size());
    }

    // Returns the rotation of the east-north-up frame at the \p position
    glm::dmat3 eastNorthUp(const glm::dvec3& position, const Ellipsoid& ellipsoid) {
        if (glm::length(position) < 1.0) {
            return glm::dmat3(1.0);
        }
        const Geodetic2 geodetic = ellipsoid.cartesianToGeodetic2(position);
        const glm::dvec3 up = ellipsoid.geodeticSurfaceNormal(geodetic);
        const glm::dvec3 east =
            glm::normalize(
                glm::dvec3(-std::sin(geodetic.lon), std::cos(geodetic.lon), 0.0)
            );
        const glm::dvec3 north = glm::cross(up, east);
        return glm::dmat3(east, north, up);
    }

    // Transforms the vertices of the primitive by its transform so that the primitive
    // can be instanced in the tile's coordinate frame
    void bakeTransform(Primitive& primitive) {
        const glm::dmat4& m = primitive.transform;
        const glm::dmat3 normalMatrix = glm::transpose(glm::inverse(glm::dmat3(m)));
        for (glm::vec3& p : primitive.positions) {
            p = glm::vec3(m * glm::dvec4(p, 1.0));
        }
        for (glm::vec3& n : primitive.normals) {
            n = glm::vec3(glm::normalize(normalMatrix * glm::dvec3(n)));
        }
        primitive.transform = glm::dmat4(1.0);
    }

    struct B3dmHeader {
        size_t size = 28;
        uint32_t ftJsonLength = 0;
        uint32_t ftBinaryLength = 0;
        uint32_t btJsonLength = 0;
        uint32_t btBinaryLength = 0;
    };

    B3dmHeader readB3dmHeader(std::span<const uint8_t> bytes) {
        B3dmHeader header;
        header.ftJsonLength = readU32(bytes, 12);
        header.ftBinaryLength = readU32(bytes, 16);
        header.btJsonLength = readU32(bytes, 20);
        header.btBinaryLength = readU32(bytes, 24);

        // Older tiles use one of two legacy headers:
        //   [batchLength] [batchTableByteLength]
        //   [batchTableJsonByteLength] [batchTableBinaryByteLength] [batchLength]
        // In the first case, the field read as `btJsonLength` contains the start of the
        // JSON (a quotation mark, 0x22) or the glTF magic, so it is at least 0x22000000.
        // The second case is detected the same way in the `btBinaryLength` field
        if (header.btJsonLength >= LegacyHeaderThreshold) {
            header.size = 20;
            header.btJsonLength = header.ftBinaryLength;
            header.btBinaryLength = 0;
            header.ftJsonLength = 0;
            header.ftBinaryLength = 0;
        }
        else if (header.btBinaryLength >= LegacyHeaderThreshold) {
            header.size = 24;
            header.btJsonLength = header.ftJsonLength;
            header.btBinaryLength = header.ftBinaryLength;
            header.ftJsonLength = 0;
            header.ftBinaryLength = 0;
        }
        return header;
    }

    // Decodes the point cloud's attributes that are compressed with Draco
    void decodeDracoPoints(const Sections& s, const json& extension, Primitive& points,
                           std::vector<glm::dvec3>& positions)
    {
        const size_t offset = extension.at("byteOffset").get<size_t>();
        const size_t length = extension.at("byteLength").get<size_t>();
        if (offset + length > s.featureTableBinary.size()) {
            throw RuntimeError("Draco data exceeds the feature table", "ThreedTiles");
        }
        const DracoGeometry geometry =
            decodeDraco(s.featureTableBinary.subspan(offset, length));
        const json& properties = extension.at("properties");

        const auto attribute = [&](const char* name) -> const DracoGeometry::Attribute* {
            if (!properties.contains(name)) {
                return nullptr;
            }
            const auto it = geometry.attributes.find(properties[name].get<int>());
            return it != geometry.attributes.end() ? &it->second : nullptr;
        };

        if (const DracoGeometry::Attribute* a = attribute("POSITION")) {
            const int n = a->numberOfComponents;
            positions.resize(geometry.numberOfPoints);
            for (size_t i = 0; i < geometry.numberOfPoints; i++) {
                positions[i] = glm::dvec3(
                    a->values[i * n],
                    a->values[i * n + 1],
                    a->values[i * n + 2]
                );
            }
        }
        const DracoGeometry::Attribute* rgba = attribute("RGBA");
        const DracoGeometry::Attribute* rgb = attribute("RGB");
        if (const DracoGeometry::Attribute* color = rgba ? rgba : rgb) {
            const int n = color->numberOfComponents;
            // Colors are not necessarily normalized by the decoder
            const float maximum =
                *std::max_element(color->values.begin(), color->values.end());
            const float scale = maximum > 1.f ? 1.f / 255.f : 1.f;
            points.colors.resize(geometry.numberOfPoints);
            for (size_t i = 0; i < geometry.numberOfPoints; i++) {
                points.colors[i] = glm::vec4(
                    color->values[i * n] * scale,
                    color->values[i * n + 1] * scale,
                    color->values[i * n + 2] * scale,
                    n == 4 ? color->values[i * n + 3] * scale : 1.f
                );
            }
        }
        if (const DracoGeometry::Attribute* a = attribute("NORMAL")) {
            const int n = a->numberOfComponents;
            points.normals.resize(geometry.numberOfPoints);
            for (size_t i = 0; i < geometry.numberOfPoints; i++) {
                points.normals[i] = glm::vec3(
                    a->values[i * n],
                    a->values[i * n + 1],
                    a->values[i * n + 2]
                );
            }
        }
    }
} // namespace

namespace openspace::threedtiles {

glm::vec3 octDecode(float x, float y, float range) {
    glm::vec2 v = glm::vec2(x, y) / range * 2.f - 1.f;
    glm::vec3 n = glm::vec3(v.x, v.y, 1.f - std::abs(v.x) - std::abs(v.y));
    if (n.z < 0.f) {
        const glm::vec2 sign =
            glm::vec2(n.x >= 0.f ? 1.f : -1.f, n.y >= 0.f ? 1.f : -1.f);
        const glm::vec2 xy = (1.f - glm::abs(glm::vec2(n.y, n.x))) * sign;
        n.x = xy.x;
        n.y = xy.y;
    }
    return glm::normalize(n);
}

TileContent decodeB3dm(std::span<const uint8_t> bytes, const ContentContext& context) {
    const B3dmHeader header = readB3dmHeader(bytes);
    const Sections s = readSections(
        bytes,
        header.size,
        header.ftJsonLength,
        header.ftBinaryLength,
        header.btJsonLength,
        header.btBinaryLength
    );
    const glm::dvec3 rtc = readVec3(s, "RTC_CENTER", glm::dvec3(0.0));
    return decodeGltf(s.body, context, glm::translate(glm::dmat4(1.0), rtc));
}

TileContent decodeI3dm(std::span<const uint8_t> bytes, const ContentContext& context) {
    const Sections s = readSections(
        bytes,
        32,
        readU32(bytes, 12),
        readU32(bytes, 16),
        readU32(bytes, 20),
        readU32(bytes, 24)
    );
    const uint32_t gltfFormat = readU32(bytes, 28);

    std::vector<uint8_t> externalGltf;
    std::span<const uint8_t> gltf = s.body;
    if (gltfFormat == 0) {
        std::string uri = std::string(
            reinterpret_cast<const char*>(s.body.data()),
            s.body.size()
        );
        while (!uri.empty() && (uri.back() == '\0' || uri.back() == ' ')) {
            uri.pop_back();
        }
        if (!context.fetch) {
            throw RuntimeError("Cannot load the external glTF of an i3dm", "ThreedTiles");
        }
        externalGltf = context.fetch(resolveUri(context.uri, uri));
        gltf = externalGltf;
    }

    const size_t count = readCount(s, "INSTANCES_LENGTH");
    const glm::dvec3 rtc = readVec3(s, "RTC_CENTER", glm::dvec3(0.0));
    const std::vector<glm::dvec3> positions = readPositions(s, count);
    const glm::dvec3 center = centroid(positions);

    const std::optional<std::vector<double>> up =
        readProperty(s, "NORMAL_UP", count, 3, "FLOAT");
    const std::optional<std::vector<double>> right =
        readProperty(s, "NORMAL_RIGHT", count, 3, "FLOAT");
    const std::optional<std::vector<double>> upOct =
        readProperty(s, "NORMAL_UP_OCT32P", count, 2, "UNSIGNED_SHORT");
    const std::optional<std::vector<double>> rightOct =
        readProperty(s, "NORMAL_RIGHT_OCT32P", count, 2, "UNSIGNED_SHORT");
    const std::optional<std::vector<double>> enu =
        readProperty(s, "EAST_NORTH_UP", 1, 1, "UNSIGNED_BYTE");
    const bool isEastNorthUp = enu.has_value() && (*enu)[0] != 0.0;
    const std::optional<std::vector<double>> scale =
        readProperty(s, "SCALE", count, 1, "FLOAT");
    const std::optional<std::vector<double>> scaleNonUniform =
        readProperty(s, "SCALE_NON_UNIFORM", count, 3, "FLOAT");

    std::vector<glm::mat4> instances(count);
    for (size_t i = 0; i < count; i++) {
        glm::dmat3 rotation = glm::dmat3(1.0);
        std::optional<glm::dvec3> instanceUp;
        std::optional<glm::dvec3> instanceRight;
        if (up.has_value() && right.has_value()) {
            instanceUp = glm::dvec3((*up)[i * 3], (*up)[i * 3 + 1], (*up)[i * 3 + 2]);
            instanceRight =
                glm::dvec3((*right)[i * 3], (*right)[i * 3 + 1], (*right)[i * 3 + 2]);
        }
        else if (upOct.has_value() && rightOct.has_value()) {
            instanceUp = glm::dvec3(octDecode(
                static_cast<float>((*upOct)[i * 2]),
                static_cast<float>((*upOct)[i * 2 + 1]),
                65535.f
            ));
            instanceRight = glm::dvec3(octDecode(
                static_cast<float>((*rightOct)[i * 2]),
                static_cast<float>((*rightOct)[i * 2 + 1]),
                65535.f
            ));
        }
        if (instanceUp.has_value()) {
            const glm::dvec3 forward = glm::cross(*instanceRight, *instanceUp);
            rotation = glm::dmat3(*instanceRight, *instanceUp, forward);
        }
        else if (isEastNorthUp) {
            rotation = eastNorthUp(rtc + positions[i], context.ellipsoid);
        }

        glm::dvec3 s3 = glm::dvec3(1.0);
        if (scaleNonUniform.has_value()) {
            s3 = glm::dvec3(
                (*scaleNonUniform)[i * 3],
                (*scaleNonUniform)[i * 3 + 1],
                (*scaleNonUniform)[i * 3 + 2]
            );
        }
        else if (scale.has_value()) {
            s3 = glm::dvec3((*scale)[i]);
        }

        const glm::dmat4 instance =
            glm::translate(glm::dmat4(1.0), positions[i] - center) *
            glm::dmat4(rotation) * glm::scale(glm::dmat4(1.0), s3);
        instances[i] = glm::mat4(instance);
    }

    TileContent content = decodeGltf(gltf, context, glm::dmat4(1.0));
    const glm::dmat4 tileTransform = glm::translate(glm::dmat4(1.0), rtc + center);
    for (Primitive& primitive : content.primitives) {
        bakeTransform(primitive);
        primitive.transform = tileTransform;
        if (primitive.instanceTransforms.empty()) {
            primitive.instanceTransforms = instances;
        }
        else {
            // The glTF itself is instanced, so every glTF instance is repeated for every
            // tile instance
            std::vector<glm::mat4> combined;
            combined.reserve(instances.size() * primitive.instanceTransforms.size());
            for (const glm::mat4& outer : instances) {
                for (const glm::mat4& inner : primitive.instanceTransforms) {
                    combined.push_back(outer * inner);
                }
            }
            primitive.instanceTransforms = std::move(combined);
        }
    }
    return content;
}

TileContent decodePnts(std::span<const uint8_t> bytes, const ContentContext&) {
    const Sections s = readSections(
        bytes,
        28,
        readU32(bytes, 12),
        readU32(bytes, 16),
        readU32(bytes, 20),
        readU32(bytes, 24)
    );
    const size_t count = readCount(s, "POINTS_LENGTH");
    const glm::dvec3 rtc = readVec3(s, "RTC_CENTER", glm::dvec3(0.0));

    Primitive points;
    points.mode = PrimitiveMode::Points;
    std::vector<glm::dvec3> positions;

    const bool hasDraco = s.featureTable.contains("extensions") &&
        s.featureTable["extensions"].contains("3DTILES_draco_point_compression");
    if (hasDraco) {
        decodeDracoPoints(
            s,
            s.featureTable["extensions"]["3DTILES_draco_point_compression"],
            points,
            positions
        );
    }
    if (positions.empty()) {
        positions = readPositions(s, count);
    }

    if (points.colors.empty()) {
        if (std::optional<std::vector<double>> c =
                readProperty(s, "RGBA", count, 4, "UNSIGNED_BYTE"))
        {
            points.colors.resize(count);
            for (size_t i = 0; i < count; i++) {
                points.colors[i] = glm::vec4(
                    static_cast<float>((*c)[i * 4]),
                    static_cast<float>((*c)[i * 4 + 1]),
                    static_cast<float>((*c)[i * 4 + 2]),
                    static_cast<float>((*c)[i * 4 + 3])
                ) / 255.f;
            }
        }
        else if (std::optional<std::vector<double>> rgb =
                     readProperty(s, "RGB", count, 3, "UNSIGNED_BYTE"))
        {
            points.colors.resize(count);
            for (size_t i = 0; i < count; i++) {
                points.colors[i] = glm::vec4(
                    static_cast<float>((*rgb)[i * 3]) / 255.f,
                    static_cast<float>((*rgb)[i * 3 + 1]) / 255.f,
                    static_cast<float>((*rgb)[i * 3 + 2]) / 255.f,
                    1.f
                );
            }
        }
        else if (std::optional<std::vector<double>> rgb565 =
                     readProperty(s, "RGB565", count, 1, "UNSIGNED_SHORT"))
        {
            points.colors.resize(count);
            for (size_t i = 0; i < count; i++) {
                const uint32_t v = static_cast<uint32_t>((*rgb565)[i]);
                points.colors[i] = glm::vec4(
                    static_cast<float>((v >> 11) & 31) / 31.f,
                    static_cast<float>((v >> 5) & 63) / 63.f,
                    static_cast<float>(v & 31) / 31.f,
                    1.f
                );
            }
        }
    }

    if (points.normals.empty()) {
        if (std::optional<std::vector<double>> n =
                readProperty(s, "NORMAL", count, 3, "FLOAT"))
        {
            points.normals.resize(count);
            for (size_t i = 0; i < count; i++) {
                points.normals[i] = glm::vec3(
                    static_cast<float>((*n)[i * 3]),
                    static_cast<float>((*n)[i * 3 + 1]),
                    static_cast<float>((*n)[i * 3 + 2])
                );
            }
        }
        else if (std::optional<std::vector<double>> oct =
                     readProperty(s, "NORMAL_OCT16P", count, 2, "UNSIGNED_BYTE"))
        {
            points.normals.resize(count);
            for (size_t i = 0; i < count; i++) {
                points.normals[i] = octDecode(
                    static_cast<float>((*oct)[i * 2]),
                    static_cast<float>((*oct)[i * 2 + 1]),
                    255.f
                );
            }
        }
    }

    // Store the positions relative to their centroid to retain precision
    const glm::dvec3 center = centroid(positions);
    points.positions.resize(positions.size());
    for (size_t i = 0; i < positions.size(); i++) {
        points.positions[i] = glm::vec3(positions[i] - center);
    }
    points.transform = glm::translate(glm::dmat4(1.0), rtc + center);

    Material material;
    material.isUnlit = points.normals.empty();
    if (std::optional<std::vector<double>> c =
            readProperty(s, "CONSTANT_RGBA", 1, 4, "UNSIGNED_BYTE"))
    {
        material.baseColorFactor = glm::vec4(
            static_cast<float>((*c)[0]),
            static_cast<float>((*c)[1]),
            static_cast<float>((*c)[2]),
            static_cast<float>((*c)[3])
        ) / 255.f;
    }
    const bool hasTranslucentColor = std::any_of(
        points.colors.begin(),
        points.colors.end(),
        [](const glm::vec4& c) { return c.a < 1.f; }
    );
    if (hasTranslucentColor || material.baseColorFactor.a < 1.f) {
        material.alphaMode = AlphaMode::Blend;
    }

    TileContent content;
    content.materials.push_back(material);
    points.material = 0;
    if (points.colors.size() != points.positions.size()) {
        points.colors.clear();
    }
    if (points.normals.size() != points.positions.size()) {
        points.normals.clear();
    }
    content.primitives.push_back(std::move(points));
    return content;
}

TileContent decodeCmpt(std::span<const uint8_t> bytes, const ContentContext& context) {
    const size_t length = std::min<size_t>(readU32(bytes, 8), bytes.size());
    const uint32_t nTiles = readU32(bytes, 12);
    TileContent content;
    size_t offset = 16;
    for (uint32_t i = 0; i < nTiles; i++) {
        const uint32_t tileLength = readU32(bytes, offset + 8);
        if (tileLength < 12 || offset + tileLength > length) {
            throw RuntimeError("An inner tile exceeds the composite tile", "ThreedTiles");
        }
        appendContent(content, decodeContent(bytes.subspan(offset, tileLength), context));
        offset += tileLength;
    }
    return content;
}

} // namespace openspace::threedtiles
