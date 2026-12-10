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

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>

#include <modules/globebrowsing/src/threedtiles/gltfloader.h>
#include <modules/globebrowsing/src/threedtiles/quantizedmesh.h>
#include <modules/globebrowsing/src/threedtiles/tileformats.h>
#include <openspace/misc/exception.h>
#include <cctype>
#include <cstring>
#include <format>

namespace {
    bool hasMagic(std::span<const uint8_t> bytes, std::string_view magic) {
        return bytes.size() >= magic.size() &&
            std::memcmp(bytes.data(), magic.data(), magic.size()) == 0;
    }

    // Returns the first character that is not whitespace or a UTF-8 byte order mark
    char firstSignificantCharacter(std::span<const uint8_t> bytes) {
        size_t i = 0;
        if (bytes.size() >= 3 && bytes[0] == 0xEF && bytes[1] == 0xBB && bytes[2] == 0xBF)
        {
            i = 3;
        }
        while (i < bytes.size() && std::isspace(bytes[i])) {
            i++;
        }
        return i < bytes.size() ? static_cast<char>(bytes[i]) : '\0';
    }
} // namespace

namespace openspace::threedtiles {

size_t TileContent::sizeInBytes() const {
    size_t size = 0;
    for (const Primitive& p : primitives) {
        size += p.positions.size() * sizeof(glm::vec3);
        size += p.normals.size() * sizeof(glm::vec3);
        size += p.texcoords.size() * sizeof(glm::vec2);
        size += p.colors.size() * sizeof(glm::vec4);
        size += p.indices.size() * sizeof(uint32_t);
        size += p.instanceTransforms.size() * sizeof(glm::mat4);
    }
    for (const TextureData& t : textures) {
        size += t.rgba.size();
    }
    return size;
}

TileContent decodeContent(std::span<const uint8_t> bytes, const ContentContext& context) {
    if (context.terrainRegion.has_value()) {
        return decodeQuantizedMesh(
            bytes,
            *context.terrainRegion,
            context.ellipsoid,
            context.terrainSkirtHeight
        );
    }
    if (hasMagic(bytes, "b3dm")) {
        return decodeB3dm(bytes, context);
    }
    if (hasMagic(bytes, "i3dm")) {
        return decodeI3dm(bytes, context);
    }
    if (hasMagic(bytes, "pnts")) {
        return decodePnts(bytes, context);
    }
    if (hasMagic(bytes, "cmpt")) {
        return decodeCmpt(bytes, context);
    }
    if (hasMagic(bytes, "glTF")) {
        return decodeGltf(bytes, context, glm::dmat4(1.0));
    }
    if (firstSignificantCharacter(bytes) == '{') {
        const std::string_view text = std::string_view(
            reinterpret_cast<const char*>(bytes.data()),
            bytes.size()
        );
        // A tileset has a root tile, glTF documents do not
        if (text.find("\"root\"") != std::string_view::npos &&
            text.find("\"geometricError\"") != std::string_view::npos)
        {
            TileContent content;
            content.externalTileset = std::string(text);
            return content;
        }
        return decodeGltf(bytes, context, glm::dmat4(1.0));
    }
    throw RuntimeError(
        std::format("Unrecognized tile content format in '{}'", context.uri),
        "ThreedTiles"
    );
}

void appendContent(TileContent& destination, TileContent source) {
    const int materialOffset = static_cast<int>(destination.materials.size());
    const int textureOffset = static_cast<int>(destination.textures.size());
    for (Material& m : source.materials) {
        if (m.baseColorTexture >= 0) {
            m.baseColorTexture += textureOffset;
        }
        destination.materials.push_back(std::move(m));
    }
    for (TextureData& t : source.textures) {
        destination.textures.push_back(std::move(t));
    }
    for (Primitive& p : source.primitives) {
        if (p.material >= 0) {
            p.material += materialOffset;
        }
        destination.primitives.push_back(std::move(p));
    }
}

glm::dmat4 upAxisTransform(UpAxis upAxis) {
    switch (upAxis) {
        case UpAxis::X:
            // Rotation by -90 degrees around the Y axis, which maps X onto Z
            return glm::dmat4(
                0.0, 0.0, 1.0, 0.0,
                0.0, 1.0, 0.0, 0.0,
                -1.0, 0.0, 0.0, 0.0,
                0.0, 0.0, 0.0, 1.0
            );
        case UpAxis::Y:
            // Rotation by 90 degrees around the X axis, which maps Y onto Z
            return glm::dmat4(
                1.0, 0.0, 0.0, 0.0,
                0.0, 0.0, 1.0, 0.0,
                0.0, -1.0, 0.0, 0.0,
                0.0, 0.0, 0.0, 1.0
            );
        case UpAxis::Z:
            return glm::dmat4(1.0);
        default:
            throw MissingCaseException();
    }
}

} // namespace openspace::threedtiles
