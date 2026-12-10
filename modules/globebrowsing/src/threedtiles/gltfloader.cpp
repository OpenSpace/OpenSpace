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

#include <modules/globebrowsing/src/threedtiles/gltfloader.h>

#include <modules/globebrowsing/src/threedtiles/dracodecoder.h>
#include <modules/globebrowsing/src/threedtiles/textureimage.h>
#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/json.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/exception.h>
#include <glm/gtc/quaternion.hpp>
#include <meshoptimizer.h>
#include <algorithm>
#include <array>
#include <cstring>
#include <format>
#include <map>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;
    using json = nlohmann::json;

    constexpr std::string_view _loggerCat = "ThreedTiles";

    constexpr uint32_t GlbMagic = 0x46546C67; // "glTF"
    constexpr uint32_t ChunkTypeJson = 0x4E4F534A; // "JSON"
    constexpr uint32_t ChunkTypeBin = 0x004E4942; // "BIN"

    // Guards against cyclic node hierarchies in malformed files
    constexpr int MaximumNodeDepth = 64;

    constexpr std::array<std::string_view, 12> SupportedExtensions = {
        "CESIUM_RTC",
        "EXT_mesh_gpu_instancing",
        "EXT_meshopt_compression",
        "KHR_draco_mesh_compression",
        "KHR_materials_emissive_strength",
        "KHR_materials_unlit",
        "KHR_mesh_quantization",
        "KHR_meshopt_compression",
        "KHR_techniques_webgl",
        "KHR_texture_basisu",
        "KHR_texture_transform",
        "EXT_texture_webp"
    };

    uint32_t readU32(std::span<const uint8_t> bytes, size_t offset) {
        uint32_t value = 0;
        std::memcpy(&value, bytes.data() + offset, sizeof(uint32_t));
        return value;
    }

    // The state that is shared while decoding one glTF asset
    struct Document {
        const json& gltf;
        const ContentContext& context;
        std::vector<std::vector<uint8_t>> buffers;
        // Buffer views that have been decompressed with meshopt, keyed by their index
        std::map<int, std::vector<uint8_t>> decodedBufferViews;
        // Maps glTF texture indices to indices in the output content
        std::map<int, int> textures;
        // Maps glTF material indices (and the texture coordinate set they use) to
        // indices in the output content
        std::map<int, std::pair<int, int>> materials;
        TileContent& content;
    };

    const json& element(const json& gltf, std::string_view array, int index) {
        const std::string key = std::string(array);
        if (!gltf.contains(key) || !gltf[key].is_array() || index < 0 ||
            static_cast<size_t>(index) >= gltf[key].size())
        {
            throw RuntimeError(
                std::format("Invalid reference to {} {}", array, index),
                "ThreedTiles"
            );
        }
        return gltf[key][static_cast<size_t>(index)];
    }

    const json* meshoptExtension(const json& bufferView) {
        if (!bufferView.contains("extensions")) {
            return nullptr;
        }
        const json& extensions = bufferView["extensions"];
        if (extensions.contains("KHR_meshopt_compression")) {
            return &extensions["KHR_meshopt_compression"];
        }
        if (extensions.contains("EXT_meshopt_compression")) {
            return &extensions["EXT_meshopt_compression"];
        }
        return nullptr;
    }

    std::span<const uint8_t> bufferData(Document& doc, int index, size_t offset,
                                        size_t length)
    {
        if (index < 0 || static_cast<size_t>(index) >= doc.buffers.size()) {
            throw RuntimeError(std::format("Invalid buffer {}", index), "ThreedTiles");
        }
        const std::vector<uint8_t>& buffer = doc.buffers[index];
        if (offset + length > buffer.size()) {
            throw RuntimeError(
                std::format("Data range exceeds the size of buffer {}", index),
                "ThreedTiles"
            );
        }
        return std::span<const uint8_t>(buffer.data() + offset, length);
    }

    std::vector<uint8_t> decodeMeshopt(Document& doc, const json& extension) {
        const size_t count = extension.at("count").get<size_t>();
        const size_t stride = extension.at("byteStride").get<size_t>();
        const std::span<const uint8_t> source = bufferData(
            doc,
            extension.at("buffer").get<int>(),
            extension.value("byteOffset", size_t(0)),
            extension.at("byteLength").get<size_t>()
        );
        const std::string mode = extension.at("mode").get<std::string>();
        const std::string filter = extension.value("filter", "NONE");

        std::vector<uint8_t> result(count * stride);
        int status = -1;
        if (mode == "ATTRIBUTES") {
            status = meshopt_decodeVertexBuffer(
                result.data(),
                count,
                stride,
                source.data(),
                source.size()
            );
        }
        else if (mode == "TRIANGLES") {
            status = meshopt_decodeIndexBuffer(
                result.data(),
                count,
                stride,
                source.data(),
                source.size()
            );
        }
        else if (mode == "INDICES") {
            status = meshopt_decodeIndexSequence(
                result.data(),
                count,
                stride,
                source.data(),
                source.size()
            );
        }
        if (status != 0) {
            throw RuntimeError(
                std::format("Failed to decode meshopt data with mode '{}'", mode),
                "ThreedTiles"
            );
        }

        if (filter == "OCTAHEDRAL") {
            meshopt_decodeFilterOct(result.data(), count, stride);
        }
        else if (filter == "QUATERNION") {
            meshopt_decodeFilterQuat(result.data(), count, stride);
        }
        else if (filter == "EXPONENTIAL") {
            meshopt_decodeFilterExp(result.data(), count, stride);
        }
        else if (filter == "COLOR") {
            meshopt_decodeFilterColor(result.data(), count, stride);
        }
        return result;
    }

    std::span<const uint8_t> bufferViewData(Document& doc, int index) {
        const json& view = element(doc.gltf, "bufferViews", index);
        if (const json* meshopt = meshoptExtension(view)) {
            auto it = doc.decodedBufferViews.find(index);
            if (it == doc.decodedBufferViews.end()) {
                it = doc.decodedBufferViews.emplace(index, decodeMeshopt(doc, *meshopt))
                    .first;
            }
            return it->second;
        }
        return bufferData(
            doc,
            view.at("buffer").get<int>(),
            view.value("byteOffset", size_t(0)),
            view.at("byteLength").get<size_t>()
        );
    }

    size_t componentSize(int componentType) {
        switch (componentType) {
            case 5120: // BYTE
            case 5121: // UNSIGNED_BYTE
                return 1;
            case 5122: // SHORT
            case 5123: // UNSIGNED_SHORT
                return 2;
            case 5125: // UNSIGNED_INT
            case 5126: // FLOAT
                return 4;
            default:
                throw RuntimeError(
                    std::format("Invalid accessor component type {}", componentType),
                    "ThreedTiles"
                );
        }
    }

    int numberOfComponents(const std::string& type) {
        if (type == "SCALAR") {
            return 1;
        }
        if (type == "VEC2") {
            return 2;
        }
        if (type == "VEC3") {
            return 3;
        }
        if (type == "VEC4" || type == "MAT2") {
            return 4;
        }
        if (type == "MAT3") {
            return 9;
        }
        if (type == "MAT4") {
            return 16;
        }
        throw RuntimeError(
            std::format("Invalid accessor type '{}'", type),
            "ThreedTiles"
        );
    }

    float readComponent(const uint8_t* data, int componentType, bool isNormalized) {
        switch (componentType) {
            case 5120: {
                int8_t v = 0;
                std::memcpy(&v, data, 1);
                return isNormalized ?
                    std::max(static_cast<float>(v) / 127.f, -1.f) :
                    static_cast<float>(v);
            }
            case 5121: {
                const uint8_t v = *data;
                const float f = static_cast<float>(v);
                return isNormalized ? f / 255.f : f;
            }
            case 5122: {
                int16_t v = 0;
                std::memcpy(&v, data, 2);
                return isNormalized ?
                    std::max(static_cast<float>(v) / 32767.f, -1.f) :
                    static_cast<float>(v);
            }
            case 5123: {
                uint16_t v = 0;
                std::memcpy(&v, data, 2);
                return isNormalized ?
                    static_cast<float>(v) / 65535.f :
                    static_cast<float>(v);
            }
            case 5125: {
                uint32_t v = 0;
                std::memcpy(&v, data, 4);
                return static_cast<float>(v);
            }
            case 5126: {
                float v = 0.f;
                std::memcpy(&v, data, 4);
                return v;
            }
            default:
                throw RuntimeError(
                    std::format("Invalid accessor component type {}", componentType),
                    "ThreedTiles"
                );
        }
    }

    uint32_t readIndex(const uint8_t* data, int componentType) {
        switch (componentType) {
            case 5121:
                return *data;
            case 5123: {
                uint16_t v = 0;
                std::memcpy(&v, data, 2);
                return v;
            }
            case 5125: {
                uint32_t v = 0;
                std::memcpy(&v, data, 4);
                return v;
            }
            default:
                throw RuntimeError(
                    std::format("Invalid index component type {}", componentType),
                    "ThreedTiles"
                );
        }
    }

    // Reads the values of an accessor as floats, returning `count * numberOfComponents`
    // values. Sparse accessors and accessors without a buffer view are supported
    std::vector<float> readAccessor(Document& doc, int index, int& nComponents) {
        const json& accessor = element(doc.gltf, "accessors", index);
        const int componentType = accessor.at("componentType").get<int>();
        nComponents = numberOfComponents(accessor.at("type").get<std::string>());
        const size_t count = accessor.at("count").get<size_t>();
        const bool isNormalized = accessor.value("normalized", false);
        const size_t elementSize = componentSize(componentType) * nComponents;

        std::vector<float> values(count * nComponents, 0.f);
        if (accessor.contains("bufferView")) {
            const int viewIndex = accessor["bufferView"].get<int>();
            const std::span<const uint8_t> data = bufferViewData(doc, viewIndex);
            const json& view = element(doc.gltf, "bufferViews", viewIndex);
            const size_t offset = accessor.value("byteOffset", size_t(0));
            size_t stride = view.value("byteStride", elementSize);
            if (const json* meshopt = meshoptExtension(view)) {
                stride = meshopt->at("byteStride").get<size_t>();
            }
            if (count > 0 && offset + (count - 1) * stride + elementSize > data.size()) {
                throw RuntimeError(
                    std::format("Accessor {} exceeds its buffer view", index),
                    "ThreedTiles"
                );
            }
            const size_t compSize = componentSize(componentType);
            for (size_t i = 0; i < count; i++) {
                const uint8_t* e = data.data() + offset + i * stride;
                for (int c = 0; c < nComponents; c++) {
                    values[i * nComponents + c] =
                        readComponent(e + c * compSize, componentType, isNormalized);
                }
            }
        }

        if (accessor.contains("sparse")) {
            const json& sparse = accessor["sparse"];
            const size_t sparseCount = sparse.at("count").get<size_t>();
            const json& indices = sparse.at("indices");
            const json& vals = sparse.at("values");
            const int indexType = indices.at("componentType").get<int>();
            const std::span<const uint8_t> indexData =
                bufferViewData(doc, indices.at("bufferView").get<int>());
            const std::span<const uint8_t> valueData =
                bufferViewData(doc, vals.at("bufferView").get<int>());
            const size_t indexOffset = indices.value("byteOffset", size_t(0));
            const size_t valueOffset = vals.value("byteOffset", size_t(0));
            const size_t indexSize = componentSize(indexType);
            const size_t compSize = componentSize(componentType);
            if (indexOffset + sparseCount * indexSize > indexData.size() ||
                valueOffset + sparseCount * elementSize > valueData.size())
            {
                throw RuntimeError(
                    "Sparse accessor exceeds its buffer view",
                    "ThreedTiles"
                );
            }
            for (size_t i = 0; i < sparseCount; i++) {
                const uint32_t target =
                    readIndex(indexData.data() + indexOffset + i * indexSize, indexType);
                if (target >= count) {
                    throw RuntimeError(
                        "Sparse accessor index out of range",
                        "ThreedTiles"
                    );
                }
                const uint8_t* e = valueData.data() + valueOffset + i * elementSize;
                for (int c = 0; c < nComponents; c++) {
                    values[target * nComponents + c] =
                        readComponent(e + c * compSize, componentType, isNormalized);
                }
            }
        }
        return values;
    }

    std::vector<uint32_t> readIndices(Document& doc, int index) {
        const json& accessor = element(doc.gltf, "accessors", index);
        const int componentType = accessor.at("componentType").get<int>();
        const size_t count = accessor.at("count").get<size_t>();
        const size_t size = componentSize(componentType);
        const int viewIndex = accessor.at("bufferView").get<int>();
        const std::span<const uint8_t> data = bufferViewData(doc, viewIndex);
        const size_t offset = accessor.value("byteOffset", size_t(0));
        if (offset + count * size > data.size()) {
            throw RuntimeError(
                std::format("Index accessor {} exceeds its buffer view", index),
                "ThreedTiles"
            );
        }
        std::vector<uint32_t> result(count);
        for (size_t i = 0; i < count; i++) {
            result[i] = readIndex(data.data() + offset + i * size, componentType);
        }
        return result;
    }

    template <typename T>
    std::vector<T> toVectors(const std::vector<float>& values, int nComponents) {
        constexpr int N = T::length();
        const size_t count = values.size() / nComponents;
        std::vector<T> result(count);
        for (size_t i = 0; i < count; i++) {
            for (int c = 0; c < std::min(N, nComponents); c++) {
                result[i][c] = values[i * nComponents + c];
            }
        }
        return result;
    }

    std::vector<glm::vec4> toColors(const std::vector<float>& values, int nComponents) {
        std::vector<glm::vec4> colors = toVectors<glm::vec4>(values, nComponents);
        if (nComponents == 3) {
            for (glm::vec4& c : colors) {
                c.a = 1.f;
            }
        }
        return colors;
    }

    std::vector<uint8_t> loadUri(Document& doc, const std::string& uri) {
        if (isDataUri(uri)) {
            return decodeDataUri(uri);
        }
        if (!doc.context.fetch) {
            throw RuntimeError(
                std::format("Cannot load external resource '{}'", uri),
                "ThreedTiles"
            );
        }
        return doc.context.fetch(resolveUri(doc.context.uri, uri));
    }

    int loadTexture(Document& doc, int index) {
        if (const auto it = doc.textures.find(index);  it != doc.textures.end()) {
            return it->second;
        }

        const json& texture = element(doc.gltf, "textures", index);
        std::optional<int> source;
        if (texture.contains("extensions") &&
            texture["extensions"].contains("KHR_texture_basisu"))
        {
            source = texture["extensions"]["KHR_texture_basisu"].at("source").get<int>();
        }
        else if (texture.contains("source")) {
            // A texture that only has an `EXT_texture_webp` source cannot be decoded,
            // but in that case there is usually a fallback in `source`
            source = texture["source"].get<int>();
        }

        int result = -1;
        if (source.has_value()) {
            const json& image = element(doc.gltf, "images", *source);
            try {
                std::vector<uint8_t> bytes;
                if (image.contains("uri")) {
                    bytes = loadUri(doc, image["uri"].get<std::string>());
                }
                else if (image.contains("bufferView")) {
                    const std::span<const uint8_t> data =
                        bufferViewData(doc, image["bufferView"].get<int>());
                    bytes = std::vector<uint8_t>(data.begin(), data.end());
                }
                TextureData decoded = decodeImage(bytes);

                if (texture.contains("sampler")) {
                    const json& sampler =
                        element(doc.gltf, "samplers", texture["sampler"].get<int>());
                    decoded.wrapS = sampler.value("wrapS", decoded.wrapS);
                    decoded.wrapT = sampler.value("wrapT", decoded.wrapT);
                    decoded.minFilter = sampler.value("minFilter", decoded.minFilter);
                    decoded.magFilter = sampler.value("magFilter", decoded.magFilter);
                }
                result = static_cast<int>(doc.content.textures.size());
                doc.content.textures.push_back(std::move(decoded));
            }
            catch (const RuntimeError& e) {
                LWARNING(std::format(
                    "Ignoring texture {} in '{}': {}", index, doc.context.uri, e.message
                ));
            }
        }
        doc.textures[index] = result;
        return result;
    }

    // Reads a texture reference (`textureInfo`) and returns the texture coordinate set
    // that it uses
    int readTextureInfo(Document& doc, const json& info, Material& material) {
        material.baseColorTexture = loadTexture(doc, info.at("index").get<int>());
        int texCoord = info.value("texCoord", 0);
        if (info.contains("extensions") &&
            info["extensions"].contains("KHR_texture_transform"))
        {
            const json& t = info["extensions"]["KHR_texture_transform"];
            glm::vec2 offset = glm::vec2(0.f);
            glm::vec2 scale = glm::vec2(1.f);
            if (t.contains("offset")) {
                offset = glm::vec2(
                    t["offset"][0].get<float>(),
                    t["offset"][1].get<float>()
                );
            }
            if (t.contains("scale")) {
                scale = glm::vec2(t["scale"][0].get<float>(), t["scale"][1].get<float>());
            }
            const float rotation = t.value("rotation", 0.f);
            const glm::mat3 translationMatrix = glm::mat3(
                1.f, 0.f, 0.f,
                0.f, 1.f, 0.f,
                offset.x, offset.y, 1.f
            );
            const glm::mat3 rotationMatrix = glm::mat3(
                std::cos(rotation), std::sin(rotation), 0.f,
                -std::sin(rotation), std::cos(rotation), 0.f,
                0.f, 0.f, 1.f
            );
            const glm::mat3 scaleMatrix = glm::mat3(
                scale.x, 0.f, 0.f,
                0.f, scale.y, 0.f,
                0.f, 0.f, 1.f
            );
            material.textureTransform = translationMatrix * rotationMatrix * scaleMatrix;
            texCoord = t.value("texCoord", texCoord);
        }
        return texCoord;
    }

    // Converts a material that uses the deprecated `KHR_techniques_webgl` extension by
    // looking for a diffuse texture or color among the technique values
    int readTechniqueMaterial(Document& doc, const json& technique, Material& material) {
        int texCoord = 0;
        if (!technique.contains("values")) {
            return texCoord;
        }
        for (const auto& [key, value] : technique["values"].items()) {
            if (value.is_object() && value.contains("index") &&
                material.baseColorTexture < 0)
            {
                texCoord = readTextureInfo(doc, value, material);
            }
            else if (value.is_array() && value.size() == 4 &&
                     key.find("iffuse") != std::string::npos)
            {
                material.baseColorFactor = glm::vec4(
                    value[0].get<float>(),
                    value[1].get<float>(),
                    value[2].get<float>(),
                    value[3].get<float>()
                );
            }
        }
        return texCoord;
    }

    // Returns the index of the material in the output content and the texture
    // coordinate set that it uses
    std::pair<int, int> loadMaterial(Document& doc, int index) {
        if (const auto it = doc.materials.find(index);  it != doc.materials.end()) {
            return it->second;
        }

        const json& m = element(doc.gltf, "materials", index);
        Material material;
        int texCoord = 0;
        if (m.contains("pbrMetallicRoughness")) {
            const json& pbr = m["pbrMetallicRoughness"];
            if (pbr.contains("baseColorFactor")) {
                const json& f = pbr["baseColorFactor"];
                material.baseColorFactor = glm::vec4(
                    f[0].get<float>(),
                    f[1].get<float>(),
                    f[2].get<float>(),
                    f[3].get<float>()
                );
            }
            if (pbr.contains("baseColorTexture")) {
                texCoord = readTextureInfo(doc, pbr["baseColorTexture"], material);
            }
        }
        if (m.contains("emissiveFactor")) {
            const json& f = m["emissiveFactor"];
            material.emissiveFactor =
                glm::vec3(f[0].get<float>(), f[1].get<float>(), f[2].get<float>());
        }
        const std::string alphaMode = m.value("alphaMode", "OPAQUE");
        if (alphaMode == "BLEND") {
            material.alphaMode = AlphaMode::Blend;
        }
        else if (alphaMode == "MASK") {
            material.alphaMode = AlphaMode::Mask;
        }
        material.alphaCutoff = m.value("alphaCutoff", 0.5f);
        material.isDoubleSided = m.value("doubleSided", false);
        if (m.contains("extensions")) {
            const json& extensions = m["extensions"];
            material.isUnlit = extensions.contains("KHR_materials_unlit");
            if (extensions.contains("KHR_techniques_webgl")) {
                texCoord = readTechniqueMaterial(
                    doc,
                    extensions["KHR_techniques_webgl"],
                    material
                );
            }
        }

        const std::pair<int, int> result = {
            static_cast<int>(doc.content.materials.size()),
            texCoord
        };
        doc.content.materials.push_back(material);
        doc.materials[index] = result;
        return result;
    }

    glm::dmat4 nodeTransform(const json& node) {
        if (node.contains("matrix")) {
            const json& m = node["matrix"];
            glm::dmat4 result;
            for (int column = 0; column < 4; column++) {
                for (int row = 0; row < 4; row++) {
                    result[column][row] = m[column * 4 + row].get<double>();
                }
            }
            return result;
        }

        glm::dvec3 translation = glm::dvec3(0.0);
        glm::dquat rotation = glm::dquat(1.0, 0.0, 0.0, 0.0);
        glm::dvec3 scale = glm::dvec3(1.0);
        if (node.contains("translation")) {
            const json& t = node["translation"];
            translation =
                glm::dvec3(t[0].get<double>(), t[1].get<double>(), t[2].get<double>());
        }
        if (node.contains("rotation")) {
            // glTF stores quaternions as (x, y, z, w)
            const json& r = node["rotation"];
            rotation = glm::dquat(
                r[3].get<double>(),
                r[0].get<double>(),
                r[1].get<double>(),
                r[2].get<double>()
            );
        }
        if (node.contains("scale")) {
            const json& s = node["scale"];
            scale = glm::dvec3(
                s[0].get<double>(),
                s[1].get<double>(),
                s[2].get<double>()
            );
        }
        return glm::translate(glm::dmat4(1.0), translation) * glm::mat4_cast(rotation) *
            glm::scale(glm::dmat4(1.0), scale);
    }

    // Reads the per-instance transforms of the `EXT_mesh_gpu_instancing` extension
    std::vector<glm::mat4> readGpuInstances(Document& doc, const json& node) {
        if (!node.contains("extensions") ||
            !node["extensions"].contains("EXT_mesh_gpu_instancing"))
        {
            return {};
        }
        const json& attributes =
            node["extensions"]["EXT_mesh_gpu_instancing"].at("attributes");
        std::vector<glm::vec3> translations;
        std::vector<glm::vec4> rotations;
        std::vector<glm::vec3> scales;
        int n = 0;
        if (attributes.contains("TRANSLATION")) {
            const std::vector<float> v =
                readAccessor(doc, attributes["TRANSLATION"].get<int>(), n);
            translations = toVectors<glm::vec3>(v, n);
        }
        if (attributes.contains("ROTATION")) {
            const std::vector<float> v =
                readAccessor(doc, attributes["ROTATION"].get<int>(), n);
            rotations = toVectors<glm::vec4>(v, n);
        }
        if (attributes.contains("SCALE")) {
            const std::vector<float> v =
                readAccessor(doc, attributes["SCALE"].get<int>(), n);
            scales = toVectors<glm::vec3>(v, n);
        }
        const size_t count =
            std::max({ translations.size(), rotations.size(), scales.size() });
        std::vector<glm::mat4> result(count);
        for (size_t i = 0; i < count; i++) {
            const glm::vec3 t =
                i < translations.size() ? translations[i] : glm::vec3(0.f);
            const glm::vec4 r =
                i < rotations.size() ? rotations[i] : glm::vec4(0.f, 0.f, 0.f, 1.f);
            const glm::vec3 s = i < scales.size() ? scales[i] : glm::vec3(1.f);
            result[i] = glm::translate(glm::mat4(1.f), t) *
                glm::mat4_cast(glm::quat(r.w, r.x, r.y, r.z)) *
                glm::scale(glm::mat4(1.f), s);
        }
        return result;
    }

    void decodeDracoPrimitive(Document& doc, const json& primitive, const json& draco,
                              int texCoordSet, Primitive& result)
    {
        const std::span<const uint8_t> data =
            bufferViewData(doc, draco.at("bufferView").get<int>());
        const DracoGeometry geometry = decodeDraco(data);
        const json& attributes = draco.at("attributes");

        const auto attribute =
            [&](const std::string& name) -> const DracoGeometry::Attribute*
        {
            if (!attributes.contains(name)) {
                return nullptr;
            }
            const auto it = geometry.attributes.find(attributes[name].get<int>());
            return it != geometry.attributes.end() ? &it->second : nullptr;
        };

        const DracoGeometry::Attribute* positions = attribute("POSITION");
        if (!positions) {
            throw RuntimeError("Draco primitive has no positions", "ThreedTiles");
        }
        result.positions =
            toVectors<glm::vec3>(positions->values, positions->numberOfComponents);
        if (const DracoGeometry::Attribute* a = attribute("NORMAL")) {
            result.normals = toVectors<glm::vec3>(a->values, a->numberOfComponents);
        }
        const std::string texCoordName = std::format("TEXCOORD_{}", texCoordSet);
        if (const DracoGeometry::Attribute* a = attribute(texCoordName)) {
            result.texcoords = toVectors<glm::vec2>(a->values, a->numberOfComponents);
        }
        if (const DracoGeometry::Attribute* a = attribute("COLOR_0")) {
            result.colors = toColors(a->values, a->numberOfComponents);
        }
        result.indices = geometry.indices;

        // Attributes that are not compressed are read from their accessors
        const json& primitiveAttributes = primitive.at("attributes");
        if (result.texcoords.empty() && primitiveAttributes.contains(texCoordName)) {
            int n = 0;
            const std::vector<float> v =
                readAccessor(doc, primitiveAttributes[texCoordName].get<int>(), n);
            result.texcoords = toVectors<glm::vec2>(v, n);
        }
    }

    void appendPrimitive(Document& doc, const json& primitive,
                         const glm::dmat4& transform,
                         const std::vector<glm::mat4>& instances)
    {
        Primitive result;
        result.mode = static_cast<PrimitiveMode>(primitive.value("mode", 4));
        result.transform = transform;
        result.instanceTransforms = instances;

        int texCoordSet = 0;
        if (primitive.contains("material")) {
            const std::pair<int, int> material =
                loadMaterial(doc, primitive["material"].get<int>());
            result.material = material.first;
            texCoordSet = material.second;
        }

        const bool hasDraco = primitive.contains("extensions") &&
            primitive["extensions"].contains("KHR_draco_mesh_compression");
        if (hasDraco) {
            decodeDracoPrimitive(
                doc,
                primitive,
                primitive["extensions"]["KHR_draco_mesh_compression"],
                texCoordSet,
                result
            );
        }
        else {
            const json& attributes = primitive.at("attributes");
            if (!attributes.contains("POSITION")) {
                // Primitives without positions have nothing to render
                return;
            }
            int n = 0;
            std::vector<float> v =
                readAccessor(doc, attributes["POSITION"].get<int>(), n);
            result.positions = toVectors<glm::vec3>(v, n);
            if (attributes.contains("NORMAL")) {
                v = readAccessor(doc, attributes["NORMAL"].get<int>(), n);
                result.normals = toVectors<glm::vec3>(v, n);
            }
            const std::string texCoordName = std::format("TEXCOORD_{}", texCoordSet);
            if (attributes.contains(texCoordName)) {
                v = readAccessor(doc, attributes[texCoordName].get<int>(), n);
                result.texcoords = toVectors<glm::vec2>(v, n);
            }
            if (attributes.contains("COLOR_0")) {
                v = readAccessor(doc, attributes["COLOR_0"].get<int>(), n);
                result.colors = toColors(v, n);
            }
            if (primitive.contains("indices")) {
                result.indices = readIndices(doc, primitive["indices"].get<int>());
            }
        }

        const size_t nVertices = result.positions.size();
        for (uint32_t index : result.indices) {
            if (index >= nVertices) {
                throw RuntimeError("Vertex index out of range", "ThreedTiles");
            }
        }
        if (result.normals.size() != nVertices) {
            result.normals.clear();
        }
        if (result.texcoords.size() != nVertices) {
            result.texcoords.clear();
        }
        if (result.colors.size() != nVertices) {
            result.colors.clear();
        }
        if (!result.positions.empty()) {
            doc.content.primitives.push_back(std::move(result));
        }
    }

    void traverseNode(Document& doc, int index, const glm::dmat4& parentTransform,
                      int depth)
    {
        if (depth > MaximumNodeDepth) {
            throw RuntimeError("The node hierarchy is too deep or cyclic", "ThreedTiles");
        }
        const json& node = element(doc.gltf, "nodes", index);
        const glm::dmat4 transform = parentTransform * nodeTransform(node);

        if (node.contains("mesh")) {
            const json& mesh = element(doc.gltf, "meshes", node["mesh"].get<int>());
            const std::vector<glm::mat4> instances = readGpuInstances(doc, node);
            for (const json& primitive : mesh.at("primitives")) {
                appendPrimitive(doc, primitive, transform, instances);
            }
        }
        if (node.contains("children")) {
            for (const json& child : node["children"]) {
                traverseNode(doc, child.get<int>(), transform, depth + 1);
            }
        }
    }

    std::vector<int> rootNodes(const json& gltf) {
        std::vector<int> result;
        if (gltf.contains("scenes") && !gltf["scenes"].empty()) {
            const int scene = gltf.value("scene", 0);
            const json& s = element(gltf, "scenes", scene);
            if (s.contains("nodes")) {
                for (const json& n : s["nodes"]) {
                    result.push_back(n.get<int>());
                }
            }
            return result;
        }

        // Without scenes, all nodes that are not children of another node are roots
        if (!gltf.contains("nodes")) {
            return result;
        }
        const size_t nNodes = gltf["nodes"].size();
        std::vector<bool> isChild(nNodes, false);
        for (const json& node : gltf["nodes"]) {
            if (node.contains("children")) {
                for (const json& c : node["children"]) {
                    const size_t child = c.get<size_t>();
                    if (child < nNodes) {
                        isChild[child] = true;
                    }
                }
            }
        }
        for (size_t i = 0; i < nNodes; i++) {
            if (!isChild[i]) {
                result.push_back(static_cast<int>(i));
            }
        }
        return result;
    }
} // namespace

namespace openspace::threedtiles {

GlbChunks parseGlb(std::span<const uint8_t> bytes) {
    if (bytes.size() < 20) {
        throw RuntimeError("The GLB file is too small", "ThreedTiles");
    }
    if (readU32(bytes, 0) != GlbMagic) {
        throw RuntimeError("The file is not a binary glTF file", "ThreedTiles");
    }
    const uint32_t version = readU32(bytes, 4);
    if (version != 2) {
        throw RuntimeError(
            std::format("Unsupported binary glTF version {}", version),
            "ThreedTiles"
        );
    }
    const size_t length = std::min<size_t>(readU32(bytes, 8), bytes.size());

    GlbChunks result;
    size_t offset = 12;
    bool hasJson = false;
    while (offset + 8 <= length) {
        const uint32_t chunkLength = readU32(bytes, offset);
        const uint32_t chunkType = readU32(bytes, offset + 4);
        const size_t dataOffset = offset + 8;
        if (dataOffset + chunkLength > length) {
            throw RuntimeError("A GLB chunk exceeds the file size", "ThreedTiles");
        }
        if (chunkType == ChunkTypeJson && !hasJson) {
            result.json = std::string_view(
                reinterpret_cast<const char*>(bytes.data() + dataOffset),
                chunkLength
            );
            hasJson = true;
        }
        else if (chunkType == ChunkTypeBin && result.binary.empty()) {
            result.binary = bytes.subspan(dataOffset, chunkLength);
        }
        // Chunks are aligned to four bytes
        offset = dataOffset + ((chunkLength + 3) & ~3u);
    }
    if (!hasJson) {
        throw RuntimeError("The GLB file has no JSON chunk", "ThreedTiles");
    }
    return result;
}

TileContent decodeGltf(std::span<const uint8_t> bytes, const ContentContext& context,
                       const glm::dmat4& contentTransform)
{
    const bool isBinary = bytes.size() >= 4 && readU32(bytes, 0) == GlbMagic;
    std::string_view jsonText;
    std::span<const uint8_t> binaryChunk;
    if (isBinary) {
        const GlbChunks chunks = parseGlb(bytes);
        jsonText = chunks.json;
        binaryChunk = chunks.binary;
    }
    else {
        jsonText = std::string_view(
            reinterpret_cast<const char*>(bytes.data()),
            bytes.size()
        );
    }

    json gltf;
    try {
        gltf = json::parse(jsonText);
    }
    catch (const json::exception& e) {
        throw RuntimeError(std::format("Invalid glTF JSON: {}", e.what()), "ThreedTiles");
    }
    if (!gltf.is_object()) {
        throw RuntimeError("The glTF JSON must contain an object", "ThreedTiles");
    }

    const std::string version =
        gltf.contains("asset") ? gltf["asset"].value("version", "") : "";
    if (!version.starts_with("2")) {
        throw RuntimeError(
            std::format("Unsupported glTF version '{}'", version),
            "ThreedTiles"
        );
    }

    if (gltf.contains("extensionsRequired")) {
        for (const json& e : gltf["extensionsRequired"]) {
            const std::string name = e.get<std::string>();
            const bool isSupported = std::find(
                SupportedExtensions.begin(),
                SupportedExtensions.end(),
                name
            ) != SupportedExtensions.end();
            // A required WebP extension means that there is no fallback image
            if (!isSupported || name == "EXT_texture_webp") {
                throw RuntimeError(
                    std::format("Unsupported required glTF extension '{}'", name),
                    "ThreedTiles"
                );
            }
        }
    }

    TileContent content;
    Document doc = {
        .gltf = gltf,
        .context = context,
        .buffers = {},
        .decodedBufferViews = {},
        .textures = {},
        .materials = {},
        .content = content
    };

    try {
        if (gltf.contains("buffers")) {
            for (size_t i = 0; i < gltf["buffers"].size(); i++) {
                const json& buffer = gltf["buffers"][i];
                if (buffer.contains("uri")) {
                    doc.buffers.push_back(loadUri(doc, buffer["uri"].get<std::string>()));
                }
                else if (i == 0 && isBinary) {
                    doc.buffers.emplace_back(binaryChunk.begin(), binaryChunk.end());
                }
                else {
                    // Fallback buffers of meshopt compression have no data
                    doc.buffers.emplace_back();
                }
            }
        }

        glm::dmat4 rootTransform = contentTransform;
        if (gltf.contains("extensions") && gltf["extensions"].contains("CESIUM_RTC")) {
            const json& center = gltf["extensions"]["CESIUM_RTC"].at("center");
            rootTransform = glm::translate(
                rootTransform,
                glm::dvec3(
                    center[0].get<double>(),
                    center[1].get<double>(),
                    center[2].get<double>()
                )
            );
        }
        rootTransform = rootTransform * upAxisTransform(context.gltfUpAxis);

        for (int node : rootNodes(gltf)) {
            traverseNode(doc, node, rootTransform, 0);
        }
    }
    catch (const json::exception& e) {
        throw RuntimeError(std::format("Invalid glTF: {}", e.what()), "ThreedTiles");
    }
    return content;
}

} // namespace openspace::threedtiles
