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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILECONTENT___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILECONTENT___H__

#include <modules/globebrowsing/src/threedtiles/boundingvolume.h>
#include <modules/globebrowsing/src/threedtiles/terrainlayer.h>
#include <modules/globebrowsing/src/threedtiles/tile.h>
#include <openspace/glm.h>
#include <openspace/util/ellipsoid.h>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <vector>

namespace openspace::threedtiles {

/// The topology of a primitive. The values match the glTF and OpenGL constants
enum class PrimitiveMode {
    Points = 0,
    Lines = 1,
    LineLoop = 2,
    LineStrip = 3,
    Triangles = 4,
    TriangleStrip = 5,
    TriangleFan = 6
};

enum class AlphaMode {
    Opaque,
    Mask,
    Blend
};

/**
 * A decoded RGBA image. The rows are stored bottom-up, following the OpenGL convention,
 * so texture coordinates in glTF convention have to be flipped vertically.
 */
struct TextureData {
    glm::ivec2 size = glm::ivec2(0);
    std::vector<uint8_t> rgba;

    // Sampler parameters, using the glTF (and OpenGL) constants
    int wrapS = 10497; // GL_REPEAT
    int wrapT = 10497; // GL_REPEAT
    int minFilter = 9987; // GL_LINEAR_MIPMAP_LINEAR
    int magFilter = 9729; // GL_LINEAR
};

struct Material {
    glm::vec4 baseColorFactor = glm::vec4(1.f);
    /// The index of the base color texture in `TileContent::textures`, or -1
    int baseColorTexture = -1;
    /// The transform that is applied to the texture coordinates (KHR_texture_transform)
    glm::mat3 textureTransform = glm::mat3(1.f);
    glm::vec3 emissiveFactor = glm::vec3(0.f);
    AlphaMode alphaMode = AlphaMode::Opaque;
    float alphaCutoff = 0.5f;
    bool isDoubleSided = false;
    bool isUnlit = false;
};

/**
 * The vertex data of a single draw call. Vertex positions are single precision and
 * relative to the primitive's `transform`, which is double precision so that large
 * offsets (such as the Earth-centered position of a tile) do not lose precision.
 */
struct Primitive {
    PrimitiveMode mode = PrimitiveMode::Triangles;
    std::vector<glm::vec3> positions;
    /// Vertex normals, or empty if the primitive should be flat shaded
    std::vector<glm::vec3> normals;
    /// The texture coordinates used by the base color texture, or empty
    std::vector<glm::vec2> texcoords;
    /// Vertex colors that are multiplied with the base color, or empty
    std::vector<glm::vec4> colors;
    /// The vertex indices, or empty if the primitive is not indexed
    std::vector<uint32_t> indices;
    /// The index of the material in `TileContent::materials`, or -1 for the default
    int material = -1;
    /// The transform from the vertex positions to the tile's coordinate frame
    glm::dmat4 transform = glm::dmat4(1.0);
    /// If not empty, the primitive is drawn once per entry, with the entry applied
    /// between the vertex positions and the `transform`
    std::vector<glm::mat4> instanceTransforms;
};

/// The decoded content of a tile, ready to be uploaded to the GPU
struct TileContent {
    std::vector<Primitive> primitives;
    std::vector<Material> materials;
    std::vector<TextureData> textures;

    /// If the content is an external tileset, its `tileset.json`
    std::optional<std::string> externalTileset;

    /// For terrain tiles, the minimum and maximum height of the tile
    std::optional<glm::dvec2> terrainHeights;

    /// For terrain tiles, availability information for deeper levels, given as pairs
    /// of the level relative to the tile (1 is the level of the tile's children) and
    /// the range of available tiles on that level
    std::vector<std::pair<int, TerrainLayer::Range>> terrainAvailability;

    /// Returns the approximate memory size of the decoded content in bytes
    size_t sizeInBytes() const;
};

/// Loads the bytes of the resource at the provided absolute URI
using FetchFunction = std::function<std::vector<uint8_t>(const std::string& uri)>;

/// Information that is needed to decode the content of a tile
struct ContentContext {
    /// The URI of the content, used to resolve relative references
    std::string uri;
    /// The up axis of glTF content
    UpAxis gltfUpAxis = UpAxis::Y;
    /// The reference ellipsoid of the tileset
    Ellipsoid ellipsoid;
    /// Loads external resources referenced by the content
    FetchFunction fetch;
    /// For quantized-mesh terrain tiles, the extent of the tile
    std::optional<BoundingVolume::Region> terrainRegion;
    /// For quantized-mesh terrain tiles, the height of the skirts in meters
    double terrainSkirtHeight = 0.0;
};

/**
 * Decodes the content of a tile. The format is detected from the first bytes: Batched
 * 3D Model (`b3dm`), Instanced 3D Model (`i3dm`), Point Cloud (`pnts`), Composite
 * (`cmpt`), binary glTF, glTF JSON, or an external tileset. If the context specifies a
 * terrain region, the content is decoded as a quantized-mesh terrain tile.
 *
 * \param bytes The raw content
 * \param context Information about the tile and a way to load external resources
 * \return The decoded content
 * \throw RuntimeError If the content cannot be decoded
 */
TileContent decodeContent(std::span<const uint8_t> bytes, const ContentContext& context);

/**
 * Appends the primitives, materials, and textures of \p source to \p destination,
 * adjusting the material and texture indices.
 */
void appendContent(TileContent& destination, TileContent source);

/// Returns the transform that rotates content with the \p upAxis so that Z is up
glm::dmat4 upAxisTransform(UpAxis upAxis);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILECONTENT___H__
