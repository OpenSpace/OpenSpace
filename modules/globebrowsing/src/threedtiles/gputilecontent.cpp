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

#include <modules/globebrowsing/src/threedtiles/gputilecontent.h>

#include <algorithm>
#include <bit>
#include <cstdint>
#include <limits>

namespace {
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;

    // These locations have to match the attribute locations in `threedtiles_vs.glsl`
    constexpr GLuint PositionLocation = 0;
    constexpr GLuint NormalLocation = 1;
    constexpr GLuint TexcoordLocation = 2;
    constexpr GLuint ColorLocation = 3;
    constexpr GLuint InstanceLocation = 4;

    bool isMipmapFilter(int filter) {
        // GL_NEAREST_MIPMAP_NEAREST through GL_LINEAR_MIPMAP_LINEAR
        return filter >= 9984 && filter <= 9987;
    }

    GLuint createTexture(const TextureData& data, size_t& memory) {
        GLuint texture = 0;
        glCreateTextures(GL_TEXTURE_2D, 1, &texture);

        const bool useMipmaps = isMipmapFilter(data.minFilter);
        const int largest = std::max(data.size.x, data.size.y);
        const GLsizei levels = useMipmaps ?
            static_cast<GLsizei>(std::bit_width(static_cast<unsigned int>(largest))) :
            1;
        glTextureStorage2D(texture, levels, GL_RGBA8, data.size.x, data.size.y);
        glTextureSubImage2D(
            texture,
            0,
            0,
            0,
            data.size.x,
            data.size.y,
            GL_RGBA,
            GL_UNSIGNED_BYTE,
            data.rgba.data()
        );
        if (useMipmaps) {
            glGenerateTextureMipmap(texture);
        }

        glTextureParameteri(texture, GL_TEXTURE_WRAP_S, data.wrapS);
        glTextureParameteri(texture, GL_TEXTURE_WRAP_T, data.wrapT);
        glTextureParameteri(texture, GL_TEXTURE_MIN_FILTER, data.minFilter);
        glTextureParameteri(texture, GL_TEXTURE_MAG_FILTER, data.magFilter);
        glObjectLabel(GL_TEXTURE, texture, "3DTiles: Texture");

        // The mipmap chain adds roughly a third of the base level
        const size_t base = data.rgba.size();
        memory += useMipmaps ? base + base / 3 : base;
        return texture;
    }

    glm::dvec3 centerOf(const std::vector<glm::vec3>& positions) {
        if (positions.empty()) {
            return glm::dvec3(0.0);
        }
        glm::vec3 lo = positions.front();
        glm::vec3 hi = positions.front();
        for (const glm::vec3& p : positions) {
            lo = glm::min(lo, p);
            hi = glm::max(hi, p);
        }
        return glm::dvec3(lo + hi) * 0.5;
    }

    GpuTileContent::Primitive createPrimitive(const Primitive& source, size_t& memory) {
        GpuTileContent::Primitive res;
        res.mode = static_cast<GLenum>(static_cast<int>(source.mode));
        res.material = source.material;
        res.hasNormals = !source.normals.empty();
        res.hasTexcoords = !source.texcoords.empty();
        res.hasColors = !source.colors.empty();
        res.instanceCount = static_cast<GLsizei>(source.instanceTransforms.size());
        res.count = static_cast<GLsizei>(
            source.indices.empty() ? source.positions.size() : source.indices.size()
        );

        // If the primitive is instanced, the center of the instances is used for the
        // sorting of transparent primitives
        if (source.instanceTransforms.empty()) {
            const glm::dvec3 c = centerOf(source.positions);
            res.center = glm::dvec3(source.transform * glm::dvec4(c, 1.0));
        }
        else {
            glm::dvec3 sum = glm::dvec3(0.0);
            for (const glm::mat4& m : source.instanceTransforms) {
                sum += glm::dvec3(m[3]);
            }
            sum /= static_cast<double>(source.instanceTransforms.size());
            res.center = glm::dvec3(source.transform * glm::dvec4(sum, 1.0));
        }
        res.transform = source.transform;

        // All vertex attributes are stored one after another in a single buffer
        struct Range {
            GLintptr offset = 0;
            GLsizeiptr size = 0;
        };
        GLsizeiptr total = 0;
        auto reserve = [&total](size_t bytes) {
            const Range r = { .offset = total, .size = static_cast<GLsizeiptr>(bytes) };
            total += r.size;
            return r;
        };
        const Range positions = reserve(source.positions.size() * sizeof(glm::vec3));
        const Range normals = reserve(source.normals.size() * sizeof(glm::vec3));
        const Range texcoords = reserve(source.texcoords.size() * sizeof(glm::vec2));
        const Range colors = reserve(source.colors.size() * sizeof(glm::vec4));
        const Range instances =
            reserve(source.instanceTransforms.size() * sizeof(glm::mat4));

        glCreateBuffers(1, &res.vertexBuffer);
        glNamedBufferStorage(
            res.vertexBuffer,
            std::max<GLsizeiptr>(total, 1),
            nullptr,
            GL_DYNAMIC_STORAGE_BIT
        );
        glObjectLabel(GL_BUFFER, res.vertexBuffer, "3DTiles: Vertices");
        auto upload = [&res](const Range& r, const void* data) {
            if (r.size > 0) {
                glNamedBufferSubData(res.vertexBuffer, r.offset, r.size, data);
            }
        };
        upload(positions, source.positions.data());
        upload(normals, source.normals.data());
        upload(texcoords, source.texcoords.data());
        upload(colors, source.colors.data());
        upload(instances, source.instanceTransforms.data());
        memory += static_cast<size_t>(total);

        glCreateVertexArrays(1, &res.vao);
        glObjectLabel(GL_VERTEX_ARRAY, res.vao, "3DTiles: VAO");
        auto addAttribute = [&res](GLuint location, const Range& r, GLint components) {
            if (r.size == 0) {
                return;
            }
            const GLsizei stride = static_cast<GLsizei>(components * sizeof(float));
            const GLuint vao = res.vao;
            glVertexArrayVertexBuffer(vao, location, res.vertexBuffer, r.offset, stride);
            glEnableVertexArrayAttrib(vao, location);
            glVertexArrayAttribFormat(vao, location, components, GL_FLOAT, GL_FALSE, 0);
            glVertexArrayAttribBinding(res.vao, location, location);
        };
        addAttribute(PositionLocation, positions, 3);
        addAttribute(NormalLocation, normals, 3);
        addAttribute(TexcoordLocation, texcoords, 2);
        addAttribute(ColorLocation, colors, 4);

        if (instances.size > 0) {
            // A mat4 attribute occupies four consecutive locations, one per column, that
            // all read from the same binding which advances once per instance
            glVertexArrayVertexBuffer(
                res.vao,
                InstanceLocation,
                res.vertexBuffer,
                instances.offset,
                sizeof(glm::mat4)
            );
            glVertexArrayBindingDivisor(res.vao, InstanceLocation, 1);
            for (GLuint i = 0; i < 4; i++) {
                const GLuint location = InstanceLocation + i;
                glEnableVertexArrayAttrib(res.vao, location);
                glVertexArrayAttribFormat(
                    res.vao,
                    location,
                    4,
                    GL_FLOAT,
                    GL_FALSE,
                    static_cast<GLuint>(i * sizeof(glm::vec4))
                );
                glVertexArrayAttribBinding(res.vao, location, InstanceLocation);
            }
        }

        if (!source.indices.empty()) {
            const GLsizeiptr size =
                static_cast<GLsizeiptr>(source.indices.size() * sizeof(uint32_t));
            glCreateBuffers(1, &res.indexBuffer);
            glNamedBufferStorage(
                res.indexBuffer,
                size,
                source.indices.data(),
                GL_NONE_BIT
            );
            glObjectLabel(GL_BUFFER, res.indexBuffer, "3DTiles: Indices");
            glVertexArrayElementBuffer(res.vao, res.indexBuffer);
            memory += static_cast<size_t>(size);
        }

        return res;
    }
} // namespace

namespace openspace::threedtiles {

GpuTileContent::GpuTileContent(const TileContent& content)
    : _materials(content.materials)
{
    _textures.reserve(content.textures.size());
    for (const TextureData& texture : content.textures) {
        if (texture.size.x > 0 && texture.size.y > 0 && !texture.rgba.empty()) {
            _textures.push_back(createTexture(texture, _gpuMemory));
        }
        else {
            _textures.push_back(0);
        }
    }

    _primitives.reserve(content.primitives.size());
    for (const threedtiles::Primitive& primitive : content.primitives) {
        if (primitive.positions.empty()) {
            continue;
        }
        _primitives.push_back(createPrimitive(primitive, _gpuMemory));
    }
}

GpuTileContent::~GpuTileContent() {
    for (const Primitive& p : _primitives) {
        glDeleteVertexArrays(1, &p.vao);
        glDeleteBuffers(1, &p.vertexBuffer);
        if (p.indexBuffer != 0) {
            glDeleteBuffers(1, &p.indexBuffer);
        }
    }
    for (const GLuint texture : _textures) {
        if (texture != 0) {
            glDeleteTextures(1, &texture);
        }
    }
}

const std::vector<GpuTileContent::Primitive>& GpuTileContent::primitives() const {
    return _primitives;
}

const std::vector<Material>& GpuTileContent::materials() const {
    return _materials;
}

GLuint GpuTileContent::texture(int index) const {
    if (index < 0 || index >= static_cast<int>(_textures.size())) {
        return 0;
    }
    return _textures[index];
}

size_t GpuTileContent::gpuMemory() const {
    return _gpuMemory;
}

void GpuTileContent::draw(const Primitive& primitive) {
    glBindVertexArray(primitive.vao);
    const GLsizei instances = std::max(primitive.instanceCount, 1);
    if (primitive.indexBuffer != 0) {
        glDrawElementsInstanced(
            primitive.mode,
            primitive.count,
            GL_UNSIGNED_INT,
            nullptr,
            instances
        );
    }
    else {
        glDrawArraysInstanced(primitive.mode, 0, primitive.count, instances);
    }
    glBindVertexArray(0);
}

} // namespace openspace::threedtiles
