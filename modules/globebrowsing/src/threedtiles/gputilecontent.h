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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GPUTILECONTENT___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GPUTILECONTENT___H__

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <openspace/glm.h>
#include <openspace/opengl/gl.h>
#include <cstddef>
#include <vector>

namespace openspace::threedtiles {

/**
 * The OpenGL resources of a tile's decoded content. Each primitive gets its own vertex
 * array object with fixed attribute locations: 0 position, 1 normal, 2 texture
 * coordinates, 3 color, and 4-7 the per-instance transform. Attributes that a primitive
 * does not have are disabled and must not be read by the shader.
 */
class GpuTileContent {
public:
    struct Primitive {
        GLuint vao = 0;
        GLuint vertexBuffer = 0;
        GLuint indexBuffer = 0;
        GLenum mode = GL_TRIANGLES;
        /// The number of indices, or vertices if the primitive is not indexed
        GLsizei count = 0;
        /// The number of instances, or 0 if the primitive is not instanced
        GLsizei instanceCount = 0;
        bool hasNormals = false;
        bool hasTexcoords = false;
        bool hasColors = false;
        /// The index into #materials, or -1 for the default material
        int material = -1;
        /// The transform from the vertex positions to the tile's coordinate frame
        glm::dmat4 transform = glm::dmat4(1.0);
        /// The center of the primitive's vertices in the tile's coordinate frame
        glm::dvec3 center = glm::dvec3(0.0);
    };

    /**
     * Uploads the \p content to the GPU. The CPU-side vertex data is not retained.
     *
     * \pre Must be called on the thread that owns the OpenGL context
     */
    explicit GpuTileContent(const TileContent& content);
    ~GpuTileContent();

    GpuTileContent(const GpuTileContent&) = delete;
    GpuTileContent& operator=(const GpuTileContent&) = delete;

    const std::vector<Primitive>& primitives() const;
    const std::vector<Material>& materials() const;

    /// Returns the texture object for the texture \p index, or 0 if there is none
    GLuint texture(int index) const;

    /// Returns the approximate amount of GPU memory used by this content in bytes
    size_t gpuMemory() const;

    /// Issues the draw call for the \p primitive with the currently active program
    static void draw(const Primitive& primitive);

private:
    std::vector<Primitive> _primitives;
    std::vector<Material> _materials;
    std::vector<GLuint> _textures;
    size_t _gpuMemory = 0;
};

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GPUTILECONTENT___H__
