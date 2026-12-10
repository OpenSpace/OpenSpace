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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__DRACODECODER___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__DRACODECODER___H__

#include <cstdint>
#include <map>
#include <span>
#include <vector>

namespace openspace::threedtiles {

/// A decoded Draco mesh or point cloud
struct DracoGeometry {
    struct Attribute {
        int numberOfComponents = 0;
        /// `numberOfPoints * numberOfComponents` values. Normalized integer attributes
        /// are converted to the range [0, 1] or [-1, 1]
        std::vector<float> values;
    };

    size_t numberOfPoints = 0;
    /// The triangle indices, or empty for point clouds
    std::vector<uint32_t> indices;
    /// The attributes, keyed by their unique id
    std::map<int, Attribute> attributes;
};

/**
 * Decodes Draco-compressed geometry, as used by `KHR_draco_mesh_compression` and
 * `3DTILES_draco_point_compression`.
 *
 * \throw RuntimeError If the \p data cannot be decoded
 */
DracoGeometry decodeDraco(std::span<const uint8_t> data);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__DRACODECODER___H__
