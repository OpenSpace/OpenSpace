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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GLTFLOADER___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GLTFLOADER___H__

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <openspace/glm.h>
#include <cstdint>
#include <span>
#include <string_view>

namespace openspace::threedtiles {

/// The chunks of a binary glTF (GLB) file
struct GlbChunks {
    std::string_view json;
    std::span<const uint8_t> binary;
};

/**
 * Splits a binary glTF file into its JSON and binary chunks.
 *
 * \throw RuntimeError If the \p bytes are not a valid GLB file
 */
GlbChunks parseGlb(std::span<const uint8_t> bytes);

/**
 * Decodes a glTF 2.0 asset, given either as a binary glTF file or as a glTF JSON
 * document, into renderable primitives. The default scene is traversed and every mesh
 * primitive is emitted with the transform
 * `contentTransform * rtc * upAxisTransform(context.gltfUpAxis) * nodeTransform`,
 * where `rtc` is the translation of the `CESIUM_RTC` extension, if present.
 *
 * Supported are all vertex attribute formats of glTF 2.0 and `KHR_mesh_quantization`,
 * sparse accessors, the `KHR_draco_mesh_compression`, `EXT_meshopt_compression`, and
 * `KHR_meshopt_compression` geometry compression, PNG, JPEG and KTX2
 * (`KHR_texture_basisu`) images, `KHR_texture_transform`, `KHR_materials_unlit`,
 * `EXT_mesh_gpu_instancing`, and a fallback for `KHR_techniques_webgl` materials.
 *
 * \param bytes The binary glTF file or glTF JSON document
 * \param context Provides the URI and the fetch function for external buffers and
 *        images, and the up axis
 * \param contentTransform A transform that is applied after all glTF transforms
 * \return The decoded content
 * \throw RuntimeError If the asset is invalid or requires an unsupported extension
 */
TileContent decodeGltf(std::span<const uint8_t> bytes, const ContentContext& context,
    const glm::dmat4& contentTransform);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__GLTFLOADER___H__
