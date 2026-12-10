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

#include <modules/globebrowsing/src/threedtiles/textureimage.h>

#include <openspace/io/texture/texturereader.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/opengl/gl.h>
// The KTX header declares its own OpenGL types unless `GL_NO_ERROR` is defined. These
// would be ambiguous with the glbinding types, which do not define that macro
#define GL_NO_ERROR 0
#include <ktx.h>
#undef GL_NO_ERROR
#include <array>
#include <cstring>
#include <format>

namespace {
    // Vulkan format identifiers of the uncompressed 8-bit formats in KTX2 files
    constexpr uint32_t VkFormatR8G8B8Unorm = 23;
    constexpr uint32_t VkFormatR8G8B8Srgb = 29;
    constexpr uint32_t VkFormatR8G8B8A8Unorm = 37;
    constexpr uint32_t VkFormatR8G8B8A8Srgb = 43;

    bool hasPrefix(std::span<const uint8_t> bytes, std::span<const uint8_t> prefix) {
        return bytes.size() >= prefix.size() &&
            std::memcmp(bytes.data(), prefix.data(), prefix.size()) == 0;
    }

    using namespace openspace::threedtiles;

    void flipRows(TextureData& texture) {
        const size_t rowSize = static_cast<size_t>(texture.size.x) * 4;
        std::vector<uint8_t> row(rowSize);
        for (int y = 0; y < texture.size.y / 2; y++) {
            uint8_t* top = texture.rgba.data() + y * rowSize;
            uint8_t* bottom = texture.rgba.data() + (texture.size.y - 1 - y) * rowSize;
            std::memcpy(row.data(), top, rowSize);
            std::memcpy(top, bottom, rowSize);
            std::memcpy(bottom, row.data(), rowSize);
        }
    }

    TextureData decodeKtx2(std::span<const uint8_t> bytes) {
        ktxTexture2* texture = nullptr;
        const KTX_error_code createResult = ktxTexture2_CreateFromMemory(
            bytes.data(),
            bytes.size(),
            KTX_TEXTURE_CREATE_LOAD_IMAGE_DATA_BIT,
            &texture
        );
        if (createResult != KTX_SUCCESS) {
            throw openspace::RuntimeError(
                std::format("Invalid KTX2 image: {}", ktxErrorString(createResult)),
                "ThreedTiles"
            );
        }
        ktxTexture* base = reinterpret_cast<ktxTexture*>(texture);
        defer { ktxTexture_Destroy(base); };

        if (ktxTexture2_NeedsTranscoding(texture)) {
            const KTX_error_code transcodeResult =
                ktxTexture2_TranscodeBasis(texture, KTX_TTF_RGBA32, 0);
            if (transcodeResult != KTX_SUCCESS) {
                throw openspace::RuntimeError(
                    std::format(
                        "Failed to transcode KTX2 image: {}",
                        ktxErrorString(transcodeResult)
                    ),
                    "ThreedTiles"
                );
            }
        }

        const uint32_t format = texture->vkFormat;
        const bool isRgba =
            format == VkFormatR8G8B8A8Unorm || format == VkFormatR8G8B8A8Srgb;
        const bool isRgb = format == VkFormatR8G8B8Unorm || format == VkFormatR8G8B8Srgb;
        if (!isRgba && !isRgb) {
            throw openspace::RuntimeError(
                std::format("Unsupported KTX2 pixel format {}", format),
                "ThreedTiles"
            );
        }

        ktx_size_t offset = 0;
        ktxTexture_GetImageOffset(base, 0, 0, 0, &offset);
        const uint8_t* pixels = ktxTexture_GetData(base) + offset;

        TextureData result;
        result.size = glm::ivec2(texture->baseWidth, texture->baseHeight);
        const size_t nPixels = static_cast<size_t>(result.size.x) * result.size.y;
        result.rgba.resize(nPixels * 4);
        if (isRgba) {
            std::memcpy(result.rgba.data(), pixels, nPixels * 4);
        }
        else {
            for (size_t i = 0; i < nPixels; i++) {
                result.rgba[i * 4 + 0] = pixels[i * 3 + 0];
                result.rgba[i * 4 + 1] = pixels[i * 3 + 1];
                result.rgba[i * 4 + 2] = pixels[i * 3 + 2];
                result.rgba[i * 4 + 3] = 255;
            }
        }
        // KTX2 images in glTF have their origin in the top left corner
        flipRows(result);
        return result;
    }

    TextureData decodeWithImageReader(std::span<const uint8_t> bytes,
                                      const std::string& format)
    {
        // The image reader expects a mutable buffer
        std::vector<uint8_t> copy = std::vector<uint8_t>(bytes.begin(), bytes.end());
        openspace::io::texture::ImageInfo info;
        try {
            info = openspace::io::texture::loadImage(copy.data(), copy.size(), format);
        }
        catch (const std::exception& e) {
            throw openspace::RuntimeError(
                std::format("Failed to decode {} image: {}", format, e.what()),
                "ThreedTiles"
            );
        }

        // The image reader already flips the image so that its rows are bottom-up
        TextureData result;
        result.size = info.dimensions;
        const size_t nPixels = static_cast<size_t>(result.size.x) * result.size.y;
        const int n = info.nChannels;
        if (n < 1 || n > 4 || info.data.size() < nPixels * n) {
            throw openspace::RuntimeError("Unexpected image layout", "ThreedTiles");
        }
        result.rgba.resize(nPixels * 4);
        const uint8_t* src = reinterpret_cast<const uint8_t*>(info.data.data());
        for (size_t i = 0; i < nPixels; i++) {
            const uint8_t* p = src + i * n;
            uint8_t* d = &result.rgba[i * 4];
            switch (n) {
                case 1:
                    d[0] = d[1] = d[2] = p[0];
                    d[3] = 255;
                    break;
                case 2:
                    d[0] = d[1] = d[2] = p[0];
                    d[3] = p[1];
                    break;
                case 3:
                    d[0] = p[0];
                    d[1] = p[1];
                    d[2] = p[2];
                    d[3] = 255;
                    break;
                case 4:
                    std::memcpy(d, p, 4);
                    break;
                default:
                    throw openspace::MissingCaseException();
            }
        }
        return result;
    }
} // namespace

namespace openspace::threedtiles {

TextureData decodeImage(std::span<const uint8_t> bytes) {
    constexpr std::array<uint8_t, 12> Ktx2Magic = {
        0xAB, 0x4B, 0x54, 0x58, 0x20, 0x32, 0x30, 0xBB, 0x0D, 0x0A, 0x1A, 0x0A
    };
    constexpr std::array<uint8_t, 4> PngMagic = { 0x89, 0x50, 0x4E, 0x47 };
    constexpr std::array<uint8_t, 2> JpegMagic = { 0xFF, 0xD8 };

    if (hasPrefix(bytes, Ktx2Magic)) {
        return decodeKtx2(bytes);
    }
    if (hasPrefix(bytes, PngMagic)) {
        return decodeWithImageReader(bytes, "png");
    }
    if (hasPrefix(bytes, JpegMagic)) {
        return decodeWithImageReader(bytes, "jpg");
    }
    throw RuntimeError("Unsupported image format", "ThreedTiles");
}

} // namespace openspace::threedtiles
