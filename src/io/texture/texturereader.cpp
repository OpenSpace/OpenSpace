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

#include <openspace/io/texture/texturereader.h>

#include <openspace/format.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/opengl/texture.h>
#include <stb_image.h>
#include <algorithm>
#include <cstring>
#include <span>
#include <string_view>
#include <thread>
#include <utility>

namespace {
    using namespace openspace;
    using namespace openspace::io::texture;

    ImageInfo loadImageData(unsigned char* data, int x, int y, int n,
                            std::string_view message)
    {
        if (!data) {
            throw TextureLoadException(
                message,
                std::format("Error reading image data: {}", stbi_failure_reason())
            );
        }

        // Copy data into vector
        std::vector<std::byte> vec(
            reinterpret_cast<std::byte*>(data),
            reinterpret_cast<std::byte*>(data) + (x * y * n)
        );

        // Done with the data, let's free it
        stbi_image_free(data);

        return {
            .dimensions = glm::ivec2(x, y),
            .nChannels = n,
            .data = std::move(vec)
        };
    }
} // namespace

namespace openspace::io::texture {

MissingReaderException::MissingReaderException(std::string extension,
                                               std::filesystem::path file_)
    : RuntimeError(
        std::format(
            "No reader found for extension '{}' with file '{}'", extension, file_
        ),
        "IO"
    )
    , fileExtension(std::move(extension))
    , file(std::move(file_))
{}

TextureLoadException::TextureLoadException(std::filesystem::path name,
                                           std::string msg)
    : RuntimeError(std::format("Error loading texture '{}'", name), "IO")
    , filename(std::move(name))
    , errorMessage(std::move(msg))
{}

InvalidLoadException::InvalidLoadException(std::span<const std::byte> memory)
    : RuntimeError(
        std::format(
            "Error loading texture at location {} with size {}",
            static_cast<const void*>(memory.data()), memory.size()
        ),
        "IO"
    )
    , _memory(std::move(memory))
{}

ImageInfo loadImage(const std::filesystem::path& filename) {
    assert_msg(!filename.empty(), "Filename must not be empty");

    std::string extension = std::filesystem::path(filename).extension().string();
    if (!extension.empty()) {
        extension = extension.substr(1);
    }
    assert_msg(!extension.empty(), "Filename must have an extension");

    if (!isSupportedReadExtension(extension)) {
        throw MissingReaderException(extension, filename);
    }

    const std::string f = filename.string();
    int x = 0;
    int y = 0;
    int n = 0;

    stbi_set_flip_vertically_on_load_thread(1);
    unsigned char* data = stbi_load(f.c_str(), &x, &y, &n, 0);
    stbi_set_flip_vertically_on_load_thread(0);

    return loadImageData(data, x, y, n, f);
}

std::future<ImageInfo> loadImageAsync(const std::filesystem::path& filename) {
    return std::async(std::launch::async, [filename]() { return loadImage(filename); });
}

ImageInfo loadImage(std::span<const std::byte> memory, const std::string& format) {
    assert_msg(!memory.empty(), "Memory must not be empty");

    if (!isSupportedReadExtension(format)) {
        throw InvalidLoadException(memory);
    }

    int x = 0;
    int y = 0;
    int n = 0;

    stbi_set_flip_vertically_on_load_thread(1);
    unsigned char* data = stbi_load_from_memory(
        reinterpret_cast<const unsigned char*>(memory.data()),
        static_cast<int>(memory.size()),
        &x,
        &y,
        &n,
        0
    );
    stbi_set_flip_vertically_on_load_thread(0);

    return loadImageData(data, x, y, n, "Memory");
}

std::unique_ptr<opengl::Texture> loadTexture(const ImageInfo& info, int nDimensions,
                                             opengl::Texture::SamplerInit samplerSettings)
{
    const GLenum type = [](int d) {
        switch (d) {
            case 1: return GL_TEXTURE_1D;
            case 2: return GL_TEXTURE_2D;
            case 3: return GL_TEXTURE_3D;
            default:
                throw RuntimeError(std::format("Unsupported dimensionality '{}'", d));
        }
    }(nDimensions);

    std::unique_ptr<opengl::Texture> texture =
        std::make_unique<opengl::Texture>(
            opengl::Texture::FormatInit{
                .dimensions = glm::uvec3(info.dimensions.x, info.dimensions.y, 1),
                .type = type,
                .format = opengl::Texture::formatFromNumChannels(info.nChannels),
                .dataType = GL_UNSIGNED_BYTE
            },
            samplerSettings,
            reinterpret_cast<const std::byte*>(info.data.data())
        );
    return texture;
}

std::unique_ptr<opengl::Texture> loadTexture(const std::filesystem::path& filename,
                                                                          int nDimensions,
                                             opengl::Texture::SamplerInit samplerSettings)
{
    assert_msg(!filename.empty(), "Filename must not be empty");
    assert_msg(nDimensions >= 1 && nDimensions <= 3, "nDimensions must be 1, 2, or 3");

    ImageInfo info = loadImage(filename);
    return loadTexture(info, nDimensions, std::move(samplerSettings));
}

std::unique_ptr<opengl::Texture> loadTexture(std::span<const std::byte> memory,
                                             int nDimensions,
                                             opengl::Texture::SamplerInit samplerSettings,
                                             const std::string& format)
{
    ImageInfo info = loadImage(memory, format);
    return loadTexture(info, nDimensions, std::move(samplerSettings));
}

ImageInfo imageInfo(const std::filesystem::path& filename) {
    std::string extension = std::filesystem::path(filename).extension().string();
    if (!extension.empty()) {
        extension = extension.substr(1);
    }
    assert_msg(!extension.empty(), "Filename must have an extension");

    if (!isSupportedReadExtension(extension)) {
        throw MissingReaderException(extension, filename);
    }

    const std::string f = filename.string();
    int x = 0;
    int y = 0;
    int n = 0;
    stbi_info(f.c_str(), &x, &y, &n);

    return {
        .dimensions = glm::ivec2(x, y),
        .nChannels = n,
        .data = {}
    };
}

bool isSupportedReadExtension(std::string_view extension) {
    const std::string e = toLowerCase(extension);
    std::vector<std::string> extensions = supportedReadExtensions();
    return std::ranges::find(extensions, e) != extensions.end();
}

std::vector<std::string> supportedReadExtensions() {
    // Taken from stb_image.h
    return  {
        "jpeg", "jpg",
        "png",
        "bmp",
        "psd",  // Photoshop
        "tga",
        "gif",
        "hdr",  // Radiance RGBE format
        "pic",  // Softimage PIC
        "ppm", "pgm"
    };
}

} // namespace openspace::io::texture
