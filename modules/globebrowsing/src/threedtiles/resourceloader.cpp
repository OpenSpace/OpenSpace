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

#include <modules/globebrowsing/src/threedtiles/resourceloader.h>

#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/json.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/util/httprequest.h>
#include <zlib.h>
#include <algorithm>
#include <array>
#include <chrono>
#include <filesystem>
#include <format>
#include <fstream>
#include <string_view>

namespace {
    using namespace openspace;

    constexpr std::chrono::milliseconds RequestTimeout = std::chrono::seconds(60);

    std::vector<uint8_t> readFile(const std::string& path) {
        std::ifstream file = std::ifstream(
            std::filesystem::path(path),
            std::ios::binary | std::ios::ate
        );
        if (!file.good()) {
            throw RuntimeError(
                std::format("Could not open file '{}'", path),
                "ThreedTiles"
            );
        }
        const std::streamsize size = file.tellg();
        file.seekg(0, std::ios::beg);
        std::vector<uint8_t> data(
            static_cast<size_t>(std::max<std::streamsize>(size, 0))
        );
        if (size > 0 && !file.read(reinterpret_cast<char*>(data.data()), size)) {
            throw RuntimeError(
                std::format("Could not read file '{}'", path),
                "ThreedTiles"
            );
        }
        return data;
    }

    std::vector<uint8_t> download(const std::string& url,
                                  const std::vector<std::string>& headers)
    {
        HttpRequest request = HttpRequest(url, logging::LogLevel::Debug);
        for (const std::string& header : headers) {
            request.addHeader(header);
        }
        std::vector<uint8_t> data;
        request.onData([&data](char* buffer, size_t size) {
            data.insert(data.end(), buffer, buffer + size);
            return true;
        });
        if (!request.perform(RequestTimeout)) {
            throw RuntimeError(
                std::format("Failed to download '{}'", url),
                "ThreedTiles"
            );
        }
        return data;
    }
} // namespace

namespace openspace::threedtiles {

std::vector<uint8_t> fetchResource(const std::string& uri,
                                   const std::vector<std::string>& headers)
{
    if (isDataUri(uri)) {
        return decodeDataUri(uri);
    }
    std::vector<uint8_t> data = isRemoteUri(uri) ? download(uri, headers) : readFile(uri);
    return decompressGzip(std::move(data));
}

std::vector<uint8_t> decompressGzip(std::vector<uint8_t> data) {
    const bool isGzip = data.size() >= 2 && data[0] == 0x1F && data[1] == 0x8B;
    if (!isGzip) {
        return data;
    }

    z_stream stream = {};
    // Adding 16 to the window bits makes zlib expect a gzip header
    if (inflateInit2(&stream, 16 + MAX_WBITS) != Z_OK) {
        throw RuntimeError("Failed to initialize gzip decompression", "ThreedTiles");
    }
    defer { inflateEnd(&stream); };

    std::vector<uint8_t> result;
    std::array<uint8_t, 65536> chunk;
    stream.next_in = data.data();
    stream.avail_in = static_cast<uInt>(data.size());
    int status = Z_OK;
    while (status != Z_STREAM_END) {
        stream.next_out = chunk.data();
        stream.avail_out = static_cast<uInt>(chunk.size());
        status = inflate(&stream, Z_NO_FLUSH);
        if (status != Z_OK && status != Z_STREAM_END) {
            throw RuntimeError("Invalid gzip data", "ThreedTiles");
        }
        result.insert(result.end(), chunk.data(), stream.next_out);
        if (status == Z_OK && stream.avail_in == 0 && stream.avail_out != 0) {
            throw RuntimeError("Truncated gzip data", "ThreedTiles");
        }
    }
    return result;
}

IonEndpoint requestIonEndpoint(int assetId, const std::string& accessToken,
                               const std::string& server)
{
    const std::string_view root =
        server.ends_with('/') ? std::string_view(server).substr(0, server.size() - 1) :
        std::string_view(server);
    const std::string url = std::format(
        "{}/v1/assets/{}/endpoint?access_token={}",
        root,
        assetId,
        accessToken
    );
    const std::vector<uint8_t> data = download(url, {});
    IonEndpoint endpoint;
    try {
        const nlohmann::json json = nlohmann::json::parse(data.begin(), data.end());
        endpoint.type = json.at("type").get<std::string>();
        endpoint.url = json.at("url").get<std::string>();
        endpoint.accessToken = json.value("accessToken", "");
    }
    catch (const nlohmann::json::exception& e) {
        throw RuntimeError(
            std::format("Invalid Cesium ion endpoint response: {}", e.what()),
            "ThreedTiles"
        );
    }

    if (endpoint.type == "TERRAIN") {
        // The URL of terrain assets points to the directory containing the layer.json
        endpoint.url = resolveUri(endpoint.url, "layer.json");
    }
    else if (endpoint.type != "3DTILES") {
        throw RuntimeError(
            std::format("Unsupported Cesium ion asset type '{}'", endpoint.type),
            "ThreedTiles"
        );
    }
    return endpoint;
}

} // namespace openspace::threedtiles
