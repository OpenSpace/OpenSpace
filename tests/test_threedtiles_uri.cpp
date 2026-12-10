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

#include <catch2/catch_test_macros.hpp>

#include <modules/globebrowsing/src/threedtiles/resourceloader.h>
#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/misc/exception.h>
#include <cstdint>
#include <string>
#include <vector>

using namespace openspace::threedtiles;

TEST_CASE("ThreedTiles URI: Remote and data URIs", "[threedtiles]") {
    CHECK(isRemoteUri("https://example.com/tileset.json"));
    CHECK(isRemoteUri("HTTP://example.com/tileset.json"));
    CHECK_FALSE(isRemoteUri("C:/data/tileset.json"));
    CHECK_FALSE(isRemoteUri("data:application/octet-stream;base64,AAAA"));

    CHECK(isDataUri("data:image/png;base64,AAAA"));
    CHECK(dataUriMediaType("data:image/png;base64,AAAA") == "image/png");
    CHECK(dataUriMediaType("data:;base64,AAAA").empty());

    const std::vector<uint8_t> decoded =
        decodeDataUri("data:application/octet-stream;base64,AQID");
    CHECK(decoded == std::vector<uint8_t>{ 1, 2, 3 });
    CHECK_THROWS_AS(decodeDataUri("data:text/plain,abc"), openspace::RuntimeError);
}

TEST_CASE("ThreedTiles URI: Extensions", "[threedtiles]") {
    CHECK(uriExtension("https://example.com/a/tileset.JSON?key=1#frag") == "json");
    CHECK(uriExtension("C:/data/tile.b3dm") == "b3dm");
    CHECK(uriExtension("https://example.com/a.b/tile").empty());
}

TEST_CASE("ThreedTiles URI: Resolve local paths", "[threedtiles]") {
    CHECK(resolveUri("C:/data/set/tileset.json", "tiles/0.b3dm") ==
        "C:/data/set/tiles/0.b3dm");
    CHECK(resolveUri("C:\\data\\set\\tileset.json", "./a/../b.glb") ==
        "C:/data/set/b.glb");
    CHECK(resolveUri("C:/data/set/tileset.json", "../other/x.glb") ==
        "C:/data/other/x.glb");
    CHECK(resolveUri("/data/set/tileset.json", "my%20tile.glb") ==
        "/data/set/my tile.glb");
    CHECK(resolveUri("/data/set/tileset.json", "/abs/file.glb") == "/abs/file.glb");
    CHECK(resolveUri("/data/set/tileset.json", "file:///abs/file.glb") ==
        "/abs/file.glb");
}

TEST_CASE("ThreedTiles URI: Resolve remote URLs", "[threedtiles]") {
    const std::string base = "https://example.com/a/b/tileset.json";
    CHECK(resolveUri(base, "c/0.b3dm") == "https://example.com/a/b/c/0.b3dm");
    CHECK(resolveUri(base, "../0.b3dm") == "https://example.com/a/0.b3dm");
    CHECK(resolveUri(base, "/root.glb") == "https://example.com/root.glb");
    CHECK(resolveUri(base, "//cdn.example.com/x.glb") == "https://cdn.example.com/x.glb");
    CHECK(resolveUri(base, "https://other.com/x.glb") == "https://other.com/x.glb");
}

TEST_CASE("ThreedTiles URI: Forward query parameters", "[threedtiles]") {
    const std::string base = "https://example.com/v1/root.json?key=abc";
    CHECK(resolveUri(base, "tile.glb") == "https://example.com/v1/tile.glb?key=abc");
    CHECK(resolveUri(base, "tile.glb?session=1") ==
        "https://example.com/v1/tile.glb?session=1&key=abc");
    // Parameters that the reference already specifies are not overwritten
    CHECK(resolveUri(base, "tile.glb?key=xyz") ==
        "https://example.com/v1/tile.glb?key=xyz");
}

TEST_CASE("ThreedTiles Resource: Decompress gzip", "[threedtiles]") {
    // The output of Python's `gzip.compress` for the text below
    const std::vector<uint8_t> compressed = {
        0x1f, 0x8b, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x02, 0xff, 0xab, 0x56, 0x50,
        0x4a, 0x2c, 0x2e, 0x4e, 0x2d, 0x51, 0xb2, 0x52, 0xa8, 0x56, 0x50, 0x2a, 0x4b,
        0x2d, 0x2a, 0xce, 0xcc, 0xcf, 0x03, 0x72, 0x94, 0x0c, 0xf5, 0x0c, 0x94, 0x14,
        0x6a, 0x15, 0x6a, 0x01, 0x9f, 0x7d, 0x8e, 0x1e, 0x21, 0x00, 0x00, 0x00
    };
    const std::vector<uint8_t> decompressed = decompressGzip(compressed);
    CHECK(
        std::string(decompressed.begin(), decompressed.end()) ==
        "{ \"asset\": { \"version\": \"1.0\" } }"
    );

    // Data that is not compressed is returned unchanged
    const std::vector<uint8_t> plain = { 'a', 'b', 'c' };
    CHECK(decompressGzip(plain) == plain);

    // Truncated data is an error
    const std::vector<uint8_t> truncated(compressed.begin(), compressed.begin() + 20);
    CHECK_THROWS_AS(decompressGzip(truncated), openspace::RuntimeError);
}
