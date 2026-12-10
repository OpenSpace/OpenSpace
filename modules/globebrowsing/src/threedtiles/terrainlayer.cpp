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

#include <modules/globebrowsing/src/threedtiles/terrainlayer.h>

#include <openspace/json.h>
#include <openspace/misc/exception.h>
#include <openspace/util/ellipsoid.h>
#include <format>

namespace {
    // These values follow the estimate used by CesiumJS for heightmap-based terrain
    // with a tile width of 65 samples and two tiles at level 0
    constexpr double HeightmapTerrainQuality = 0.25;
    constexpr double TileImageWidth = 65.0;
    constexpr double NumberOfLevelZeroTilesX = 2.0;

    // If a layer does not specify its maximum level, its availability decides which
    // tiles exist
    constexpr int DefaultMaximumZoom = 30;

    void replaceAll(std::string& str, std::string_view from, std::string_view to) {
        size_t pos = str.find(from);
        while (pos != std::string::npos) {
            str.replace(pos, from.size(), to);
            pos = str.find(from, pos + to.size());
        }
    }
} // namespace

namespace openspace::threedtiles {

TerrainLayer TerrainLayer::fromJson(std::string_view json) {
    nlohmann::json parsed;
    try {
        parsed = nlohmann::json::parse(json);
    }
    catch (const nlohmann::json::exception& e) {
        throw RuntimeError(
            std::format("Invalid layer.json: {}", e.what()),
            "ThreedTiles"
        );
    }

    if (!parsed.is_object()) {
        throw RuntimeError("The layer.json must contain an object", "ThreedTiles");
    }

    const std::string format = parsed.value("format", "quantized-mesh-1.0");
    if (!format.starts_with("quantized-mesh")) {
        throw RuntimeError(
            std::format("Unsupported terrain format '{}'", format),
            "ThreedTiles"
        );
    }

    const std::string projection = parsed.value("projection", "EPSG:4326");
    if (projection != "EPSG:4326") {
        throw RuntimeError(
            std::format("Unsupported terrain projection '{}'", projection),
            "ThreedTiles"
        );
    }

    TerrainLayer layer;
    if (!parsed.contains("tiles") || !parsed["tiles"].is_array() ||
        parsed["tiles"].empty())
    {
        throw RuntimeError(
            "The layer.json does not contain any tile URLs",
            "ThreedTiles"
        );
    }
    for (const nlohmann::json& t : parsed["tiles"]) {
        layer.tiles.push_back(t.get<std::string>());
    }
    layer.version = parsed.value("version", "");
    layer.minZoom = parsed.value("minzoom", 0);
    layer.maxZoom = parsed.value("maxzoom", DefaultMaximumZoom);
    layer.isTms = parsed.value("scheme", "tms") != "slippyMap";
    if (parsed.contains("extensions") && parsed["extensions"].is_array()) {
        for (const nlohmann::json& e : parsed["extensions"]) {
            layer.extensions.push_back(e.get<std::string>());
        }
    }
    if (parsed.contains("metadataAvailability")) {
        layer.metadataAvailability = parsed["metadataAvailability"].get<int>();
    }
    if (parsed.contains("available") && parsed["available"].is_array()) {
        int level = 0;
        for (const nlohmann::json& ranges : parsed["available"]) {
            for (const nlohmann::json& r : ranges) {
                layer.addAvailability(
                    level,
                    Range {
                        .startX = r.at("startX").get<int>(),
                        .startY = r.at("startY").get<int>(),
                        .endX = r.at("endX").get<int>(),
                        .endY = r.at("endY").get<int>()
                    }
                );
            }
            level++;
        }
    }
    return layer;
}

bool TerrainLayer::isAvailable(const TerrainTileId& id) const {
    if (id.level < minZoom || id.level > maxZoom) {
        return false;
    }
    if (available.empty()) {
        return true;
    }
    if (id.level >= static_cast<int>(available.size())) {
        return false;
    }
    // The availability is given in the tile scheme of the layer
    const int y = isTms ? id.y : (1 << id.level) - 1 - id.y;
    for (const Range& r : available[id.level]) {
        if (id.x >= r.startX && id.x <= r.endX && y >= r.startY && y <= r.endY) {
            return true;
        }
    }
    return false;
}

void TerrainLayer::addAvailability(int level, const Range& range) {
    if (level >= static_cast<int>(available.size())) {
        available.resize(level + 1);
    }
    available[level].push_back(range);
}

std::string TerrainLayer::tileUri(const TerrainTileId& id) const {
    std::string uri = tiles.front();
    const int y = isTms ? id.y : (1 << id.level) - 1 - id.y;
    replaceAll(uri, "{z}", std::to_string(id.level));
    replaceAll(uri, "{x}", std::to_string(id.x));
    replaceAll(uri, "{y}", std::to_string(y));
    replaceAll(uri, "{version}", version);
    return uri;
}

BoundingVolume::Region TerrainLayer::tileRegion(const TerrainTileId& id,
                                                double minimumHeight,
                                                double maximumHeight)
{
    const double tilesX = static_cast<double>(2 << id.level);
    const double tilesY = static_cast<double>(1 << id.level);
    const double width = 2.0 * glm::pi<double>() / tilesX;
    const double height = glm::pi<double>() / tilesY;
    const double west = -glm::pi<double>() + id.x * width;
    const double south = -glm::half_pi<double>() + id.y * height;
    return BoundingVolume::Region {
        .west = west,
        .south = south,
        .east = west + width,
        .north = south + height,
        .minimumHeight = minimumHeight,
        .maximumHeight = maximumHeight
    };
}

double TerrainLayer::geometricError(int level, const Ellipsoid& ellipsoid) {
    const double levelZero = ellipsoid.maximumRadius() * 2.0 * glm::pi<double>() *
        HeightmapTerrainQuality / (TileImageWidth * NumberOfLevelZeroTilesX);
    return levelZero / static_cast<double>(1 << level);
}

} // namespace openspace::threedtiles
