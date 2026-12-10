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

#include <modules/globebrowsing/src/threedtiles/tileset.h>

#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/json.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/stringhelper.h>
#include <algorithm>
#include <array>
#include <format>
#include <limits>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;
    // Disambiguate from the tiles of the globe's chunked LOD
    using Tile = openspace::threedtiles::Tile;

    // The initial height range of terrain tiles before their content is loaded, which
    // covers the deepest ocean trench and the highest mountain on Earth
    constexpr double InitialTerrainMinimumHeight = -11000.0;
    constexpr double InitialTerrainMaximumHeight = 9000.0;

    template <size_t N>
    std::array<double, N> readNumbers(const nlohmann::json& json, std::string_view what) {
        if (!json.is_array() || json.size() != N) {
            throw RuntimeError(
                std::format("A {} must be an array of {} numbers", what, N),
                "ThreedTiles"
            );
        }
        std::array<double, N> values;
        for (size_t i = 0; i < N; i++) {
            values[i] = json[i].get<double>();
        }
        return values;
    }

    glm::dmat4 readTransform(const nlohmann::json& json) {
        const std::array<double, 16> m = readNumbers<16>(json, "transform");
        // The transform is stored in column-major order, as are glm matrices
        glm::dmat4 result;
        for (int column = 0; column < 4; column++) {
            for (int row = 0; row < 4; row++) {
                result[column][row] = m[column * 4 + row];
            }
        }
        return result;
    }

    BoundingVolume readBoundingVolume(const nlohmann::json& json) {
        if (json.contains("box")) {
            const std::array<double, 12> b = readNumbers<12>(json["box"], "box");
            return BoundingVolume(BoundingVolume::Box {
                .center = glm::dvec3(b[0], b[1], b[2]),
                .halfAxes = glm::dmat3(
                    b[3], b[4], b[5],
                    b[6], b[7], b[8],
                    b[9], b[10], b[11]
                )
            });
        }
        if (json.contains("region")) {
            const std::array<double, 6> r = readNumbers<6>(json["region"], "region");
            return BoundingVolume(BoundingVolume::Region {
                .west = r[0],
                .south = r[1],
                .east = r[2],
                .north = r[3],
                .minimumHeight = r[4],
                .maximumHeight = r[5]
            });
        }
        if (json.contains("sphere")) {
            const std::array<double, 4> s = readNumbers<4>(json["sphere"], "sphere");
            return BoundingVolume(BoundingVolume::Sphere {
                .center = glm::dvec3(s[0], s[1], s[2]),
                .radius = s[3]
            });
        }
        throw RuntimeError(
            "A bounding volume must be a box, a region, or a sphere",
            "ThreedTiles"
        );
    }

    UpAxis readUpAxis(const nlohmann::json& tileset) {
        if (!tileset.contains("asset") || !tileset["asset"].contains("gltfUpAxis")) {
            return UpAxis::Y;
        }
        const std::string axis =
            toUpperCase(tileset["asset"]["gltfUpAxis"].get<std::string>());
        if (axis == "X") {
            return UpAxis::X;
        }
        if (axis == "Z") {
            return UpAxis::Z;
        }
        return UpAxis::Y;
    }

    std::optional<std::string> readContentUri(const nlohmann::json& content) {
        // `url` was used by pre-1.0 versions of the specification
        if (content.contains("uri")) {
            return content["uri"].get<std::string>();
        }
        if (content.contains("url")) {
            return content["url"].get<std::string>();
        }
        return std::nullopt;
    }

    struct ParseContext {
        const std::string& baseUri;
        const Ellipsoid& ellipsoid;
        UpAxis upAxis;
        uint64_t& nextId;
    };

    Tile parseTile(const nlohmann::json& json, const ParseContext& context,
                   const glm::dmat4& parentTransform, Tile::Refine parentRefine)
    {
        if (!json.is_object()) {
            throw RuntimeError("A tile must be an object", "ThreedTiles");
        }
        if (json.contains("implicitTiling")) {
            throw RuntimeError(
                "Tilesets with implicit tiling are not supported",
                "ThreedTiles"
            );
        }

        Tile tile;
        tile.id = context.nextId;
        context.nextId++;
        tile.gltfUpAxis = context.upAxis;

        if (!json.contains("geometricError")) {
            throw RuntimeError("A tile must have a geometricError", "ThreedTiles");
        }

        tile.refine = parentRefine;
        if (json.contains("refine")) {
            const std::string refine = toUpperCase(json["refine"].get<std::string>());
            tile.refine = refine == "ADD" ? Tile::Refine::Add : Tile::Refine::Replace;
        }

        if (json.contains("transform")) {
            tile.transform = readTransform(json["transform"]);
        }
        tile.computedTransform = parentTransform * tile.transform;

        // The geometric error is given in the coordinate frame of the tile, so it is
        // scaled together with the bounding volume to match the distances to the camera
        // in the tileset frame. A transform with a non-uniform scale uses its largest
        // scale, as is done in CesiumJS
        const glm::dmat4& m = tile.computedTransform;
        const double scale = std::max({
            glm::length(glm::dvec3(m[0])),
            glm::length(glm::dvec3(m[1])),
            glm::length(glm::dvec3(m[2]))
        });
        tile.geometricError = json["geometricError"].get<double>() * scale;

        if (!json.contains("boundingVolume")) {
            throw RuntimeError("A tile must have a boundingVolume", "ThreedTiles");
        }
        tile.boundingVolume =
            readBoundingVolume(json["boundingVolume"])
                .transformed(tile.computedTransform);
        tile.boundingSphere = tile.boundingVolume.boundingSphere(context.ellipsoid);

        if (json.contains("viewerRequestVolume")) {
            tile.viewerRequestVolume = readBoundingVolume(json["viewerRequestVolume"])
                .transformed(tile.computedTransform);
        }

        if (json.contains("content")) {
            const std::optional<std::string> uri = readContentUri(json["content"]);
            if (uri.has_value()) {
                tile.contentUris.push_back(resolveUri(context.baseUri, *uri));
            }
        }
        if (json.contains("contents") && json["contents"].is_array()) {
            for (const nlohmann::json& content : json["contents"]) {
                const std::optional<std::string> uri = readContentUri(content);
                if (uri.has_value()) {
                    tile.contentUris.push_back(resolveUri(context.baseUri, *uri));
                }
            }
        }
        tile.isExternalTileset =
            tile.contentUris.size() == 1 && uriExtension(tile.contentUris[0]) == "json";

        if (json.contains("children") && json["children"].is_array()) {
            tile.children.reserve(json["children"].size());
            for (const nlohmann::json& child : json["children"]) {
                tile.children.push_back(
                    parseTile(child, context, tile.computedTransform, tile.refine)
                );
            }
        }
        return tile;
    }

    nlohmann::json parseTilesetJson(std::string_view json) {
        nlohmann::json parsed;
        try {
            parsed = nlohmann::json::parse(json);
        }
        catch (const nlohmann::json::exception& e) {
            throw RuntimeError(
                std::format("Invalid tileset JSON: {}", e.what()),
                "ThreedTiles"
            );
        }
        if (!parsed.is_object()) {
            throw RuntimeError("The tileset JSON must contain an object", "ThreedTiles");
        }
        if (!parsed.contains("root") || !parsed["root"].is_object()) {
            throw RuntimeError(
                "The tileset JSON must contain a root tile",
                "ThreedTiles"
            );
        }
        return parsed;
    }
} // namespace

namespace openspace::threedtiles {

Tileset Tileset::fromJson(std::string_view json, std::string uri, Ellipsoid ellipsoid) {
    const nlohmann::json parsed = parseTilesetJson(json);

    Tileset tileset;
    tileset._uri = std::move(uri);
    tileset._ellipsoid = std::move(ellipsoid);
    if (parsed.contains("asset") && parsed["asset"].contains("version")) {
        tileset._version = parsed["asset"]["version"].get<std::string>();
    }

    try {
        const ParseContext context = {
            .baseUri = tileset._uri,
            .ellipsoid = tileset._ellipsoid,
            .upAxis = readUpAxis(parsed),
            .nextId = tileset._nextId
        };
        tileset._root = parseTile(
            parsed["root"],
            context,
            glm::dmat4(1.0),
            Tile::Refine::Replace
        );
    }
    catch (const nlohmann::json::exception& e) {
        throw RuntimeError(std::format("Invalid tile: {}", e.what()), "ThreedTiles");
    }
    return tileset;
}

Tileset Tileset::fromTerrainLayer(TerrainLayer layer, std::string uri,
                                  Ellipsoid ellipsoid)
{
    Tileset tileset;
    tileset._uri = std::move(uri);
    tileset._ellipsoid = std::move(ellipsoid);
    tileset._terrainLayer = std::move(layer);

    // The root is a container for the level 0 tiles that is always refined
    Tile& root = tileset._root;
    root.id = tileset._nextId;
    tileset._nextId++;
    root.geometricError = std::numeric_limits<double>::max();
    root.boundingVolume = BoundingVolume(BoundingVolume::Region {
        .west = -glm::pi<double>(),
        .south = -glm::half_pi<double>(),
        .east = glm::pi<double>(),
        .north = glm::half_pi<double>(),
        .minimumHeight = InitialTerrainMinimumHeight,
        .maximumHeight = InitialTerrainMaximumHeight
    });
    root.boundingSphere = root.boundingVolume.boundingSphere(tileset._ellipsoid);
    for (int x = 0; x < 2; x++) {
        const TerrainTileId id = { .level = 0, .x = x, .y = 0 };
        if (tileset._terrainLayer->isAvailable(id)) {
            root.children.push_back(tileset.makeTerrainTile(
                id,
                InitialTerrainMinimumHeight,
                InitialTerrainMaximumHeight
            ));
        }
    }
    return tileset;
}

Tile& Tileset::root() {
    return _root;
}

const Tile& Tileset::root() const {
    return _root;
}

const std::string& Tileset::uri() const {
    return _uri;
}

const std::string& Tileset::version() const {
    return _version;
}

const Ellipsoid& Tileset::ellipsoid() const {
    return _ellipsoid;
}

TerrainLayer* Tileset::terrainLayer() {
    return _terrainLayer.has_value() ? &*_terrainLayer : nullptr;
}

const TerrainLayer* Tileset::terrainLayer() const {
    return _terrainLayer.has_value() ? &*_terrainLayer : nullptr;
}

void Tileset::attachExternalTileset(Tile& tile, std::string_view json,
                                    const std::string& uri)
{
    assert_msg(tile.children.empty(), "The tile must not have any children");

    const nlohmann::json parsed = parseTilesetJson(json);
    try {
        const ParseContext context = {
            .baseUri = uri,
            .ellipsoid = _ellipsoid,
            .upAxis = readUpAxis(parsed),
            .nextId = _nextId
        };
        std::vector<Tile> children;
        children.push_back(
            parseTile(parsed["root"], context, tile.computedTransform, tile.refine)
        );
        tile.children = std::move(children);
    }
    catch (const nlohmann::json::exception& e) {
        throw RuntimeError(std::format("Invalid tile: {}", e.what()), "ThreedTiles");
    }
}

void Tileset::createTerrainChildren(Tile& tile) {
    assert_msg(_terrainLayer.has_value(), "The tileset must be a terrain tileset");
    assert_msg(tile.terrainId.has_value(), "The tile must be a terrain tile");
    assert_msg(tile.children.empty(), "The tile must not have any children");

    const TerrainTileId& parent = *tile.terrainId;
    std::array<TerrainTileId, 4> ids;
    for (int i = 0; i < 4; i++) {
        ids[i] = {
            .level = parent.level + 1,
            .x = 2 * parent.x + i % 2,
            .y = 2 * parent.y + i / 2
        };
        if (!_terrainLayer->isAvailable(ids[i])) {
            // A partially refined tile would leave holes in the terrain
            return;
        }
    }

    const BoundingVolume::Region* region = tile.boundingVolume.region();
    std::vector<Tile> children;
    children.reserve(ids.size());
    for (const TerrainTileId& id : ids) {
        children.push_back(
            makeTerrainTile(id, region->minimumHeight, region->maximumHeight)
        );
    }
    tile.children = std::move(children);
}

void Tileset::setTerrainTileHeights(Tile& tile, double minimumHeight,
                                    double maximumHeight)
{
    const BoundingVolume::Region* region = tile.boundingVolume.region();
    assert_msg(region, "Terrain tiles must have a region bounding volume");
    BoundingVolume::Region updated = *region;
    updated.minimumHeight = minimumHeight;
    updated.maximumHeight = maximumHeight;
    tile.boundingVolume = BoundingVolume(updated);
    tile.boundingSphere = tile.boundingVolume.boundingSphere(_ellipsoid);
}

Tile Tileset::makeTerrainTile(const TerrainTileId& id, double minimumHeight,
                              double maximumHeight)
{
    Tile tile;
    tile.id = _nextId;
    _nextId++;
    tile.terrainId = id;
    tile.geometricError = TerrainLayer::geometricError(id.level, _ellipsoid);
    tile.boundingVolume = BoundingVolume(
        TerrainLayer::tileRegion(id, minimumHeight, maximumHeight)
    );
    tile.boundingSphere = tile.boundingVolume.boundingSphere(_ellipsoid);
    tile.contentUris.push_back(resolveUri(_uri, _terrainLayer->tileUri(id)));
    return tile;
}

} // namespace openspace::threedtiles
