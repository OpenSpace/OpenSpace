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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESET___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESET___H__

#include <modules/globebrowsing/src/threedtiles/terrainlayer.h>
#include <modules/globebrowsing/src/threedtiles/tile.h>
#include <openspace/util/ellipsoid.h>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>

namespace openspace::threedtiles {

/**
 * A 3D Tiles tileset: the tree of tiles together with the reference ellipsoid that is
 * used for geodetic bounding volumes. A tileset is either created from a `tileset.json`
 * or from the `layer.json` of a quantized-mesh terrain layer, in which case the
 * quadtree of terrain tiles is created on demand.
 */
class Tileset {
public:
    /**
     * Parses a `tileset.json` document and builds the tile tree.
     *
     * \param json The contents of the `tileset.json` file
     * \param uri The URI of the `tileset.json` file, used to resolve relative URIs
     * \param ellipsoid The reference ellipsoid of the tileset
     * \return The parsed tileset
     * \throw RuntimeError If the document is not a valid tileset
     */
    static Tileset fromJson(std::string_view json, std::string uri, Ellipsoid ellipsoid);

    /**
     * Creates a tileset for the provided quantized-mesh terrain \p layer. The root tile
     * has the available level 0 tiles as children; deeper levels are created through
     * #createTerrainChildren.
     *
     * \param layer The terrain layer
     * \param uri The URI of the `layer.json` file, used to resolve the tile URIs
     * \param ellipsoid The reference ellipsoid of the terrain
     */
    static Tileset fromTerrainLayer(TerrainLayer layer, std::string uri,
        Ellipsoid ellipsoid);

    Tile& root();
    const Tile& root() const;

    /// The URI of the `tileset.json` or `layer.json` this tileset was created from
    const std::string& uri() const;

    /// The 3D Tiles version of the tileset, for example "1.0"
    const std::string& version() const;

    const Ellipsoid& ellipsoid() const;

    /// Returns the terrain layer if this is a terrain tileset, or `nullptr` otherwise
    TerrainLayer* terrainLayer();
    const TerrainLayer* terrainLayer() const;

    /**
     * Parses an external tileset that is the content of \p tile and attaches its root
     * tile as the only child of \p tile.
     *
     * \param tile The tile whose content is the external tileset
     * \param json The contents of the external `tileset.json`
     * \param uri The URI of the external tileset, used to resolve relative URIs
     * \throw RuntimeError If the document is not a valid tileset
     * \pre \p tile must not have any children
     */
    void attachExternalTileset(Tile& tile, std::string_view json, const std::string& uri);

    /**
     * Creates the four children of the terrain \p tile if all of them are available in
     * the terrain layer. If only some of them are available, the tile remains a leaf.
     *
     * \pre This tileset must be a terrain tileset
     * \pre \p tile must be a terrain tile without children
     */
    void createTerrainChildren(Tile& tile);

    /**
     * Updates the height range of the region bounding volume of the terrain \p tile,
     * for example from the header of its loaded content.
     */
    void setTerrainTileHeights(Tile& tile, double minimumHeight, double maximumHeight);

private:
    Tileset() = default;

    Tile makeTerrainTile(const TerrainTileId& id, double minimumHeight,
        double maximumHeight);

    Tile _root;
    std::string _uri;
    std::string _version = "1.0";
    Ellipsoid _ellipsoid;
    std::optional<TerrainLayer> _terrainLayer;
    uint64_t _nextId = 1;
};

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TILESET___H__
