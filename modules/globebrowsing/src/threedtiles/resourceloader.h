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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__RESOURCELOADER___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__RESOURCELOADER___H__

#include <cstdint>
#include <span>
#include <string>
#include <vector>

namespace openspace::threedtiles {

/**
 * Loads the resource at the \p uri, which is either a local file path, a `file://` URI,
 * or an `http://` or `https://` URL. Data that is compressed with gzip, as is common for
 * quantized-mesh terrain tiles, is decompressed.
 *
 * \param uri The location of the resource
 * \param headers Additional header fields that are sent with HTTP requests
 * \return The contents of the resource
 * \throw RuntimeError If the resource cannot be loaded
 */
std::vector<uint8_t> fetchResource(const std::string& uri,
    const std::vector<std::string>& headers);

/**
 * Decompresses the \p data if it starts with the gzip magic number, or returns it
 * unchanged otherwise.
 *
 * \throw RuntimeError If the data is not valid gzip data
 */
std::vector<uint8_t> decompressGzip(std::vector<uint8_t> data);

/// The location of a Cesium ion asset
struct IonEndpoint {
    /// The type of the asset, for example `3DTILES` or `TERRAIN`
    std::string type;
    /// The URL of the asset's `tileset.json` or `layer.json`
    std::string url;
    /// The token that has to be sent as a bearer token with all requests for the asset
    std::string accessToken;
};

/**
 * Requests the endpoint of the Cesium ion asset with the \p assetId. This performs a
 * blocking HTTP request.
 *
 * \param assetId The identifier of the asset
 * \param accessToken A Cesium ion access token with access to the asset
 * \param server The URL of the Cesium ion API server
 * \return The location of the asset
 * \throw RuntimeError If the request fails or the asset has an unsupported type
 */
IonEndpoint requestIonEndpoint(int assetId, const std::string& accessToken,
    const std::string& server);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__RESOURCELOADER___H__
