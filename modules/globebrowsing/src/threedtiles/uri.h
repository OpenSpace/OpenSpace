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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__URI___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__URI___H__

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace openspace::threedtiles {

/**
 * Returns whether the \p uri refers to a remote resource, that is, whether it starts
 * with `http://` or `https://`.
 */
bool isRemoteUri(std::string_view uri);

/**
 * Returns whether the \p uri is a `data:` URI with inline content.
 */
bool isDataUri(std::string_view uri);

/**
 * Resolves the \p reference against the \p base URI. The \p base is either a URL or a
 * local file path and refers to the document (for example a `tileset.json`) that
 * contains the \p reference. Absolute references (URLs, `data:` URIs, absolute file
 * paths) are returned unchanged, apart from percent-decoding for local files. Relative
 * references are resolved against the directory of \p base, collapsing `.` and `..`
 * segments. For remote URIs, query parameters of the \p base that are not present in
 * the \p reference are appended to the result, so that access keys that are passed to
 * the root tileset are forwarded to all of its content.
 *
 * \param base The URI of the document that contains the \p reference
 * \param reference The URI that should be resolved
 * \return The resolved URI
 */
std::string resolveUri(std::string_view base, std::string_view reference);

/**
 * Decodes the payload of a base64 `data:` URI.
 *
 * \param uri The `data:` URI that should be decoded
 * \return The decoded bytes
 * \throw RuntimeError If the \p uri is not a base64-encoded `data:` URI
 */
std::vector<uint8_t> decodeDataUri(std::string_view uri);

/**
 * Returns the media type of a `data:` URI, for example `image/png`, or an empty string
 * if the \p uri does not specify one.
 */
std::string dataUriMediaType(std::string_view uri);

/**
 * Returns the lowercase file extension of the path part of the \p uri, without the dot,
 * ignoring any query string or fragment. Returns an empty string if there is none.
 */
std::string uriExtension(std::string_view uri);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__URI___H__
