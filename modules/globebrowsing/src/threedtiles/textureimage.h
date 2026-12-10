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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TEXTUREIMAGE___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TEXTUREIMAGE___H__

#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <cstdint>
#include <span>

namespace openspace::threedtiles {

/**
 * Decodes a PNG, JPEG, or KTX2 image into RGBA with bottom-up rows. The format is
 * detected from the first bytes of the image. KTX2 images that are supercompressed
 * with Basis Universal (`KHR_texture_basisu`) are transcoded.
 *
 * \throw RuntimeError If the image cannot be decoded or has an unsupported format
 */
TextureData decodeImage(std::span<const uint8_t> bytes);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__TEXTUREIMAGE___H__
