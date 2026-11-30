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

#include <modules/globebrowsing/src/rawtiledatareader.h>

#include <modules/globebrowsing/globebrowsingmodule.h>
#include <modules/globebrowsing/src/geodeticpatch.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/texture.h>
#include <openspace/util/geodetic.h>
#include <algorithm>
#include <cfloat>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <limits>
#include <memory>
#include <string_view>
#include <system_error>
#include <utility>

#ifdef _MSC_VER
#pragma warning (push)
// CPL throws warning about missing DLL interface
#pragma warning (disable : 4251)
#endif // _MSC_VER

#include <ogr_featurestyle.h>
#include <gdal_priv.h>

#ifdef _MSC_VER
#pragma warning (pop)
#endif // _MSC_VER

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RawTileDataReader";

    enum class Side {
        Left = 0,
        Top,
        Right,
        Bottom
    };

    float interpretFloat(GLenum glType, const std::byte* src) {
        switch (glType) {
            case GL_UNSIGNED_BYTE:
                return static_cast<float>(*reinterpret_cast<const GLubyte*>(src));
            case GL_UNSIGNED_SHORT:
                return static_cast<float>(*reinterpret_cast<const GLushort*>(src));
            case GL_SHORT:
                return static_cast<float>(*reinterpret_cast<const GLshort*>(src));
            case GL_UNSIGNED_INT:
                return static_cast<float>(*reinterpret_cast<const GLuint*>(src));
            case GL_INT:
                return static_cast<float>(*reinterpret_cast<const GLint*>(src));
            case GL_HALF_FLOAT:
                return static_cast<float>(*reinterpret_cast<const GLhalf*>(src));
            case GL_FLOAT:
                return static_cast<float>(*reinterpret_cast<const GLfloat*>(src));
            case GL_DOUBLE:
                return static_cast<float>(*reinterpret_cast<const GLdouble*>(src));
            default:
                throw MissingCaseException();
        }
    }

    /**
     * Returns the value by which the GPU divides values of the provided \p glType when
     * they are sampled from a normalized texture. Floating point types are not
     * normalized, so their factor is 1.
     */
    double normalizationFactor(GLenum glType) {
        switch (glType) {
            case GL_UNSIGNED_BYTE:  return std::numeric_limits<GLubyte>::max();
            case GL_UNSIGNED_SHORT: return std::numeric_limits<GLushort>::max();
            case GL_SHORT:          return std::numeric_limits<GLshort>::max();
            case GL_UNSIGNED_INT:   return std::numeric_limits<GLuint>::max();
            case GL_INT:            return std::numeric_limits<GLint>::max();
            case GL_HALF_FLOAT:     return 1.0;
            case GL_FLOAT:          return 1.0;
            case GL_DOUBLE:         return 1.0;
            default:                throw MissingCaseException();
        }
    }

    GDALDataType toGDALDataType(GLenum glType) {
        switch (glType) {
            case GL_UNSIGNED_BYTE:  return GDT_Byte;
            case GL_UNSIGNED_SHORT: return GDT_UInt16;
            case GL_SHORT:          return GDT_Int16;
            case GL_UNSIGNED_INT:   return GDT_UInt32;
            case GL_INT:            return GDT_Int32;
            case GL_FLOAT:          return GDT_Float32;
            case GL_DOUBLE:         return GDT_Float64;
            default:
                LERRORC(
                    "GDALRawTileDataReader",
                    std::format(
                        "OpenGL data type unknown to GDAL: {}", static_cast<int>(glType)
                    )
                );
                throw MissingCaseException();
        }
    }

    constexpr bool isInside(const PixelRegion& lhs, const PixelRegion& rhs) {
        const glm::ivec2 e = lhs.start + lhs.numPixels;
        const glm::ivec2 re = rhs.start + rhs.numPixels;
        return rhs.start.x <= lhs.start.x && e.x <= re.x &&
               rhs.start.y <= lhs.start.y && e.y <= re.y;
    }

    /**
     * Returns the geo transform from raster space to projection coordinates as defined by
     * GDAL.
     */
    std::array<double, 6> geoTransform(int rasterX, int rasterY) {
        const GeodeticPatch cov(
            Geodetic2{ 0.0, 0.0 },
            Geodetic2{ glm::half_pi<double>(), glm::pi<double>() }
        );
        return {
            glm::degrees(cov.corner(Quad::NORTH_WEST).lon),
            glm::degrees(cov.size().lon) / rasterX,
            0.0,
            glm::degrees(cov.corner(Quad::NORTH_WEST).lat),
            0.0,
            glm::degrees(-cov.size().lat) / rasterY
        };
    }

    /**
     * Get the pixel corresponding to a specific position on the globe defined by the
     * Geodetic2 coordinate \p geo. If the dataset has overviews the function returns the
     * pixel at the lowest overview (highest resolution).
     *
     * \param geo The position on the globe to convert to pixel space
     * \return A pixel coordinate in the dataset
     */
    glm::ivec2 geodeticToPixel(const Geodetic2& geo,
                               const std::array<double, 6>& transform)
    {
        const std::array<double, 6>& t = transform;

        const double Y = glm::degrees(geo.lat);
        const double X = glm::degrees(geo.lon);

        const double divisor = t[2] * t[4] - t[1] * t[5];
        assert_msg(divisor != 0.0, "Division by zero");

        const double P = (t[0] * t[5] - t[2] * t[3] + t[2] * Y - t[5] * X) / divisor;
        const double L = (-t[0] * t[4] + t[1] * t[3] - t[1] * Y + t[4] * X) / divisor;
        // ref: https://www.wolframalpha.com/input/?i=X+%3D+a0+%2B+a1P+%2B+a2L,
        //      +Y+%3D+b0+%2B+b1P+%2B+b2L,+solve+for+P+and+L

        [[maybe_unused]] const double Xp = t[0] + P * t[1] + L * t[2];
        [[maybe_unused]] const double Yp = t[3] + P * t[4] + L * t[5];
        assert_msg(std::abs(X - Xp) < 1e-10, "inverse should yield X as before");
        assert_msg(std::abs(Y - Yp) < 1e-10, "inverse should yield Y as before");

        return glm::ivec2(glm::round(P), glm::round(L));
    }

    /**
     * Get a pixel region corresponding to the given GeodeticPatch. If the dataset has
     * overviews the function returns the pixel region at the lowest overview (highest
     * resolution).
     *
     * \param \p geodeticPatch is a patch covering an area in geodetic coordinates
     * \return A PixelRegion covering the given geodetic patch at highest resolution
     */
    PixelRegion highestResPixelRegion(const GeodeticPatch& geodeticPatch,
                                      const std::array<double, 6>& transform)
    {
        const Geodetic2 nwCorner = geodeticPatch.corner(Quad::NORTH_WEST);
        const Geodetic2 swCorner = geodeticPatch.corner(Quad::SOUTH_EAST);
        const glm::ivec2 pixelStart = geodeticToPixel(nwCorner, transform);
        const glm::ivec2 pixelEnd = geodeticToPixel(swCorner, transform);
        PixelRegion region;
        region.start = pixelStart;
        region.numPixels = pixelEnd - pixelStart;
        return region;
    }

    /**
     * Returns the read description for reading the \p region, which is given at full
     * resolution, of the \p band into a buffer of \p bufferSize pixels. The data is read
     * from the most downsampled overview whose downsampling factor is less than 1.2 times
     * the factor between the \p region and the \p bufferSize, or from the full resolution
     * if no overview qualifies. This is the rule that GDAL applied itself before version
     * 3.10, which started to also accept overviews that are slightly more downsampled.
     * Selecting the overview here makes the resolution of the tiles independent of the
     * GDAL version.
     *
     * \param band The full resolution band whose overviews are considered
     * \param region The region to read, in full resolution pixel coordinates
     * \param bufferSize The number of pixels into which the \p region is read
     * \return The description of the region to read from the selected overview
     */
    IODescription::ReadData overviewReadData(GDALRasterBand& band,
                                             const PixelRegion& region,
                                             const glm::ivec2& bufferSize)
    {
        const glm::ivec2 fullSize = glm::ivec2(band.GetXSize(), band.GetYSize());

        // Like GDAL, the requested factor is based on the least reduced axis
        const glm::dvec2 requested =
            glm::dvec2(region.numPixels) / glm::dvec2(bufferSize);
        const double requestedFactor = std::min(requested.x, requested.y);

        // The full resolution has a factor of 1, so an overview is only selected if it is
        // more downsampled than that
        int overview = -1;
        double factor = 1.0;
        for (int i = 0; i < band.GetOverviewCount(); i++) {
            GDALRasterBand* ovr = band.GetOverview(i);
            if (!ovr) {
                continue;
            }

            // The size of an overview is rounded, so its factor is computed from the
            // actual size instead of assuming a power of two
            const double f = std::min(
                fullSize.x / static_cast<double>(ovr->GetXSize()),
                fullSize.y / static_cast<double>(ovr->GetYSize())
            );
            if (f < requestedFactor * 1.2 && f > factor) {
                overview = i;
                factor = f;
            }
        }

        if (overview == -1) {
            return {
                .overview = -1,
                .region = region,
                .exactStart = glm::dvec2(region.start),
                .exactNumPixels = glm::dvec2(region.numPixels),
                .fullRegion = { .start = glm::ivec2(0), .numPixels = fullSize }
            };
        }

        GDALRasterBand* ovr = band.GetOverview(overview);
        const glm::ivec2 ovrSize = glm::ivec2(ovr->GetXSize(), ovr->GetYSize());
        const glm::dvec2 scale = glm::dvec2(fullSize) / glm::dvec2(ovrSize);
        const glm::dvec2 exactStart = glm::dvec2(region.start) / scale;
        const glm::dvec2 exactNumPixels = glm::dvec2(region.numPixels) / scale;

        // The integer region is rounded and clamped the same way GDAL does it when it
        // selects an overview itself
        const glm::ivec2 start = glm::min(glm::ivec2(exactStart + 0.5), ovrSize - 1);
        glm::ivec2 numPixels = glm::max(glm::ivec2(exactNumPixels + 0.5), glm::ivec2(1));
        numPixels = glm::min(numPixels, ovrSize - start);

        return {
            .overview = overview,
            .region = { .start = start, .numPixels = numPixels },
            .exactStart = exactStart,
            .exactNumPixels = exactNumPixels,
            .fullRegion = { .start = glm::ivec2(0), .numPixels = ovrSize }
        };
    }

    RawTile::ReadError postProcessErrorCheck(const RawTile& rawTile,
                                             [[maybe_unused]] size_t nRasters,
                                             float noDataValue)
    {
        assert_msg(
            nRasters == rawTile.tileMetaData.nValues,
            "Wrong numbers of max values"
        );

        const bool hasMissingData = std::any_of(
            rawTile.tileMetaData.maxValues.begin(),
            rawTile.tileMetaData.maxValues.begin() + rawTile.tileMetaData.nValues,
            [noDataValue](float v) { return v == noDataValue; }
        );

        const bool onHighLevel = rawTile.tileIndex.level > 6;
        if (hasMissingData && onHighLevel) {
            return RawTile::ReadError::Fatal;
        }
        else {
            return RawTile::ReadError::None;
        }
    }

    /**
     * Returns the tile texture description that should be used for the \p dataset if the
     * tiles were requested with the description \p requested. The returned description
     * stores the same values as the requested one, but avoids allocating memory for
     * channels and bits that the dataset can not fill.
     */
    TileTextureInitData adaptToDataset(const TileTextureInitData& requested,
                                       GDALDataset& dataset,
                                       RawTileDataReader::PerformPreprocessing preprocess)
    {
        using Format = opengl::Texture::Format;

        Format format = requested.textureFormat;
        GLenum type = requested.glType;

        const bool isColor =
            format == Format::RGB || format == Format::BGR ||
            format == Format::RGBA || format == Format::BGRA;
        if (isColor && type == GL_UNSIGNED_BYTE) {
            // Grayscale and grayscale + alpha datasets are stored in one and two
            // channels. The swizzle mask of the tile texture expands them to RGBA when
            // the texture is sampled
            const int nRasters = dataset.GetRasterCount();
            if (nRasters == 1) {
                format = Format::Red;
            }
            else if (nRasters == 2) {
                format = Format::RG;
            }
        }

        if (format == Format::Red && type == GL_FLOAT && preprocess) {
            // 16 bit integer datasets are read as 16 bit values instead of converting
            // them to floating point values. Tiles that contain missing values are
            // converted to floating point tiles after reading in `toFloatTile`, as only
            // those can store the sentinel value for missing values. Finding the missing
            // values requires the preprocessing step
            const GDALDataType dataType = dataset.GetRasterBand(1)->GetRasterDataType();
            if (dataType == GDT_Int16) {
                type = GL_SHORT;
            }
            else if (dataType == GDT_UInt16) {
                type = GL_UNSIGNED_SHORT;
            }
        }

        return TileTextureInitData(
            requested.dimensions.x,
            requested.dimensions.y,
            type,
            format,
            TileTextureInitData::ShouldAllocateDataOnCPU(
                requested.shouldAllocateDataOnCPU
            )
        );
    }
} // namespace

namespace openspace {

RawTileDataReader::RawTileDataReader(std::string filePath, TileTextureInitData initData,
                                     TileCacheProperties cacheProperties,
                                     PerformPreprocessing preprocess)
    : _datasetFilePath(std::move(filePath))
    , _initData(std::move(initData))
    , _cacheProperties(std::move(cacheProperties))
    , _preprocess(preprocess)
{
    ZoneScoped;

    initialize();
}

RawTileDataReader::~RawTileDataReader() {
    const std::unique_lock lock(_datasetLock);
    if (_dataset) {
        GDALClose(_dataset);
        _dataset = nullptr;
    }
}

std::optional<std::string> RawTileDataReader::mrfCache() {
    // We don't support these formats as they will typically lack crucial information such
    // as GeoTags. It also makes little sense to cache them as they are already local
    // files. If it is crucial to cache a dataset of this type, convert it to GeoTIFF
    constexpr std::array<std::string_view, 11> Unsupported = {
        "jpeg", "jpg",
        "png",
        "bmp",
        "psd",
        "tga",
        "gif",
        "hdr",
        "pic",
        "ppm", "pgm"
    };

    for (std::string_view fmt : Unsupported) {
        if (_datasetFilePath.ends_with(fmt)) {
            return std::nullopt;
        }
    }

    const GlobeBrowsingModule& mod = *global::moduleEngine->module<GlobeBrowsingModule>();

    const std::string datasetIdentifier =
        std::to_string(std::hash<std::string>{}(_datasetFilePath));
    const std::string path = std::format("{}/{}/{}/",
        mod.mrfCacheLocation(), _cacheProperties.path, datasetIdentifier);
    const std::filesystem::path root = absPath(path);
    const std::string mrf = std::format("{}{}.mrf", root, datasetIdentifier);

    if (!std::filesystem::exists(mrf)) {
        std::error_code ec;
        if (!std::filesystem::create_directories(root, ec)) {
            // Already existing directories causes a 'failure' but no error
            if (ec) {
                LWARNING(std::format(
                    "Failed to create directories for cache at: '{}'. "
                    "Error Code: '{}', message: {}",
                    root, std::to_string(ec.value()), ec.message()
                ));
                return std::nullopt;
            }
        }

        GDALDriver* driver = GetGDALDriverManager()->GetDriverByName("MRF");
        if (driver != nullptr) {
            GDALDataset* src = static_cast<GDALDataset*>(
                GDALOpen(_datasetFilePath.c_str(), GA_ReadOnly)
            );
            if (!src) {
                LWARNING(std::format(
                    "Failed to load dataset '{}'. GDAL error: {}",
                    _datasetFilePath, CPLGetLastErrorMsg()
                ));
                return std::nullopt;
            }

            defer { GDALClose(src); };

            char** createOpts = nullptr;
            createOpts = CSLSetNameValue(
                createOpts,
                "CACHEDSOURCE",
                _datasetFilePath.c_str()
            );
            createOpts = CSLSetNameValue(createOpts, "NOCOPY", "true");
            createOpts = CSLSetNameValue(createOpts, "uniform_scale", "2");
            createOpts = CSLSetNameValue(
                createOpts,
                "compress",
                _cacheProperties.compression.c_str()
            );
            createOpts = CSLSetNameValue(
                createOpts,
                "quality",
                std::to_string(_cacheProperties.quality).c_str()
            );
            createOpts = CSLSetNameValue(
                createOpts,
                "blocksize",
                std::to_string(_cacheProperties.blockSize).c_str()
            );

            GDALDataset* dst = static_cast<GDALDataset*>(
                driver->CreateCopy(mrf.c_str(), src, false, createOpts, nullptr, nullptr)
            );
            if (!dst) {
                LWARNING(std::format(
                    "Failed to create MRF Caching dataset dataset '{}'. GDAL error: {}",
                    mrf, CPLGetLastErrorMsg()
                ));
                return std::nullopt;
            }
            GDALClose(dst);

            return mrf;
        }
        else {
            LWARNING("Failed to create MRF driver");
            return std::nullopt;
        }
    }
    else {
        return mrf;
    }
}

void RawTileDataReader::initialize() {
    ZoneScoped;

    if (_datasetFilePath.empty()) {
        throw RuntimeError("File path must not be empty");
    }
    std::string content = _datasetFilePath;

    if (_cacheProperties.enabled) {
        ZoneScopedN("MRF Caching");

        std::optional<std::string> cache = mrfCache();
        if (cache.has_value()) {
            content = cache.value();
        }
    }

    {
        ZoneScopedN("GDALOpen");
        _dataset = static_cast<GDALDataset*>(GDALOpen(content.c_str(), GA_ReadOnly));
        if (!_dataset) {
            throw RuntimeError(std::format(
                "Failed to load dataset '{}'. GDAL error: {}",
                _datasetFilePath, CPLGetLastErrorMsg()
            ));
        }
    }

    // Assume all raster bands have the same data type
    _rasterCount = _dataset->GetRasterCount();
    _initData = adaptToDataset(_initData, *_dataset, _preprocess);

    // Integer textures are sampled as normalized values, so the depth transform has to
    // scale them back by the largest value of the respective type
    _depthTransform.scale = static_cast<float>(
        _dataset->GetRasterBand(1)->GetScale() * normalizationFactor(_initData.glType)
    );
    _depthTransform.offset = static_cast<float>(
        _dataset->GetRasterBand(1)->GetOffset()
    );
    _rasterXSize = _dataset->GetRasterXSize();
    _rasterYSize = _dataset->GetRasterYSize();
    _noDataValue = static_cast<float>(_dataset->GetRasterBand(1)->GetNoDataValue());
    _dataType = toGDALDataType(_initData.glType);

    const CPLErr error = _dataset->GetGeoTransform(_padfTransform.data());
    if (error == CE_Failure) {
        _padfTransform = geoTransform(_rasterXSize, _rasterYSize);
    }



    const int nOverviews = _dataset->GetRasterBand(1)->GetOverviewCount();
    if (nOverviews > 0) {
        _maxChunkLevel = nOverviews;
    }
    else {
        const int sizeLevel0 = _dataset->GetRasterBand(1)->GetXSize();
        const double diff = std::log2(sizeLevel0) - std::log2(_initData.dimensions.x);
        const double intdiff = diff >= 0 ? ceil(diff) : floor(diff);
        _maxChunkLevel = intdiff;
    }
}

void RawTileDataReader::reset() {
    const std::unique_lock lock(_datasetLock);
    _maxChunkLevel = -1;
    if (_dataset) {
        GDALClose(_dataset);
        _dataset = nullptr;
    }
    initialize();
}

RawTile::ReadError RawTileDataReader::rasterRead(int rasterBand, const IODescription& io,
                                                 char* dataDestination) const
{
    assert_msg(isInside(io.read.region, io.read.fullRegion), "write region of bounds");
    assert_msg(
        io.write.region.start.x >= 0 && io.write.region.start.y >= 0,
        "Invalid write region"
    );

    const glm::ivec2 end = io.write.region.start + io.write.region.numPixels;
    [[maybe_unused]] const size_t largestIndex =
        (end.y - 1) * io.write.bytesPerLine + (end.x - 1) * _initData.bytesPerPixel;
    assert_msg(largestIndex <= io.write.totalNumBytes, "Invalid write region");

    char* dataDest = dataDestination;

    // GDAL reads pixels top to bottom, but we want our pixels bottom to top. Therefore,
    // we increment the destination pointer to the last line on in the buffer, and the we
    // specify in the rasterIO call that we want negative line spacing. Doing this
    // compensates the flipped Y axis
    dataDest += (io.write.totalNumBytes - io.write.bytesPerLine);

    // Handle requested write region. Note -= since flipped y axis
    dataDest -= io.write.region.start.y * io.write.bytesPerLine;
    dataDest += io.write.region.start.x * _initData.bytesPerPixel;

    GDALRasterBand* gdalRasterBand = _dataset->GetRasterBand(rasterBand);
    if (io.read.overview != -1) {
        gdalRasterBand = gdalRasterBand->GetOverview(io.read.overview);
        assert_msg(gdalRasterBand, "Overview does not exist for all raster bands");
    }

    // The exact region lets GDAL sample the overview with subpixel precision instead of
    // using the integer region, which is off by up to half a pixel of the overview
    GDALRasterIOExtraArg extraArg;
    INIT_RASTERIO_EXTRA_ARG(extraArg);
    extraArg.bFloatingPointWindowValidity = TRUE;
    extraArg.dfXOff = io.read.exactStart.x;
    extraArg.dfYOff = io.read.exactStart.y;
    extraArg.dfXSize = io.read.exactNumPixels.x;
    extraArg.dfYSize = io.read.exactNumPixels.y;

    CPLErr readError = CE_Failure;
    readError = gdalRasterBand->RasterIO(
        GF_Read,
        io.read.region.start.x,         // Begin read x
        io.read.region.start.y,         // Begin read y
        io.read.region.numPixels.x,     // Width to read x
        io.read.region.numPixels.y,     // Width to read y
        dataDest,                       // Where to put data
        io.write.region.numPixels.x,    // Width to write x in destination
        io.write.region.numPixels.y,    // Width to write y in destination
        _dataType,                      // Type
        static_cast<int>(_initData.bytesPerPixel), // Pixel spacing
        -static_cast<int>(io.write.bytesPerLine),    // Line spacing
        &extraArg
    );

    // Convert error to RawTile::ReadError
    switch (readError) {
        case CE_None:    return RawTile::ReadError::None;
        case CE_Debug:   return RawTile::ReadError::Debug;
        case CE_Warning: return RawTile::ReadError::Warning;
        case CE_Failure: return RawTile::ReadError::Failure;
        case CE_Fatal:   return RawTile::ReadError::Fatal;
        default:         return RawTile::ReadError::Failure;
    }
}

RawTile RawTileDataReader::readTileData(TileIndex tileIndex) const {
    const size_t numBytes = _initData.totalNumBytes;

    RawTile rawTile;
    rawTile.imageData = std::unique_ptr<std::byte[]>(new std::byte[numBytes]);
    memset(rawTile.imageData.get(), 0xFF, numBytes);

    IODescription io = ioDescription(tileIndex);
    RawTile::ReadError worstError = RawTile::ReadError::None;
    readImageData(io, worstError, reinterpret_cast<char*>(rawTile.imageData.get()));

    rawTile.error = worstError;
    rawTile.tileIndex = std::move(tileIndex);
    rawTile.textureInitData = _initData;

    if (_preprocess) {
        rawTile.tileMetaData = tileMetaData(rawTile, io.write.region);
        rawTile.error = std::max(
            rawTile.error,
            postProcessErrorCheck(rawTile, _initData.nRasters, noDataValueAsFloat())
        );

        const TileMetaData& meta = rawTile.tileMetaData;
        const bool hasMissingData = std::any_of(
            meta.hasMissingData.begin(),
            meta.hasMissingData.begin() + meta.nValues,
            [](bool b) { return b; }
        );
        const bool isValid = rawTile.error == RawTile::ReadError::None;
        if (isValid && _initData.glType != GL_FLOAT && hasMissingData) {
            toFloatTile(rawTile, noDataValueAsFloat());
        }
    }

    return rawTile;
}

void RawTileDataReader::readImageData(IODescription& io, RawTile::ReadError& worstError,
                                      char* imageDataDest) const
{
    // Only read the minimum number of rasters
    const int nReadRasters = std::min(_rasterCount, static_cast<int>(_initData.nRasters));

    switch (_initData.textureFormat) {
        case opengl::Texture::Format::Red: {
            char* dest = imageDataDest;
            const RawTile::ReadError err = rasterRead(1, io, dest);
            worstError = std::max(worstError, err);
            break;
        }
        case opengl::Texture::Format::RG: {
            // Grayscale + alpha. The swizzle mask of the texture expands the first
            // channel into RGB when the texture is sampled
            for (int i = 0; i < nReadRasters; i++) {
                char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                const RawTile::ReadError err = rasterRead(i + 1, io, dest);
                worstError = std::max(worstError, err);
            }
            break;
        }
        case opengl::Texture::Format::RGB:
        case opengl::Texture::Format::RGBA: {
            if (nReadRasters == 1) { // Grayscale
                for (int i = 0; i < 3; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(1, io, dest);
                    worstError = std::max(worstError, err);
                }
            }
            else if (nReadRasters == 2) { // Grayscale + alpha
                for (int i = 0; i < 3; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(1, io, dest);
                    worstError = std::max(worstError, err);
                }
                // Last read is the alpha channel
                char* dest = imageDataDest + (3 * _initData.bytesPerDatum);
                const RawTile::ReadError err = rasterRead(2, io, dest);
                worstError = std::max(worstError, err);
            }
            else {
                // Three or more rasters
                for (int i = 0; i < nReadRasters; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(i + 1, io, dest);
                    worstError = std::max(worstError, err);
                }
            }
            break;
        }
        case opengl::Texture::Format::BGR:
        case opengl::Texture::Format::BGRA: {
            if (nReadRasters == 1) { // Grayscale
                for (int i = 0; i < 3; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(1, io, dest);
                    worstError = std::max(worstError, err);
                }
            }
            else if (nReadRasters == 2) {
                // Grayscale + alpha
                for (int i = 0; i < 3; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(1, io, dest);
                    worstError = std::max(worstError, err);
                }
                // Last read is the alpha channel
                char* dest = imageDataDest + (3 * _initData.bytesPerDatum);
                const RawTile::ReadError err = rasterRead(2, io, dest);
                worstError = std::max(worstError, err);
            }
            else {
                // Three or more rasters
                for (int i = 0; i < 3 && i < nReadRasters; i++) {
                    // The final destination pointer is offsetted by one datum byte size
                    // for every raster (or data channel, i.e. R in RGB)
                    char* dest = imageDataDest + (i * _initData.bytesPerDatum);
                    const RawTile::ReadError err = rasterRead(3 - i, io, dest);
                    worstError = std::max(worstError, err);
                }
            }
            if (nReadRasters > 3) {
                // Alpha channel exists
                // Last read is the alpha channel
                char* dest = imageDataDest + (3 * _initData.bytesPerDatum);
                const RawTile::ReadError err = rasterRead(4, io, dest);
                worstError = std::max(worstError, err);
            }
            break;
        }
        default: {
            assert_msg(false, "Texture format not supported for tiles");
            break;
        }
    }
}

IODescription RawTileDataReader::ioDescription(const TileIndex& tileIndex) const {
    IODescription io = {
        .read = overviewReadData(
            *_dataset->GetRasterBand(1),
            highestResPixelRegion(GeodeticPatch(tileIndex), _padfTransform),
            glm::ivec2(_initData.dimensions)
        ),
        .write = {
            // Write region starts in origin
            .region = {
                .start = glm::ivec2(0),
                .numPixels = _initData.dimensions
            },
            .bytesPerLine = _initData.bytesPerLine,
            .totalNumBytes = _initData.totalNumBytes
        }
    };

    assert_msg(
        io.write.region.numPixels.x == io.write.region.numPixels.y,
        "Write region must be square"
    );
    assert_msg(
        io.write.region.numPixels.x == _initData.dimensions.x,
        "Write region must match tile it writes to"
    );

    return io;
}

const TileDepthTransform& RawTileDataReader::depthTransform() const {
    return _depthTransform;
}

glm::ivec2 RawTileDataReader::fullPixelSize() const {
    return geodeticToPixel(Geodetic2{ .lat = 90.0, .lon = 180.0 }, _padfTransform);
}

TileMetaData RawTileDataReader::tileMetaData(RawTile& rawTile,
                                             const PixelRegion& region) const
{
    const size_t bytesPerLine = _initData.bytesPerPixel * region.numPixels.x;

    TileMetaData ppData;
    assert_msg(_initData.nRasters <= 4, "Unexpected number of rasters");
    ppData.nValues = static_cast<uint8_t>(_initData.nRasters);

    std::fill(ppData.maxValues.begin(), ppData.maxValues.end(), -FLT_MAX);
    std::fill(ppData.minValues.begin(), ppData.minValues.end(), FLT_MAX);
    std::fill(ppData.hasMissingData.begin(), ppData.hasMissingData.end(), false);

    bool allIsMissing = true;
    for (int y = 0; y < region.numPixels.y; y++) {
        const size_t yi =
            (static_cast<unsigned long long>(region.numPixels.y) - 1 - y) * bytesPerLine;
        size_t i = 0;
        for (int x = 0; x < region.numPixels.x; x++) {
            for (size_t raster = 0; raster < _initData.nRasters; raster++) {
                const float noDataValue = noDataValueAsFloat();
                const float val = interpretFloat(
                    _initData.glType,
                    &(rawTile.imageData.get()[yi + i])
                );
                if (val != noDataValue && val == val) {
                    ppData.maxValues[raster] = std::max(
                        val,
                        ppData.maxValues[raster]
                    );
                    ppData.minValues[raster] = std::min(
                        val,
                        ppData.minValues[raster]
                    );
                    allIsMissing = false;
                }
                else {
                    ppData.hasMissingData[raster] = true;
                    // Only floating point tiles can hold the sentinel value. Integer
                    // tiles with missing values are converted in `toFloatTile` instead
                    if (_initData.glType == GL_FLOAT) {
                        float& floatToRewrite = reinterpret_cast<float&>(
                            rawTile.imageData[yi + i]
                        );
                        floatToRewrite = -std::numeric_limits<float>::max();
                    }
                }
                i += _initData.bytesPerDatum;
            }
        }
    }

    if (allIsMissing) {
        rawTile.error = RawTile::ReadError::Failure;
    }

    return ppData;
}

int RawTileDataReader::maxChunkLevel() const {
    return _maxChunkLevel;
}

float RawTileDataReader::noDataValueAsFloat() const {
    return _noDataValue;
}

} // namespace openspace
