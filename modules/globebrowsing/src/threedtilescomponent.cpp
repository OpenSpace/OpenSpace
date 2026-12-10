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

#include <modules/globebrowsing/src/threedtilescomponent.h>

#include <modules/globebrowsing/src/prioritizingconcurrentjobmanager.h>
#include <modules/globebrowsing/src/threedtiles/gputilecontent.h>
#include <modules/globebrowsing/src/threedtiles/resourceloader.h>
#include <modules/globebrowsing/src/threedtiles/tilecontent.h>
#include <modules/globebrowsing/src/threedtiles/tileset.h>
#include <modules/globebrowsing/src/threedtiles/uri.h>
#include <openspace/camera/camera.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/json.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/geodetic.h>
#include <openspace/util/job.h>
#include <openspace/util/updatestructures.h>
#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <format>
#include <limits>
#include <utility>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;

    constexpr std::string_view _loggerCat = "ThreedTilesComponent";

    // The number of threads that load tile content in the background
    constexpr size_t NumberOfWorkers = 4;
    // The maximum number of tiles that are waiting to be loaded at any point
    constexpr size_t MaximumQueueSize = 48;
    // The amount of content that is uploaded to the GPU per frame, in bytes. At least one
    // tile is uploaded per frame regardless of its size
    constexpr size_t UploadBudget = 64 * 1024 * 1024;
    constexpr int ShadowMapResolution = 4096;

    // The Accept header that requests the quantized-mesh extensions that we can decode
    constexpr std::string_view QuantizedMeshAccept =
        "Accept: application/vnd.quantized-mesh;extensions=octvertexnormals-metadata,"
        "application/octet-stream;q=0.9,*/*;q=0.01";

    constexpr BoolPropertyInfo EnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Determines whether the 3D Tiles content is rendered.",
        .visibility = Visibility::User,
        .defaults = { .value = true }
    };

    constexpr StringPropertyInfo TilesetPathInfo = {
        .identifier = "TilesetPath",
        .name = "Tileset path",
        .description = "The path or URL of the `tileset.json` file of a 3D Tiles "
            "tileset, or of the `layer.json` file of a quantized-mesh terrain layer. "
            "URLs may contain query parameters, such as API keys, which are forwarded "
            "to all requests for the tileset. This value is ignored if an ion asset is "
            "specified.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr IntPropertyInfo IonAssetIdInfo = {
        .identifier = "IonAssetId",
        .name = "Cesium ion asset",
        .description = "The identifier of a Cesium ion asset that is rendered. If this "
            "value is 0, the tileset path is used instead. Using ion assets requires an "
            "access token.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0,
            .minMax = { 0, std::numeric_limits<int>::max() }
        }
    };

    constexpr FloatPropertyInfo MaximumScreenSpaceErrorInfo = {
        .identifier = "MaximumScreenSpaceError",
        .name = "Maximum screen-space error",
        .description = "The maximum screen-space error, in pixels, that is accepted "
            "before a tile is refined into its more detailed children. Smaller values "
            "result in higher quality, but more tiles have to be loaded and rendered.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 16.f,
            .minMax = { 1.f, 128.f }
        }
    };

    constexpr IntPropertyInfo MemoryBudgetInfo = {
        .identifier = "MemoryBudget",
        .name = "Memory budget (MB)",
        .description = "The amount of GPU memory, in megabytes, that is used for tile "
            "content. If more memory is used, content that was not needed recently is "
            "unloaded. The content that is needed for the current view is never "
            "unloaded, so the budget can be exceeded temporarily.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 512,
            .minMax = { 32, 16384 }
        }
    };

    constexpr BoolPropertyInfo FrustumCullingInfo = {
        .identifier = "FrustumCulling",
        .name = "Frustum culling",
        .description = "If enabled, tiles that are outside of the view frustum are "
            "neither loaded nor rendered.",
        .visibility = Visibility::Developer,
        .defaults = { .value = true }
    };

    constexpr BoolPropertyInfo HorizonCullingInfo = {
        .identifier = "HorizonCulling",
        .name = "Horizon culling",
        .description = "If enabled, tiles that are hidden behind the horizon of the "
            "globe are neither loaded nor rendered.",
        .visibility = Visibility::Developer,
        .defaults = { .value = true }
    };

    constexpr BoolPropertyInfo PerformShadingInfo = {
        .identifier = "PerformShading",
        .name = "Perform shading",
        .description = "If enabled, the tiles are lit by the light source of the globe. "
            "Materials that are marked as unlit are never shaded.",
        .visibility = Visibility::User,
        .defaults = { .value = true }
    };

    constexpr FloatPropertyInfo AmbientIntensityInfo = {
        .identifier = "AmbientIntensity",
        .name = "Ambient intensity",
        .description = "The brightness of the parts of the tiles that face away from the "
            "light source.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.2f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr BoolPropertyInfo CastShadowsInfo = {
        .identifier = "CastShadows",
        .name = "Cast shadows",
        .description = "If enabled, the tiles cast shadows onto themselves and onto the "
            "globe. Only tiles closer to the camera than the shadow distance cast "
            "shadows.",
        .visibility = Visibility::User,
        .defaults = { .value = false }
    };

    constexpr FloatPropertyInfo ShadowDistanceInfo = {
        .identifier = "ShadowDistance",
        .name = "Shadow distance",
        .description = "The distance from the camera, in meters, up to which tiles cast "
            "shadows. Smaller values result in sharper shadows.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 5000.f,
            .minMax = { 10.f, 1e6f },
            .exponent = 3.f
        }
    };

    constexpr FloatPropertyInfo HeightOffsetInfo = {
        .identifier = "HeightOffset",
        .name = "Height offset",
        .description = "An offset, in meters, by which the whole tileset is moved along "
            "the surface normal at the center of the tileset.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.f,
            .minMax = { -10000.f, 10000.f }
        }
    };

    constexpr BoolPropertyInfo UseHeightmapInfo = {
        .identifier = "UseHeightmap",
        .name = "Use heightmap",
        .description = "If enabled, the tileset is moved along the surface normal at its "
            "center by the height of the globe's height layers at that location. This "
            "is useful for content that is placed on the surface of the ellipsoid but "
            "should be placed on top of the globe's terrain instead.",
        .visibility = Visibility::User,
        .defaults = { .value = false }
    };

    constexpr FloatPropertyInfo PointSizeInfo = {
        .identifier = "PointSize",
        .name = "Point size",
        .description = "The size, in pixels, at which point clouds are rendered.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 2.f,
            .minMax = { 1.f, 64.f }
        }
    };

    constexpr IntPropertyInfo NumberRenderedTilesInfo = {
        .identifier = "NumberRenderedTiles",
        .name = "Rendered tiles",
        .description = "The number of tiles that were rendered in the last frame.",
        .visibility = Visibility::Developer,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr IntPropertyInfo NumberLoadedTilesInfo = {
        .identifier = "NumberLoadedTiles",
        .name = "Loaded tiles",
        .description = "The number of tiles whose content is currently loaded.",
        .visibility = Visibility::Developer,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr IntPropertyInfo NumberLoadingTilesInfo = {
        .identifier = "NumberLoadingTiles",
        .name = "Loading tiles",
        .description = "The number of tiles whose content is currently being loaded.",
        .visibility = Visibility::Developer,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr FloatPropertyInfo GpuMemoryInfo = {
        .identifier = "GpuMemory",
        .name = "GPU memory (MB)",
        .description = "The amount of GPU memory, in megabytes, that is used by the "
            "loaded tile content.",
        .visibility = Visibility::Developer,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 1e6f }
        }
    };

    // Returns the side planes of the view frustum of the provided view-projection matrix
    // with the normals pointing inwards. The near and far planes are not included, as
    // the rendering does not clip against them either
    std::vector<glm::dvec4> frustumPlanes(const glm::dmat4& m) {
        auto row = [&m](int i) {
            return glm::dvec4(m[0][i], m[1][i], m[2][i], m[3][i]);
        };
        std::vector<glm::dvec4> planes = {
            row(3) + row(0),
            row(3) - row(0),
            row(3) + row(1),
            row(3) - row(1)
        };
        for (glm::dvec4& plane : planes) {
            plane /= glm::length(glm::dvec3(plane));
        }
        return planes;
    }

    // Loads the root of a tileset or terrain layer. This function is executed on a
    // background thread
    std::unique_ptr<Tileset> loadRoot(std::string path, int ionAssetId,
                                      const std::string& ionAccessToken,
                                      const std::string& ionServer,
                                      const Ellipsoid& ellipsoid,
                                      std::vector<std::string>& headers)
    {
        std::string uri;
        bool isTerrain = false;
        if (ionAssetId > 0) {
            const IonEndpoint endpoint =
                requestIonEndpoint(ionAssetId, ionAccessToken, ionServer);
            uri = endpoint.url;
            isTerrain = endpoint.type == "TERRAIN";
            headers.push_back(
                std::format("Authorization: Bearer {}", endpoint.accessToken)
            );
        }
        else if (isRemoteUri(path)) {
            uri = std::move(path);
        }
        else {
            uri = absPath(path).generic_string();
        }

        const std::vector<uint8_t> bytes = fetchResource(uri, headers);
        const std::string_view json(
            reinterpret_cast<const char*>(bytes.data()),
            bytes.size()
        );

        // A quantized-mesh `layer.json` lists tile templates instead of a root tile
        if (!isTerrain) {
            const nlohmann::json parsed = nlohmann::json::parse(json, nullptr, false);
            isTerrain = parsed.is_object() && parsed.contains("tiles") &&
                !parsed.contains("root");
        }

        if (isTerrain) {
            headers.emplace_back(QuantizedMeshAccept);
            return std::make_unique<Tileset>(
                Tileset::fromTerrainLayer(TerrainLayer::fromJson(json), uri, ellipsoid)
            );
        }
        return std::make_unique<Tileset>(Tileset::fromJson(json, uri, ellipsoid));
    }

    struct [[codegen::Dictionary(ThreedTilesComponent)]] Parameters {
        std::optional<bool> enabled [[codegen::Info(EnabledInfo)]];

        // The opacity of the 3D Tiles content.
        std::optional<float> opacity [[codegen::inrange(0.f, 1.f)]];

        std::optional<std::string> tilesetPath [[codegen::Info(TilesetPathInfo)]];

        std::optional<int> ionAssetId [[codegen::Info(IonAssetIdInfo)]];

        // The access token that is used to request the Cesium ion asset. The token is
        // not exposed as a property.
        std::optional<std::string> ionAccessToken;

        // The server of the Cesium ion API. Defaults to `https://api.cesium.com/`.
        std::optional<std::string> ionServer;

        std::optional<float> maximumScreenSpaceError
            [[codegen::Info(MaximumScreenSpaceErrorInfo)]];

        std::optional<int> memoryBudget [[codegen::Info(MemoryBudgetInfo)]];

        std::optional<bool> frustumCulling [[codegen::Info(FrustumCullingInfo)]];

        std::optional<bool> horizonCulling [[codegen::Info(HorizonCullingInfo)]];

        std::optional<bool> performShading [[codegen::Info(PerformShadingInfo)]];

        std::optional<float> ambientIntensity [[codegen::Info(AmbientIntensityInfo)]];

        std::optional<bool> castShadows [[codegen::Info(CastShadowsInfo)]];

        std::optional<float> shadowDistance [[codegen::Info(ShadowDistanceInfo)]];

        std::optional<float> heightOffset [[codegen::Info(HeightOffsetInfo)]];

        std::optional<bool> useHeightmap [[codegen::Info(UseHeightmapInfo)]];

        std::optional<float> pointSize [[codegen::Info(PointSizeInfo)]];
    };
} // namespace
#include "threedtilescomponent_codegen.cpp"

namespace openspace {

struct ThreedTilesComponent::LoadResult {
    uint64_t tileId = 0;
    int generation = 0;
    std::optional<TileContent> content;
    std::string error;
};

/// Loads and decodes the content of a single tile on a background thread
class ThreedTilesComponent::LoadJob : public Job<ThreedTilesComponent::LoadResult> {
public:
    LoadJob(LoadResult result, std::vector<std::string> uris, ContentContext context,
            std::vector<std::string> headers)
        : _result(std::move(result))
        , _uris(std::move(uris))
        , _context(std::move(context))
        , _headers(std::move(headers))
    {}

    void execute() override {
        ZoneScopedN("3DTiles: Load content");

        try {
            const std::vector<std::string>& headers = _headers;
            _context.fetch = [&headers](const std::string& uri) {
                return fetchResource(uri, headers);
            };

            TileContent content;
            for (const std::string& uri : _uris) {
                const std::vector<uint8_t> bytes = fetchResource(uri, _headers);
                _context.uri = uri;
                appendContent(content, decodeContent(bytes, _context));
            }
            _result.content = std::move(content);
        }
        catch (const std::exception& e) {
            _result.error = e.what();
        }
        _context.fetch = nullptr;
    }

    LoadResult product() override {
        return std::move(_result);
    }

private:
    LoadResult _result;
    std::vector<std::string> _uris;
    ContentContext _context;
    std::vector<std::string> _headers;
};

ThreedTilesComponent::ThreedTilesComponent(const Dictionary& dictionary)
    : PropertyOwner({
        .identifier = "ThreedTiles",
        .name = "3D Tiles",
        .description = "Streams and renders 3D Tiles content and quantized-mesh terrain."
    })
    , _enabled(EnabledInfo)
    , _tilesetPath(TilesetPathInfo)
    , _ionAssetId(IonAssetIdInfo)
    , _maximumScreenSpaceError(MaximumScreenSpaceErrorInfo)
    , _memoryBudget(MemoryBudgetInfo)
    , _frustumCulling(FrustumCullingInfo)
    , _horizonCulling(HorizonCullingInfo)
    , _performShading(PerformShadingInfo)
    , _ambientIntensity(AmbientIntensityInfo)
    , _castShadows(CastShadowsInfo)
    , _shadowDistance(ShadowDistanceInfo)
    , _heightOffset(HeightOffsetInfo)
    , _useHeightmap(UseHeightmapInfo)
    , _pointSize(PointSizeInfo)
    , _numberRenderedTiles(NumberRenderedTilesInfo)
    , _numberLoadedTiles(NumberLoadedTilesInfo)
    , _numberLoadingTiles(NumberLoadingTilesInfo)
    , _gpuMemory(GpuMemoryInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (!p.tilesetPath.has_value() && !p.ionAssetId.has_value()) {
        throw RuntimeError(
            "Either a 'TilesetPath' or an 'IonAssetId' has to be specified",
            "ThreedTilesComponent"
        );
    }

    _enabled = p.enabled.value_or(_enabled);
    addProperty(_enabled);
    _opacity = p.opacity.value_or(_opacity);
    addProperty(Fadeable::_opacity);
    addProperty(Fadeable::_fade);

    _tilesetPath = p.tilesetPath.value_or(_tilesetPath);
    _tilesetPath.onChange([this]() { _isReloadRequested = true; });
    addProperty(_tilesetPath);

    _ionAssetId = p.ionAssetId.value_or(_ionAssetId);
    _ionAssetId.onChange([this]() { _isReloadRequested = true; });
    addProperty(_ionAssetId);
    _ionAccessToken = p.ionAccessToken.value_or("");
    _ionServer = p.ionServer.value_or("https://api.cesium.com/");

    _maximumScreenSpaceError =
        p.maximumScreenSpaceError.value_or(_maximumScreenSpaceError);
    addProperty(_maximumScreenSpaceError);
    _memoryBudget = p.memoryBudget.value_or(_memoryBudget);
    addProperty(_memoryBudget);
    _frustumCulling = p.frustumCulling.value_or(_frustumCulling);
    addProperty(_frustumCulling);
    _horizonCulling = p.horizonCulling.value_or(_horizonCulling);
    addProperty(_horizonCulling);

    _performShading = p.performShading.value_or(_performShading);
    addProperty(_performShading);
    _ambientIntensity = p.ambientIntensity.value_or(_ambientIntensity);
    addProperty(_ambientIntensity);
    _castShadows = p.castShadows.value_or(_castShadows);
    _castShadows.onChange([this]() {
        _isShadowMapDirty = true;
        if (_shadowMapChangeCallback) {
            _shadowMapChangeCallback();
        }
    });
    addProperty(_castShadows);
    _shadowDistance = p.shadowDistance.value_or(_shadowDistance);
    addProperty(_shadowDistance);

    _heightOffset = p.heightOffset.value_or(_heightOffset);
    addProperty(_heightOffset);
    _useHeightmap = p.useHeightmap.value_or(_useHeightmap);
    addProperty(_useHeightmap);
    _pointSize = p.pointSize.value_or(_pointSize);
    addProperty(_pointSize);

    addProperty(_numberRenderedTiles);
    addProperty(_numberLoadedTiles);
    addProperty(_numberLoadingTiles);
    addProperty(_gpuMemory);
}

ThreedTilesComponent::~ThreedTilesComponent() = default;

void ThreedTilesComponent::initialize(Ellipsoid ellipsoid, HeightFunction heightFunction)
{
    _ellipsoid = std::move(ellipsoid);
    _heightFunction = std::move(heightFunction);
    _isReloadRequested = true;
}

void ThreedTilesComponent::initializeGL() {
    _program = global::renderEngine->buildRenderProgram(
        "ThreedTilesProgram",
        absPath("${MODULE_GLOBEBROWSING}/shaders/threedtiles_vs.glsl"),
        absPath("${MODULE_GLOBEBROWSING}/shaders/threedtiles_fs.glsl")
    );
    opengl::updateUniformLocations(*_program, _uniformCache);

    _depthProgram = global::renderEngine->buildRenderProgram(
        "ThreedTilesDepthProgram",
        absPath("${MODULE_GLOBEBROWSING}/shaders/threedtiles_depth_vs.glsl"),
        absPath("${MODULE_GLOBEBROWSING}/shaders/threedtiles_depth_fs.glsl")
    );
    opengl::updateUniformLocations(*_depthProgram, _depthUniformCache);

    glCreateTextures(GL_TEXTURE_2D, 1, &_shadowTexture);
    glTextureStorage2D(
        _shadowTexture,
        1,
        GL_DEPTH_COMPONENT32F,
        ShadowMapResolution,
        ShadowMapResolution
    );
    glTextureParameteri(_shadowTexture, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTextureParameteri(_shadowTexture, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTextureParameteri(_shadowTexture, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_BORDER);
    glTextureParameteri(_shadowTexture, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_BORDER);
    constexpr glm::vec4 BorderColor = glm::vec4(1.f);
    glTextureParameterfv(_shadowTexture, GL_TEXTURE_BORDER_COLOR, &BorderColor[0]);
    glObjectLabel(GL_TEXTURE, _shadowTexture, "3DTiles: Shadow map");

    glCreateFramebuffers(1, &_shadowFramebuffer);
    glNamedFramebufferTexture(_shadowFramebuffer, GL_DEPTH_ATTACHMENT, _shadowTexture, 0);
    glNamedFramebufferDrawBuffer(_shadowFramebuffer, GL_NONE);
    glNamedFramebufferReadBuffer(_shadowFramebuffer, GL_NONE);
    glObjectLabel(GL_FRAMEBUFFER, _shadowFramebuffer, "3DTiles: Shadow framebuffer");

    // Start with an empty shadow map, as the globe might sample it before the first tile
    // is loaded
    clearShadowMap();

    if (_shadowMapChangeCallback) {
        _shadowMapChangeCallback();
    }
}

void ThreedTilesComponent::deinitializeGL() {
    resetTileset();

    glDeleteFramebuffers(1, &_shadowFramebuffer);
    _shadowFramebuffer = 0;
    glDeleteTextures(1, &_shadowTexture);
    _shadowTexture = 0;

    global::renderEngine->removeRenderProgram(_depthProgram.get());
    _depthProgram = nullptr;
    global::renderEngine->removeRenderProgram(_program.get());
    _program = nullptr;

    if (_shadowMapChangeCallback) {
        _shadowMapChangeCallback();
    }
}

bool ThreedTilesComponent::isEnabled() const {
    return _enabled;
}

void ThreedTilesComponent::onShadowMapChange(std::function<void()> callback) {
    _shadowMapChangeCallback = std::move(callback);
}

std::optional<ThreedTilesComponent::ShadowMap> ThreedTilesComponent::shadowMap() const {
    if (_shadowTexture == 0 || !_castShadows) {
        return std::nullopt;
    }
    return ShadowMap{
        .texture = _shadowTexture,
        .viewProjection = _shadowViewProjection
    };
}

void ThreedTilesComponent::clearShadowMap() {
    constexpr float ClearDepth = 1.f;
    glClearNamedFramebufferfv(_shadowFramebuffer, GL_DEPTH, 0, &ClearDepth);
    _hasShadowContent = false;
}

void ThreedTilesComponent::resetTileset() {
    // Running jobs cannot be stopped, but their results are discarded as they belong to
    // an older generation
    if (_jobManager) {
        _jobManager->clearEnqueuedJobs();
    }
    _generation++;
    _tileStates.clear();
    _selection = SelectionResult();
    _usedGpuMemory = 0;
    _tileset = nullptr;
    _headers.clear();
}

void ThreedTilesComponent::update(const UpdateData&) {
    ZoneScoped;

    // A new root is only loaded once the previous load finished, as destroying a future
    // blocks until its work is done
    const bool isLoadingRoot = _rootLoad.valid();
    if (_isReloadRequested && !isLoadingRoot) {
        _isReloadRequested = false;
        resetTileset();

        if (_ionAssetId > 0 && _ionAccessToken.empty()) {
            LERROR("Loading a Cesium ion asset requires an 'IonAccessToken'");
            return;
        }
        if (_ionAssetId == 0 && _tilesetPath.value().empty()) {
            return;
        }

        _rootLoad = std::async(
            std::launch::async,
            [path = _tilesetPath.value(), assetId = _ionAssetId.value(),
             token = _ionAccessToken, server = _ionServer, ellipsoid = _ellipsoid]()
            {
                RootLoadResult result;
                try {
                    result.tileset = loadRoot(
                        path,
                        assetId,
                        token,
                        server,
                        ellipsoid,
                        result.headers
                    );
                }
                catch (const std::exception& e) {
                    result.error = e.what();
                }
                return result;
            }
        );
        return;
    }

    if (isLoadingRoot &&
        _rootLoad.wait_for(std::chrono::seconds(0)) == std::future_status::ready)
    {
        RootLoadResult result = _rootLoad.get();
        if (_isReloadRequested) {
            // The source changed while the root was loading
            return;
        }
        if (!result.tileset) {
            LERROR(std::format("Could not load tileset: {}", result.error));
            return;
        }
        _tileset = std::move(result.tileset);
        _headers = std::move(result.headers);
        if (!_jobManager) {
            _jobManager = std::make_unique<
                PrioritizingConcurrentJobManager<LoadResult, uint64_t>
            >(LRUThreadPool<uint64_t>(NumberOfWorkers, MaximumQueueSize));
        }
        LINFO(std::format("Loaded tileset '{}'", _tileset->uri()));
    }
}

ContentState ThreedTilesComponent::contentState(const threedtiles::Tile& tile) const {
    if (tile.contentUris.empty()) {
        return ContentState::None;
    }
    const auto it = _tileStates.find(tile.id);
    return it != _tileStates.end() ? it->second.state : ContentState::Unloaded;
}

void ThreedTilesComponent::prepare(const RenderData& data,
                                   const glm::dmat4& modelTransform,
                                   const glm::dvec3& directionToLight)
{
    ZoneScoped;

    _frame++;
    if (_isShadowMapDirty && _shadowFramebuffer != 0) {
        clearShadowMap();
        _isShadowMapDirty = false;
    }

    if (!_tileset) {
        _selection = SelectionResult();
        _numberRenderedTiles = 0;
        return;
    }

    // Move the tileset along the surface normal at the center of the root tile
    const glm::dvec3 rootCenter = _tileset->root().boundingSphere.center;
    const bool hasCenter = glm::length(rootCenter) > 0.0;
    double heightOffset = _heightOffset;
    if (_useHeightmap && _heightFunction && hasCenter) {
        heightOffset += _heightFunction(rootCenter);
    }
    const glm::dvec3 normal = hasCenter ?
        _ellipsoid.geodeticSurfaceNormal(_ellipsoid.cartesianToGeodetic2(rootCenter)) :
        glm::dvec3(0.0, 0.0, 1.0);
    const glm::dmat4 offset = glm::translate(glm::dmat4(1.0), normal * heightOffset);
    _tilesetToWorld = modelTransform * offset;
    _directionToLight = glm::length(directionToLight) > 0.0 ?
        glm::normalize(directionToLight) :
        glm::dvec3(0.0);

    // The tiles are selected in the tileset coordinate frame
    const glm::dmat4 projection =
        glm::dmat4(data.camera.sgctInternal.projectionMatrix());
    const glm::dmat4& view = data.camera.combinedViewMatrix();
    const glm::dvec3 cameraWorld = data.camera.position();
    SelectionCamera camera;
    camera.position = glm::dvec3(
        glm::inverse(_tilesetToWorld) * glm::dvec4(cameraWorld, 1.0)
    );
    camera.fovY = 2.0 * std::atan(1.0 / projection[1][1]);
    camera.screenHeight =
        static_cast<double>(global::renderEngine->renderingResolution().y);
    if (_frustumCulling) {
        camera.frustumPlanes = frustumPlanes(projection * view * _tilesetToWorld);
    }
    if (_horizonCulling) {
        camera.horizonOccluderRadius = _ellipsoid.minimumRadius();
    }

    processLoadedContent();

    _selection = TileSelector::select(
        *_tileset,
        camera,
        _maximumScreenSpaceError,
        [this](const threedtiles::Tile& tile) { return contentState(tile); }
    );
    for (const threedtiles::Tile* tile : _selection.visitedTiles) {
        auto it = _tileStates.find(tile->id);
        if (it != _tileStates.end()) {
            it->second.lastUsedFrame = _frame;
        }
    }

    scheduleLoads(_selection.tilesToLoad);
    evictContent();

    int loaded = 0;
    int loading = 0;
    for (const std::pair<const uint64_t, TileState>& p : _tileStates) {
        loaded += p.second.content ? 1 : 0;
        loading += p.second.state == ContentState::Loading ? 1 : 0;
    }
    _numberRenderedTiles = static_cast<int>(_selection.tilesToRender.size());
    _numberLoadedTiles = loaded;
    _numberLoadingTiles = loading;
    _gpuMemory = static_cast<float>(static_cast<double>(_usedGpuMemory) / (1024 * 1024));

    if (_castShadows) {
        renderShadowMap(cameraWorld);
    }
}

void ThreedTilesComponent::processLoadedContent() {
    ZoneScoped;

    if (!_jobManager) {
        return;
    }

    // Jobs that were pushed out of the queue have to be requested again
    for (const uint64_t id : _jobManager->keysToUnfinishedJobs()) {
        auto it = _tileStates.find(id);
        if (it != _tileStates.end() && it->second.state == ContentState::Loading) {
            it->second.state = ContentState::Unloaded;
        }
    }

    size_t uploaded = 0;
    while (_jobManager->numFinishedJobs() > 0 && uploaded < UploadBudget) {
        LoadResult result = _jobManager->popFinishedJob()->product();
        if (result.generation != _generation) {
            continue;
        }
        auto it = _tileStates.find(result.tileId);
        if (it == _tileStates.end() || it->second.state != ContentState::Loading) {
            continue;
        }
        TileState& state = it->second;
        threedtiles::Tile& tile = *state.tile;
        const std::string& uri = tile.contentUris.front();

        if (!result.content.has_value()) {
            LWARNING(std::format(
                "Could not load content '{}': {}", uri, result.error
            ));
            state.state = ContentState::Failed;
            continue;
        }
        TileContent& content = *result.content;

        if (content.externalTileset.has_value()) {
            // External tilesets are never evicted as they are part of the hierarchy
            if (!tile.children.empty()) {
                LWARNING(std::format(
                    "Ignoring external tileset '{}' of a tile with children", uri
                ));
                state.state = ContentState::Failed;
                continue;
            }
            try {
                _tileset->attachExternalTileset(tile, *content.externalTileset, uri);
                tile.isExternalTileset = true;
                state.state = ContentState::Ready;
            }
            catch (const RuntimeError& e) {
                LWARNING(std::format(
                    "Could not load external tileset '{}': {}", uri, e.message
                ));
                state.state = ContentState::Failed;
            }
            continue;
        }

        // A `.json` content was assumed to be an external tileset, but it is renderable
        // content instead, such as a glTF JSON file
        tile.isExternalTileset = false;

        if (tile.terrainId.has_value()) {
            if (content.terrainHeights.has_value()) {
                _tileset->setTerrainTileHeights(
                    tile,
                    content.terrainHeights->x,
                    content.terrainHeights->y
                );
            }
            TerrainLayer* layer = _tileset->terrainLayer();
            for (const auto& [level, range] : content.terrainAvailability) {
                layer->addAvailability(tile.terrainId->level + level, range);
            }
            if (tile.children.empty()) {
                _tileset->createTerrainChildren(tile);
            }
        }

        uploaded += content.sizeInBytes();
        state.content = std::make_unique<GpuTileContent>(content);
        _usedGpuMemory += state.content->gpuMemory();
        state.state = ContentState::Ready;
        state.lastUsedFrame = _frame;
    }
}

void ThreedTilesComponent::scheduleLoads(const std::vector<LoadRequest>& requests) {
    ZoneScoped;

    if (!_jobManager) {
        return;
    }

    // Take back all jobs that have not been started yet, so that the queue can be
    // filled in the order of the current priorities
    for (const uint64_t id : _jobManager->keysToEnqueuedJobs()) {
        auto it = _tileStates.find(id);
        if (it != _tileStates.end() && it->second.state == ContentState::Loading) {
            it->second.state = ContentState::Unloaded;
        }
    }

    // The thread pool works on the most recently added job first, so the most important
    // request has to be enqueued last
    const size_t n = std::min(requests.size(), MaximumQueueSize);
    for (size_t i = n; i > 0; i--) {
        threedtiles::Tile& tile = *requests[i - 1].tile;
        TileState& state = _tileStates[tile.id];
        if (state.state == ContentState::Loading) {
            continue;
        }
        state.tile = &tile;
        state.state = ContentState::Loading;

        ContentContext context = {
            .gltfUpAxis = tile.gltfUpAxis,
            .ellipsoid = _ellipsoid
        };
        if (tile.terrainId.has_value()) {
            context.terrainRegion = *tile.boundingVolume.region();
            // The skirts have to cover the gaps to neighbors with a lower resolution
            context.terrainSkirtHeight = tile.geometricError * 5.0;
        }

        LoadResult result = { .tileId = tile.id, .generation = _generation };
        _jobManager->enqueueJob(
            std::make_shared<LoadJob>(
                std::move(result),
                tile.contentUris,
                std::move(context),
                _headers
            ),
            tile.id
        );
    }
}

void ThreedTilesComponent::evictContent() {
    ZoneScoped;

    const size_t budget = static_cast<size_t>(_memoryBudget) * 1024 * 1024;
    if (_usedGpuMemory <= budget) {
        return;
    }

    // Pairs of the frame in which a tile was last used and its identifier
    std::vector<std::pair<uint64_t, uint64_t>> candidates;
    for (const std::pair<const uint64_t, TileState>& p : _tileStates) {
        if (p.second.content && p.second.lastUsedFrame < _frame) {
            candidates.emplace_back(p.second.lastUsedFrame, p.first);
        }
    }
    std::sort(candidates.begin(), candidates.end());

    for (const std::pair<uint64_t, uint64_t>& candidate : candidates) {
        if (_usedGpuMemory <= budget) {
            break;
        }
        TileState& state = _tileStates[candidate.second];
        _usedGpuMemory -= state.content->gpuMemory();
        state.content = nullptr;
        state.state = ContentState::Unloaded;
    }
}

void ThreedTilesComponent::renderShadowMap(const glm::dvec3& cameraPosition) {
    ZoneScoped;
    TracyGpuZone("3DTiles: Shadow map");

    // The shadow map covers the rendered tiles that are close to the camera
    const double maxDistance = _shadowDistance;
    const double scale = std::max({
        glm::length(glm::dvec3(_tilesetToWorld[0])),
        glm::length(glm::dvec3(_tilesetToWorld[1])),
        glm::length(glm::dvec3(_tilesetToWorld[2]))
    });
    glm::dvec3 lo = glm::dvec3(std::numeric_limits<double>::max());
    glm::dvec3 hi = glm::dvec3(-std::numeric_limits<double>::max());
    std::vector<const threedtiles::Tile*> casters;
    for (const threedtiles::Tile* tile : _selection.tilesToRender) {
        const glm::dvec3 center = glm::dvec3(
            _tilesetToWorld * glm::dvec4(tile->boundingSphere.center, 1.0)
        );
        const double radius = tile->boundingSphere.radius * scale;
        if (glm::distance(center, cameraPosition) - radius > maxDistance) {
            continue;
        }
        lo = glm::min(lo, glm::max(center - radius, cameraPosition - maxDistance));
        hi = glm::max(hi, glm::min(center + radius, cameraPosition + maxDistance));
        casters.push_back(tile);
    }

    GLint prevFramebuffer = 0;
    glGetIntegerv(GL_FRAMEBUFFER_BINDING, &prevFramebuffer);
    std::array<GLint, 4> prevViewport;
    glGetIntegerv(GL_VIEWPORT, prevViewport.data());

    glBindFramebuffer(GL_FRAMEBUFFER, _shadowFramebuffer);
    glViewport(0, 0, ShadowMapResolution, ShadowMapResolution);
    glClear(GL_DEPTH_BUFFER_BIT);
    _hasShadowContent = !casters.empty() && glm::length(_directionToLight) > 0.0;

    if (_hasShadowContent) {
        // An orthographic projection along the light direction that contains the box
        const glm::dvec3 center = (lo + hi) * 0.5;
        const double size = std::max(glm::length(hi - lo) * 0.5, 1.0);
        const glm::dvec3 eye = center + _directionToLight * (2.0 * size);
        const glm::dvec3 up = std::abs(_directionToLight.z) < 0.9 ?
            glm::dvec3(0.0, 0.0, 1.0) :
            glm::dvec3(1.0, 0.0, 0.0);
        const glm::dmat4 lightView = glm::lookAt(eye, center, up);
        const glm::dmat4 lightProjection =
            glm::ortho(-size, size, -size, size, 0.5 * size, 3.5 * size);
        _shadowViewProjection = lightProjection * lightView;

        _depthProgram->activate();
        glEnable(GL_DEPTH_TEST);
        glDepthMask(GL_TRUE);
        glDisable(GL_BLEND);
        glDisable(GL_CULL_FACE);
        glEnable(GL_POLYGON_OFFSET_FILL);
        glPolygonOffset(2.f, 4.f);

        for (const threedtiles::Tile* tile : casters) {
            const TileState& state = _tileStates.at(tile->id);
            if (!state.content) {
                continue;
            }
            const glm::dmat4 tileTransform =
                _shadowViewProjection * _tilesetToWorld * tile->computedTransform;
            for (const GpuTileContent::Primitive& p : state.content->primitives()) {
                // Points and lines do not cast shadows
                if (p.mode == GL_POINTS || p.mode == GL_LINES ||
                    p.mode == GL_LINE_LOOP || p.mode == GL_LINE_STRIP)
                {
                    continue;
                }
                _depthProgram->setUniform(
                    _depthUniformCache.lightTransform,
                    glm::mat4(tileTransform * p.transform)
                );
                _depthProgram->setUniform(
                    _depthUniformCache.isInstanced,
                    p.instanceCount > 0
                );
                GpuTileContent::draw(p);
            }
        }

        glDisable(GL_POLYGON_OFFSET_FILL);
        _depthProgram->deactivate();
        global::renderEngine->openglStateCache().resetBlendState();
        global::renderEngine->openglStateCache().resetDepthState();
        global::renderEngine->openglStateCache().resetPolygonAndClippingState();
    }

    glBindFramebuffer(GL_FRAMEBUFFER, static_cast<GLuint>(prevFramebuffer));
    glViewport(prevViewport[0], prevViewport[1], prevViewport[2], prevViewport[3]);
}

void ThreedTilesComponent::draw(const RenderData& data) {
    ZoneScoped;
    TracyGpuZone("3DTiles");

    if (_selection.tilesToRender.empty()) {
        return;
    }

    struct DrawCall {
        const GpuTileContent* content = nullptr;
        const GpuTileContent::Primitive* primitive = nullptr;
        glm::dmat4 modelView = glm::dmat4(1.0);
        glm::dmat4 lightTransform = glm::dmat4(1.0);
        double distance = 0.0;
    };

    const float alpha = opacity();
    const glm::dmat4& view = data.camera.combinedViewMatrix();
    std::vector<DrawCall> opaque;
    std::vector<DrawCall> transparent;
    for (const threedtiles::Tile* tile : _selection.tilesToRender) {
        const TileState& state = _tileStates.at(tile->id);
        if (!state.content) {
            continue;
        }
        const glm::dmat4 model = _tilesetToWorld * tile->computedTransform;
        const std::vector<Material>& materials = state.content->materials();
        for (const GpuTileContent::Primitive& p : state.content->primitives()) {
            DrawCall call = {
                .content = state.content.get(),
                .primitive = &p,
                .modelView = view * model * p.transform,
                .lightTransform = _shadowViewProjection * model * p.transform
            };
            const bool isBlended = alpha < 1.f ||
                (p.material >= 0 && materials[p.material].alphaMode == AlphaMode::Blend);
            if (isBlended) {
                call.distance = glm::length(
                    glm::dvec3(view * model * glm::dvec4(p.center, 1.0))
                );
                transparent.push_back(call);
            }
            else {
                opaque.push_back(call);
            }
        }
    }
    // Transparent primitives are rendered back to front
    std::sort(
        transparent.begin(),
        transparent.end(),
        [](const DrawCall& a, const DrawCall& b) { return a.distance > b.distance; }
    );

    _program->activate();
    _program->setUniform(
        _uniformCache.projectionTransform,
        data.camera.sgctInternal.projectionMatrix()
    );
    _program->setUniform(_uniformCache.opacity, alpha);
    _program->setUniform(_uniformCache.performShading, _performShading.value());
    _program->setUniform(_uniformCache.ambientIntensity, _ambientIntensity.value());
    const glm::dvec3 lightViewSpace = glm::dmat3(view) * _directionToLight;
    _program->setUniform(
        _uniformCache.lightDirectionViewSpace,
        glm::length(lightViewSpace) > 0.0 ?
            glm::vec3(glm::normalize(lightViewSpace)) :
            glm::vec3(0.f)
    );

    opengl::TextureUnit shadowUnit;
    const bool hasShadowMap = _castShadows && _hasShadowContent;
    _program->setUniform(_uniformCache.hasShadowMap, hasShadowMap);
    shadowUnit.bind(_shadowTexture);
    _program->setUniform(_uniformCache.shadowMap, shadowUnit);
    opengl::TextureUnit colorUnit;
    colorUnit.bind(0);
    _program->setUniform(_uniformCache.baseColorTexture, colorUnit);

    glEnable(GL_DEPTH_TEST);
    glEnable(GL_BLEND);
    glPointSize(_pointSize);

    const Material DefaultMaterial;
    auto render = [&](const DrawCall& call) {
        const GpuTileContent::Primitive& p = *call.primitive;
        const Material& material = p.material >= 0 ?
            call.content->materials()[p.material] :
            DefaultMaterial;

        _program->setUniform(
            _uniformCache.modelViewTransform,
            glm::mat4(call.modelView)
        );
        const glm::dmat3 normalTransform =
            glm::transpose(glm::inverse(glm::dmat3(call.modelView)));
        _program->setUniform(_uniformCache.normalTransform, glm::mat3(normalTransform));
        _program->setUniform(
            _uniformCache.lightTransform,
            glm::mat4(call.lightTransform)
        );
        _program->setUniform(_uniformCache.isInstanced, p.instanceCount > 0);
        _program->setUniform(_uniformCache.hasNormals, p.hasNormals);
        _program->setUniform(_uniformCache.hasColors, p.hasColors);
        _program->setUniform(_uniformCache.isPointCloud, p.mode == GL_POINTS);

        const GLuint texture = call.content->texture(material.baseColorTexture);
        const bool hasTexture = texture != 0 && p.hasTexcoords;
        _program->setUniform(_uniformCache.hasTexCoords, p.hasTexcoords);
        _program->setUniform(_uniformCache.hasBaseColorTexture, hasTexture);
        if (hasTexture) {
            colorUnit.bind(texture);
        }
        _program->setUniform(_uniformCache.textureTransform, material.textureTransform);
        _program->setUniform(_uniformCache.baseColorFactor, material.baseColorFactor);
        _program->setUniform(_uniformCache.emissiveFactor, material.emissiveFactor);
        _program->setUniform(
            _uniformCache.alphaMode,
            static_cast<int>(material.alphaMode)
        );
        _program->setUniform(_uniformCache.alphaCutoff, material.alphaCutoff);
        _program->setUniform(_uniformCache.isUnlit, material.isUnlit);

        if (material.isDoubleSided) {
            glDisable(GL_CULL_FACE);
        }
        else {
            glEnable(GL_CULL_FACE);
            glCullFace(GL_BACK);
        }
        // A transform that mirrors the geometry also flips the winding order
        const bool isMirrored = glm::determinant(glm::dmat3(call.modelView)) < 0.0;
        glFrontFace(isMirrored ? GL_CW : GL_CCW);

        GpuTileContent::draw(p);
    };

    glDepthMask(GL_TRUE);
    for (const DrawCall& call : opaque) {
        render(call);
    }
    glDepthMask(GL_FALSE);
    for (const DrawCall& call : transparent) {
        render(call);
    }

    glFrontFace(GL_CCW);
    glPointSize(1.f);
    _program->deactivate();
    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
    global::renderEngine->openglStateCache().resetPolygonAndClippingState();
}

openspace::Documentation ThreedTilesComponent::Documentation() {
    return codegen::doc<Parameters>("globebrowsing_threedtilescomponent");
}

} // namespace openspace
