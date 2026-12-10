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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILESCOMPONENT___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILESCOMPONENT___H__

#include <openspace/properties/propertyowner.h>
#include <openspace/rendering/fadeable.h>

#include <modules/globebrowsing/src/threedtiles/tileselector.h>
#include <openspace/glm.h>
#include <openspace/misc/dictionary.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/uniformcache.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/intproperty.h>
#include <openspace/util/ellipsoid.h>
#include <cstdint>
#include <functional>
#include <future>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <vector>

namespace openspace::opengl { class ProgramObject; }

namespace openspace::threedtiles {
    class GpuTileContent;
    class Tileset;
    struct Tile;
} // namespace openspace::threedtiles

namespace openspace {

template <typename P, typename KeyType> class PrioritizingConcurrentJobManager;
struct Documentation;
struct RenderData;
struct UpdateData;

/**
 * A component of `RenderableGlobe` that streams and renders 3D Tiles content (local or
 * remote `tileset.json` files, Cesium ion assets) and quantized-mesh terrain layers.
 * The tileset coordinate frame is the globe's body-fixed frame. Tiles are selected
 * based on their screen-space error and loaded on background threads; content that is
 * no longer used is evicted when the GPU memory budget is exceeded.
 */
class ThreedTilesComponent : public PropertyOwner, public Fadeable {
public:
    /// The shadow map of the tiles in the coordinate system that the globe uses
    struct ShadowMap {
        GLuint texture = 0;
        glm::dmat4 viewProjection = glm::dmat4(1.0);
    };

    using HeightFunction = std::function<double(const glm::dvec3& position)>;

    explicit ThreedTilesComponent(const Dictionary& dictionary);
    ~ThreedTilesComponent() override;

    /**
     * Starts loading the tileset.
     *
     * \param ellipsoid The ellipsoid of the globe, used for region bounding volumes
     * \param heightFunction Returns the height of the globe's surface at a position in
     *        the globe's body-fixed frame. Used when `UseHeightmap` is enabled
     */
    void initialize(Ellipsoid ellipsoid, HeightFunction heightFunction);
    void initializeGL();
    void deinitializeGL();

    void update(const UpdateData& data);

    /**
     * Selects the tiles for the current camera, uploads finished content, schedules
     * loading of missing content, and renders the shadow map. Has to be called each
     * frame before #draw and before the globe uses the #shadowMap.
     *
     * \param data The render data of the globe
     * \param modelTransform The globe's model transform
     * \param directionToLight The direction from the globe towards the light source in
     *        world coordinates
     */
    void prepare(const RenderData& data, const glm::dmat4& modelTransform,
        const glm::dvec3& directionToLight);

    /// Renders the tiles selected in the last call to #prepare
    void draw(const RenderData& data);

    /**
     * Returns the shadow map that the tiles cast, or `std::nullopt` if casting shadows
     * is disabled or the OpenGL resources are not initialized. The shadow map might be
     * empty if no tiles are close enough to the camera.
     */
    std::optional<ShadowMap> shadowMap() const;

    bool isEnabled() const;

    /// Sets a callback that is called when the number of shadow maps changes
    void onShadowMapChange(std::function<void()> callback);

    static openspace::Documentation Documentation();

private:
    struct TileState {
        threedtiles::Tile* tile = nullptr;
        threedtiles::ContentState state = threedtiles::ContentState::Unloaded;
        std::unique_ptr<threedtiles::GpuTileContent> content;
        uint64_t lastUsedFrame = 0;
    };

    struct LoadResult;
    class LoadJob;

    struct RootLoadResult {
        std::unique_ptr<threedtiles::Tileset> tileset;
        /// Additional HTTP headers that have to be sent with all requests
        std::vector<std::string> headers;
        /// If loading failed, the reason for the failure
        std::string error;
    };

    void resetTileset();
    void clearShadowMap();
    void processLoadedContent();
    void scheduleLoads(const std::vector<threedtiles::LoadRequest>& requests);
    void evictContent();
    void renderShadowMap(const glm::dvec3& cameraPosition);
    threedtiles::ContentState contentState(const threedtiles::Tile& tile) const;

    BoolProperty _enabled;
    StringProperty _tilesetPath;
    IntProperty _ionAssetId;
    FloatProperty _maximumScreenSpaceError;
    IntProperty _memoryBudget;
    BoolProperty _frustumCulling;
    BoolProperty _horizonCulling;
    BoolProperty _performShading;
    FloatProperty _ambientIntensity;
    BoolProperty _castShadows;
    FloatProperty _shadowDistance;
    FloatProperty _heightOffset;
    BoolProperty _useHeightmap;
    FloatProperty _pointSize;
    IntProperty _numberRenderedTiles;
    IntProperty _numberLoadedTiles;
    IntProperty _numberLoadingTiles;
    FloatProperty _gpuMemory;

    std::string _ionAccessToken;
    std::string _ionServer;
    Ellipsoid _ellipsoid;
    HeightFunction _heightFunction;

    std::future<RootLoadResult> _rootLoad;
    bool _isReloadRequested = false;
    std::unique_ptr<threedtiles::Tileset> _tileset;
    /// Additional HTTP headers that are sent with all requests for the tileset
    std::vector<std::string> _headers;
    /// Incremented whenever the tileset is replaced to discard outdated results
    int _generation = 0;

    std::unique_ptr<PrioritizingConcurrentJobManager<LoadResult, uint64_t>> _jobManager;
    std::unordered_map<uint64_t, TileState> _tileStates;
    size_t _usedGpuMemory = 0;
    uint64_t _frame = 0;

    threedtiles::SelectionResult _selection;
    glm::dmat4 _tilesetToWorld = glm::dmat4(1.0);
    glm::dvec3 _directionToLight = glm::dvec3(0.0);

    std::unique_ptr<opengl::ProgramObject> _program;
    UniformCache(modelViewTransform, projectionTransform, normalTransform, lightTransform,
        textureTransform, isInstanced, hasNormals, hasTexCoords, hasColors,
        baseColorFactor, emissiveFactor, hasBaseColorTexture, baseColorTexture,
        alphaMode, alphaCutoff, isUnlit, isPointCloud, opacity, performShading,
        lightDirectionViewSpace, ambientIntensity, hasShadowMap,
        shadowMap) _uniformCache;

    std::unique_ptr<opengl::ProgramObject> _depthProgram;
    UniformCache(lightTransform, isInstanced) _depthUniformCache;
    GLuint _shadowFramebuffer = 0;
    GLuint _shadowTexture = 0;
    glm::dmat4 _shadowViewProjection = glm::dmat4(1.0);
    bool _hasShadowContent = false;
    bool _isShadowMapDirty = false;
    std::function<void()> _shadowMapChangeCallback;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILESCOMPONENT___H__
