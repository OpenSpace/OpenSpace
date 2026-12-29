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

#ifndef __OPENSPACE_CORE___FRAMEBUFFERRENDERER___H__
#define __OPENSPACE_CORE___FRAMEBUFFERRENDERER___H__

#include <openspace/rendering/raycasterlistener.h>
#include <openspace/rendering/deferredcasterlistener.h>

#include <openspace/glm.h>
#include <openspace/opengl/bufferbinding.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/uniformcache.h>
#include <openspace/rendering/shadowmapping.h>
#include <map>
#include <vector>

namespace openspace {

namespace filesystem { class File; }
namespace opengl {
    class ProgramObject;
    class Texture;
} // namespace opengl
class Camera;
struct DeferredcastData;
struct DeferredcasterTask;
class Dictionary;
struct RaycastData;
struct RaycasterTask;
class Scene;
class SceneGraphNode;
struct UpdateStructures;

class FramebufferRenderer final : public RaycasterListener, public DeferredcasterListener
{
public:
    /// The distance in world space, in meters, to the near plane of the reversed depth.
    /// The view space distance is this times the stereoscopic depth scaling of the camera
    static constexpr double DepthNearWorld = 1e-3;

    virtual ~FramebufferRenderer() override = default;

    // NOTE: The textures returned by the following functions are recreated whenever the
    // rendering resolution changes, so their identifiers must not be cached

    /**
     * Gives access to the currently NOT used pingPongTexture. This texture is available
     * for all RenderBins. However, it cannot be used at the same time as the Deferred
     * Caster Tasks. The size of the texture is the resolution of the viewport.
     *
     * NOTE (malej 2023-02-21): The currently NOT used pingPongTexture might change
     * depending on where in the render cycle you are. Especially after the Deferred
     * Caster Tasks.
     *
     * \return The identifier of the currently NOT used pingPongTexture
     */
    GLuint additionalColorTexture1() const;

    /**
     * Gives access to the exitColorTexture. This texture is available for all RenderBins.
     * However, it cannot be used at the same time as the Raycaster Tasks. The size of the
     * texture is the resolution of the viewport.
     *
     * \return The identifier of the exitColorTexture
     */
    GLuint additionalColorTexture2() const;

    /**
     * Gives access to the fxaaTexture. This texture is available for all RenderBins.
     * However, it cannot be used at the same time as the FXAA Task. The size of the
     * texture is the resolution of the viewport.
     *
     * \return The identifier of the fxaaTexture
     */
    GLuint additionalColorTexture3() const;

    /**
     * Gives access to the exitDepthTexture. This texture is available for all RenderBins.
     * However, it cannot be used at the same time as the Raycaster Tasks. The size of the
     * texture is the resolution of the viewport.
     *
     * \return The identifier of the exitDepthTexture
     */
    GLuint additionalDepthTexture() const;

    /**
     * Gives access to the color texture of the G-buffer. NOTE: This texture is used for
     * the majority of rendering the scene and might be already in use. Use CAUTION when
     * using this function. The size of the texture is the resolution of the viewport.
     *
     * \return The identifier of the color texture of the G-buffer
     */
    GLuint gBufferColorTexture() const;

    /**
     * Gives access to the position texture of the G-buffer. NOTE: This texture is used
     * for the majority of rendering the scene and might be already in use. Use CAUTION
     * when using this function. The size of the texture is the resolution of the
     * viewport.
     *
     * \return The identifier of the position texture of the G-buffer
     */
    GLuint gBufferPositionTexture() const;

    /**
     * Gives access to the normal texture of the G-buffer. NOTE: This texture is used for
     * the majority of rendering the scene and might be already in use. Use CAUTION when
     * using this function. The size of the texture is the resolution of the viewport.
     *
     * \return The identifier of the normal texture of the G-buffer
     */
    GLuint gBufferNormalTexture() const;

    /**
     * Gives access to the depth texture of the G-buffer. NOTE: This texture is used for
     * the majority of rendering the scene and might be already in use. Use CAUTION when
     * using this function. The size of the texture is the resolution of the viewport.
     *
     * \return The identifier of the depth texture of the G-buffer
     */
    GLuint gBufferDepthTexture() const;

    void initialize();
    void deinitialize();

    void updateResolution();
    void updateRaycastData();
    void updateDeferredcastData();
    void updateHDRAndFiltering();
    void updateFXAA();
    void updateDownscaledVolume();

    void setResolution(glm::ivec2 res);
    void setHDRExposure(float hdrExposure);
    void setGamma(float gamma);
    void setHueValueSaturation(float hue, float value, float saturation);

    void enableFXAA(bool enable);
    void setDisableHDR(bool disable);

    void update();
    void performRaycasterTasks(const std::vector<RaycasterTask>& tasks,
        const glm::ivec4& viewport);
    void performDeferredTasks(const std::vector<DeferredcasterTask>& tasks,
        const glm::ivec4& viewport);
    void render(Scene* scene, Camera* camera, float blackoutFactor,
        const glm::vec4& blackoutColor, float blackoutTextureFactor,
        opengl::Texture* blackoutTexture);

    /**
     * Update render data. Responsible for calling RenderEngine::setRenderData.
     */
    virtual void updateRendererData();

    void raycastersChanged(VolumeRaycaster& raycaster,
        RaycasterListener::IsAttached attached) override;
    void deferredcastersChanged(Deferredcaster& deferredcaster,
        DeferredcasterListener::IsAttached isAttached) override;

    void registerShadowCaster(const std::string& shadowGroup,
        const SceneGraphNode* lightSource, const SceneGraphNode* target);
    void removeShadowCaster(const std::string& shadowGroup, const SceneGraphNode* target);

    ShadowInfo shadowInformation(const std::string& shadowGroup) const;
    std::vector<std::string> shadowGroups() const;

private:
    using RaycasterProgObjMap = std::map<
        VolumeRaycaster*,
        std::unique_ptr<opengl::ProgramObject>
    >;
    using DeferredcasterProgObjMap = std::map<
        Deferredcaster*,
        std::unique_ptr<opengl::ProgramObject>
    >;

    void applyTMO(float blackoutFactor, const glm::vec4& blackoutColor,
        float blackoutTextureFactor, opengl::Texture* blackoutTexture,
        const glm::ivec4& viewport);
    void applyFXAA(const glm::ivec4& viewport);
    void updateDownscaleTextures();
    void writeDownscaledVolume(const glm::ivec4& viewport);
    void renderDepthMaps();

    std::map<VolumeRaycaster*, RaycastData> _raycastData;
    RaycasterProgObjMap _exitPrograms;
    RaycasterProgObjMap _raycastPrograms;
    RaycasterProgObjMap _insideRaycastPrograms;

    std::map<Deferredcaster*, DeferredcastData> _deferredcastData;
    DeferredcasterProgObjMap _deferredcastPrograms;

    std::unique_ptr<opengl::ProgramObject> _hdrFilteringProgram;
    std::unique_ptr<opengl::ProgramObject> _tmoProgram;
    std::unique_ptr<opengl::ProgramObject> _fxaaProgram;
    std::unique_ptr<opengl::ProgramObject> _downscaledVolumeProgram;

    UniformCache(hdrFeedingTexture, blackoutFactor, blackoutColor, hasBlackoutTexture,
        blackoutTexture, blackoutTextureFactor, hdrExposure, gamma, hue, saturation,
        value, viewport, resolution) _hdrUniformCache;
    UniformCache(renderedTexture, inverseScreenSize, viewport,
        resolution) _fxaaUniformCache;
    UniformCache(downscaledRenderedVolume, downscaledRenderedVolumeDepth, viewport,
        resolution) _writeDownscaledVolumeUniformCache;

    GLint _defaultFBO = 0;
    GLuint _vao = 0;
    GLuint _vbo = 0;
    /// Uniform buffer with the view-space near distance of the reversed depth, shared by
    /// all shaders. See shaders/depth.glsl
    GLuint _depthDataBuffer = 0;
    /// The uniform buffer binding of #_depthDataBuffer. It is created in #initialize, as
    /// the number of available bindings is only known once there is an OpenGL context
    std::unique_ptr<
        opengl::BufferBinding<opengl::bufferbinding::Buffer::Uniform>
    > _depthDataBinding;
    GLuint _exitColorTexture = 0;
    GLuint _exitDepthTexture = 0;
    GLuint _exitFramebuffer = 0;

    struct {
        GLuint colorTexture = 0;
        GLuint positionTexture = 0;
        GLuint normalTexture = 0;
        GLuint depthTexture = 0;
        GLuint framebuffer = 0;
    } _gBuffers;

    struct {
        GLuint framebuffer = 0;
        GLuint colorTexture[2] = { 0, 0 };
    } _pingPongBuffers;

    struct {
        GLuint fxaaFramebuffer = 0;
        GLuint fxaaTexture = 0;
    } _fxaaBuffers;

    struct {
        GLuint framebuffer = 0;
        GLuint colorTexture = 0;
        GLuint depthbuffer = 0;
        float currentDownscaleFactor  = 1.f;
    } _downscaleVolumeRendering;

    std::map<std::string, ShadowInfo> _shadowMaps;

    unsigned int _pingPongIndex = 0u;

    bool _dirtyDeferredcastData = false;
    bool _dirtyRaycastData = false;
    bool _dirtyResolution = false;

    glm::ivec2 _resolution = glm::ivec2(0);
    int _nAaSamples = 1;
    bool _enableFXAA = true;
    bool _disableHDR = false;

    float _hdrExposure = 3.7f;
    float _gamma = 0.95f;
    float _hue = 1.f;
    float _saturation = 1.f;
    float _value = 1.f;

    bool _renderedDepthMapsThisFrame = false;

    Dictionary _rendererData;
};

} // namespace openspace

#endif // __OPENSPACE_CORE___FRAMEBUFFERRENDERER___H__
