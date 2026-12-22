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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLEMODEL___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLEMODEL___H__

#include <openspace/rendering/renderable.h>
#include <openspace/rendering/shadowmapping.h>

#include <openspace/opengl/uniformcache.h>
#include <openspace/properties/matrix/dmat4property.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/misc/triggerproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/doubleproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/vector/vec3property.h>
#include <openspace/properties/vector/vec4property.h>
#include <memory>

namespace openspace {

namespace modelgeometry { class ModelGeometry; }
class LightSource;
struct LuaLibrary;

class RenderableModel : public Renderable, public Shadower {
public:
    explicit RenderableModel(const Dictionary& dictionary);
    ~RenderableModel() override = default;

    void initialize() override;
    void initializeGL() override;
    void deinitializeGL() override;
    void createDepthMapResources();
    void releaseDepthMapResources();

    void render(const RenderData& data, RendererTasks& rendererTask) override;
    void update(const UpdateData& data) override;

    static openspace::Documentation Documentation();
    static LuaLibrary luaLibrary();

private:
    enum class AnimationMode {
        Once = 0,
        LoopFromStart,
        LoopInfinitely,
        BounceFromStart,
        BounceInfinitely
    };

    void renderForDepthMap(const glm::dmat4& vp) const override;
    glm::dvec3 center() const override;

    std::filesystem::path _file;
    std::unique_ptr<modelgeometry::ModelGeometry> _geometry;
    bool _invertModelScale = false;
    bool _forceRenderInvisible = false;
    bool _notifyInvisibleDropped = true;
    bool _modelHasAnimation = false;

    struct Animation : public PropertyOwner {
        explicit Animation(const Dictionary& dictionary);

        AnimationMode playbackMode = AnimationMode::Once;
        double timeScale = 1.0;

        BoolProperty enabled;
        TriggerProperty jumpToStartTime;
        StringProperty startTime;
        TriggerProperty setStartTimeToCurrentTime;
    private:
        std::string _previousStartTime;
    };
    Animation _animation;

    FloatProperty _ambientIntensity;
    FloatProperty _diffuseIntensity;
    FloatProperty _specularIntensity;
    FloatProperty _specularPower;

    BoolProperty _performShading;
    BoolProperty _enableFaceCulling;
    DMat4Property _modelTransform;
    Vec3Property _pivot;
    DoubleProperty _modelScale;
    Vec3Property _rotationVec;

    BoolProperty _enableDepthTest;
    OptionProperty _blendingFuncOption;
    BoolProperty _renderWireframe;

    Vec4Property _overrideColor;

    std::filesystem::path _vertexShaderPath;
    std::filesystem::path _fragmentShaderPath;
    opengl::ProgramObject* _program = nullptr;
    UniformCache(modelViewTransform, projectionTransform, normalTransform, meshTransform,
        meshNormalTransform, ambientIntensity, diffuseIntensity, specularIntensity,
        specularPower, performShading, use_forced_color, has_texture_diffuse,
        has_texture_normal, has_texture_specular, has_color_specular, texture_diffuse,
        texture_normal, texture_specular, color_diffuse, color_specular, opacity,
        nLightSources, lightDirectionsViewSpace, lightIntensities, performManualDepthTest,
        gBufferDepthTexture, resolution, has_shadow_depth_map, model, light_vp,
        shadow_depth_map, has_override_color, override_color
    ) _uniformCache;

    std::vector<std::unique_ptr<LightSource>> _lightSources;

    // Buffers for uniform uploading
    std::vector<float> _lightIntensitiesBuffer;
    std::vector<glm::vec3> _lightDirectionsViewSpaceBuffer;

    PropertyOwner _lightSourcePropertyOwner;

    // Framebuffer and screen space quad
    GLuint _framebuffer = 0;
    GLuint _vao = 0;
    GLuint _vbo = 0;
    bool _shouldRenderTwice = false;

    /// Opacity program
    opengl::ProgramObject* _quadProgram = nullptr;
    UniformCache(opacity, colorTexture, depthTexture, viewport,
        resolution) _uniformOpacityCache;

    // Store the original RenderBin
    Renderable::RenderBin _originalRenderBin;

    opengl::ProgramObject* _depthMapProgram = nullptr;

    /**
     * Transformation defined by translation, rotation and scale.
     */
    struct NodeTransform {
        mm_unique_ptr<Translation> translation;
        mm_unique_ptr<Rotation> rotation;
        mm_unique_ptr<Scale> scale;
    };
    std::map<std::string, NodeTransform> _customNodeTransforms;
    bool _replaceWithCustomNodeTransforms = false;
    PropertyOwner _customNodeTransformsOwner;
    std::vector<PropertyOwner> _nodeTransformOwners;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLEMODEL___H__
