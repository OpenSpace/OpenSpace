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

#include <modules/base/rendering/renderablemodel.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/io/model/modelgeometry.h>
#include <openspace/io/model/modelreader.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/framebufferobject.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/framebufferrenderer.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/lightsource.h>
#include <openspace/scene/rotation.h>
#include <openspace/scene/scale.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/translation.h>
#include <openspace/scripting/lualibrary.h>
#include <openspace/scripting/scriptengine.h>
#include <openspace/util/distanceconversion.h>
#include <openspace/util/spicemanager.h>
#include <openspace/util/time.h>
#include <openspace/util/timeconversion.h>
#include <openspace/util/timemanager.h>
#include <openspace/util/updatestructures.h>
#include <array>
#include <cmath>
#include <cstdlib>
#include <filesystem>
#include <limits>
#include <optional>
#include <utility>
#include <variant>

#include "renderablemodel_lua.inl"

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableModel";
    constexpr std::string_view ProgramName = "ModelProgram";

    constexpr int DefaultBlending = 0;
    constexpr int AdditiveBlending = 1;
    constexpr int PointsAndLinesBlending = 2;
    constexpr int PolygonBlending = 3;
    constexpr int ColorAddingBlending = 4;

    constexpr glm::vec4 PosBufferClearVal = glm::vec4(1e32, 1e32, 1e32, 1.f);

    constexpr PropertyOwner::PropertyOwnerInfo CustomNodeTransformsInfo = {
        .identifier = "CustomNodeTransforms",
        .name = "Custom Node Transforms",
        .description = "Custom transformations for internal model nodes."
    };

    constexpr PropertyOwner::PropertyOwnerInfo CustomNodeTransformInfo = {
        .identifier = "CustomNodeTransform",
        .name = "Custom Node Transform",
        .description = "Custom transformation for an internal model node."
    };

    constexpr BoolPropertyInfo AnimationEnabledInfo = {
        .identifier = "Enabled",
        .name = "Animation enabled",
        .description = "Enable or disable the animation for the model if it has any.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr OptionPropertyInfo AnimationPlaybackModeInfo = {
        .identifier = "PlaybackMode",
        .name = "Playback mode",
        .description = "Controls how the model animation is played back.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0
        }
    };

    constexpr StringPropertyInfo AnimationStartTimeInfo = {
        .identifier = "StartTime",
        .name = "Start time",
        .description = "The date and time at which the model animation starts, in a "
            "SPICE-compatible date format, such as 'YYYY MM DD hh:mm:ss' or "
            "'YYYY-MM-DDThh:mm:ss'.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo SetAnimationStartTimeToCurrentTimeInfo = {
        .identifier = "SetStartTimeToCurrentTime",
        .name = "Set start time to current time",
        .description = "Sets the animation start time to the current simulation time.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo JumpToAnimationStartTimeInfo = {
        .identifier = "JumpToStartTime",
        .name = "Jump to start time",
        .description = "Jumps to the animation start time.",
        .visibility = Visibility::User
    };

    constexpr DoublePropertyInfo AnimationTimeScaleInfo = {
        .identifier = "TimeScale",
        .name = "Animation time scale",
        .description = "Scales the animation time relative to simulation time.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.0
        }
    };

    constexpr FloatPropertyInfo AmbientIntensityInfo = {
        .identifier = "AmbientIntensity",
        .name = "Ambient intensity",
        .description = "A multiplier for ambient lighting.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.2f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo DiffuseIntensityInfo = {
        .identifier = "DiffuseIntensity",
        .name = "Diffuse intensity",
        .description = "A multiplier for diffuse lighting.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo SpecularIntensityInfo = {
        .identifier = "SpecularIntensity",
        .name = "Specular intensity",
        .description = "A multiplier for specular lighting.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo SpecularPowerInfo = {
        .identifier = "SpecularPower",
        .name = "Specular Power",
        .description = "Power factor for specular component, higher value gives narrower "
            "specularity.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 100.f,
            .minMax = { 0.5f, 1000.f }
        }
    };

    constexpr BoolPropertyInfo ShadingInfo = {
        .identifier = "PerformShading",
        .name = "Perform shading",
        .description = "Determines whether shading should be applied to this model, "
            "based on the provided list of light sources. If false, the model will be "
            "fully illuminated.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo EnableFaceCullingInfo = {
        .identifier = "EnableFaceCulling",
        .name = "Enable face culling",
        .description = "If enabled, all parts of the model that are facing away from the "
            "camera will automatically be removed.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr DMat4PropertyInfo ModelTransformInfo = {
        .identifier = "ModelTransform",
        .name = "Model transform",
        .description = "An extra model transform matrix that is applied to the model "
            "before all other transformations are applied.",
        .visibility = Visibility::Developer,
        .defaults = {
            .value = glm::dmat4(1.0),
            .minMax = { createFillMat4x4(-1.0), createFillMat4x4(1.0) }
        }
    };

    constexpr Vec3PropertyInfo PivotInfo = {
        .identifier = "Pivot",
        .name = "Pivot",
        .description = "A vector that moves the place of origin for the model.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr DoublePropertyInfo ModelScaleInfo = {
        .identifier = "ModelScale",
        .name = "Model scale",
        .description = "The scale of the model. If a numeric value is provided in the "
            "asset file, the scale will be that exact value. If instead a unit name is "
            "provided, this is the value that that name represents. For example "
            "'Centimeter' becomes 0.01.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 1.0,
            .minMax = { std::numeric_limits<double>::epsilon(), 4e+27 },
            .exponent = 20.f
        }
    };

    constexpr Vec3PropertyInfo RotationVecInfo = {
        .identifier = "RotationVector",
        .name = "Rotation vector",
        .description = "A rotation vector with Euler angles, specified in degrees.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(0.f), glm::vec3(360.f) }
        }
    };

    constexpr BoolPropertyInfo EnableDepthTestInfo = {
        .identifier = "EnableDepthTest",
        .name = "Enable depth test",
        .description = "If true, depth testing is enabled for the model. This means that "
            "parts of the model that are occluded by other parts will not be rendered. "
            "If disabled, the depth of the model part will not be taken into account in "
            "rendering and some parts that should be hidden behind a model might be "
            "rendered in front.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo RenderWireframeInfo = {
        .identifier = "RenderWireframe",
        .name = "Enable Wireframe Rendering",
        .description = "Enable Wireframe rendering for the Model.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    constexpr OptionPropertyInfo BlendingOptionInfo = {
        .identifier = "BlendingOption",
        .name = "Blending options",
        .description = "Controls the blending function used to calculate the colors of "
            "the model with respect to the opacity.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr Vec4PropertyInfo OverrideColorInfo = {
        .identifier = "OverrideColor",
        .name = "Override color",
        .description = "The single color to use for entire model (RGBA).",
        .visibility = Visibility::AdvancedUser,
        .isEnablable = IsEnablable::Yes,
        .defaults = {
            .value = glm::vec4(1.f),
            .minMax = { glm::vec4(0.f), glm::vec4(1.f) }
        }
    };

    // Renders a 3D model. The provided model may contain textures and animations and is
    // affected by the optionally-provided light sources. Each model's scale can be
    // adapted by the `ModelScale` and `InvertModelScale` parameters to account for
    // discrepancies in the units that a model was created in. See the Documentation
    // page "Scaling of models" for more detailed information.
    //
    // Limitation: At the time, only animations of the "Keyframe" type are supported. See
    // each specific model format to see if it supports that type of animation.
    struct [[codegen::Dictionary(RenderableModel)]] Parameters {
        // The file or files that should be loaded in this RenderableModel. Most common
        // model formats, such as .obj, .fbx, or .gltf. For a full list of supported file
        // formats, see https://github.com/assimp/assimp/blob/master/doc/Fileformats.md
        std::filesystem::path geometryFile;

        // The scale of the model. For example, if the model is in centimeters then
        // `ModelScale = 'Centimeter'` or `ModelScale = 0.01`. The value that this needs
        // to be in order for the model to be in the correct scale relative to the rest of
        // OpenSpace can be tricky to find. Essentially, it depends on the model software
        // that the model was created with and the original intention of the modeler.
        std::optional<std::variant<std::string, double>> modelScale;

        // By default the given `ModelScale` is used to scale down the model. By setting
        // this setting to true the scaling is inverted to that the model is instead
        // scaled up with the given `ModelScale`.
        std::optional<bool> invertModelScale;

        // Set if invisible parts (parts with no textures or materials) of the model
        // should be forced to render or not.
        std::optional<bool> forceRenderInvisible;

        struct Animation {
            std::optional<bool> enabled [[codegen::Info(AnimationEnabledInfo)]];

            std::optional<std::string> startTime
                [[codegen::datetime(), codegen::Info(AnimationStartTimeInfo)]];

            // The time scale for the animation relative to seconds. For example, if the
            // animation is in milliseconds then `AnimationTimeScale = 0.001` or
            // `AnimationTimeScale = \"Millisecond\"`.
            std::optional<std::variant<std::string, float>> timeScale;

            enum class PlaybackMode {
                Once,
                LoopFromStart,
                LoopInfinitely,
                BounceFromStart,
                BounceInfinitely
            };

            // The mode of how the animation should be played back. Default is that the
            // animation is played back once at the start time.
            std::optional<PlaybackMode> playbackMode;
        };
        // Settings related to the animation of the model. If the model does not have any
        // animation then thesse settings have no effect.
        std::optional<Animation> animation;

        std::optional<float> ambientIntensity [[codegen::Info(AmbientIntensityInfo)]];

        std::optional<float> diffuseIntensity [[codegen::Info(DiffuseIntensityInfo)]];

        std::optional<float> specularIntensity [[codegen::Info(SpecularIntensityInfo)]];

        std::optional<float> specularPower [[codegen::Info(SpecularPowerInfo)]];

        std::optional<bool> performShading [[codegen::Info(ShadingInfo)]];

        std::optional<bool> enableFaceCulling [[codegen::Info(EnableFaceCullingInfo)]];

        std::optional<glm::dmat4x4> modelTransform [[codegen::Info(ModelTransformInfo)]];

        std::optional<glm::vec3> pivot [[codegen::Info(PivotInfo)]];

        std::optional<glm::dvec3> rotationVector [[codegen::Info(RotationVecInfo),
            codegen::inrange(glm::dvec3(-360.0), glm::dvec3(360.0))]];

        // A list of light sources that this model should accept light from.
        std::optional<std::vector<Dictionary>> lightSources
            [[codegen::reference("core_lightsource")]];

        std::optional<bool> enableDepthTest [[codegen::Info(EnableDepthTestInfo)]];

        std::optional<bool> renderWireframe [[codegen::Info(RenderWireframeInfo)]];

        enum class Blending {
            Default,
            Additive,
            PointsAndLines [[codegen::key("Points and Lines")]],
            Polygon,
            ColorAdding [[codegen::key("Color Adding")]]
        };

        std::optional<Blending> blendingOption [[codegen::Info(BlendingOptionInfo)]];

        // The path to a vertex shader program to use instead of the default shader.
        std::optional<std::filesystem::path> vertexShader;

        // The path to a fragment shader program to use instead of the default shader.
        std::optional<std::filesystem::path> fragmentShader;

        std::optional<glm::vec4> overrideColor
            [[codegen::Info(OverrideColorInfo), codegen::color()]];

        struct NodeTransform {
            // This describes a translation that is applied to an internal model node
            // identified with name and all its children. Depending on the 'Type' of the
            // translation, this can either be a static translation or a time-varying one.
            std::optional<Dictionary> translation
                [[codegen::reference("core_translation")]];

            // This describes a rotation that is applied to an internal model node
            // identified with name and all its children. Depending on the 'Type' of the
            // rotation, this can either be a static rotation or a time-varying one.
            std::optional<Dictionary> rotation [[codegen::reference("core_rotation")]];

            // This describes a scaling that is applied to an internal model node
            // identified with name and all its children. Depending on the 'Type' of the
            // scaling, this can either be a static scaling or a time-varying one.
            std::optional<Dictionary> scale [[codegen::reference("core_scale")]];
        };

        // A map of custom transformations to apply to internal model nodes. The keys of
        // the map are the names of the internal model nodes that the respective
        // transformation should be applied to. The value is the transformation itself,
        // which can be a translation, rotation, and/or scaling.
        std::optional<std::map<std::string, NodeTransform>> customTransforms;

        // Whether the custom transformations should replace any existing transformation
        // of the affected internal model node or not. If `true` then the custom
        // transformation will replace any internal transformation. If `false` then the
        // custom transformation will be applied on top of any existing transformations.
        std::optional<bool> replaceWithCustomNodeTransforms;
    };
} // namespace
#include "renderablemodel_codegen.cpp"

namespace openspace {

Documentation RenderableModel::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_model",
        Renderable::Documentation(),
        Shadower::Documentation()
    );
}

RenderableModel::Animation::Animation(const Dictionary& dictionary)
    : PropertyOwner({ "Animation", "Animation" }) // TODO: Docs
    , enabled(AnimationEnabledInfo)
    , playbackMode(AnimationPlaybackModeInfo)
    , jumpToStartTime(JumpToAnimationStartTimeInfo)
    , startTime(AnimationStartTimeInfo)
    , setStartTimeToCurrentTime(SetAnimationStartTimeToCurrentTimeInfo)
    , timeScale(AnimationTimeScaleInfo)
{
    const Parameters fullParameters = codegen::bake<Parameters>(dictionary);

    addProperty(enabled);

    playbackMode.addOption(static_cast<int>(AnimationMode::Once), "Once");
    playbackMode.addOption(
        static_cast<int>(AnimationMode::LoopFromStart),
        "Loop From Start"
    );
    playbackMode.addOption(
        static_cast<int>(AnimationMode::LoopInfinitely),
        "Loop Infinitely"
    );
    playbackMode.addOption(
        static_cast<int>(AnimationMode::BounceFromStart),
        "Bounce From Start"
    );
    playbackMode.addOption(
        static_cast<int>(AnimationMode::BounceInfinitely),
        "Bounce Infinitely"
    );
    addProperty(playbackMode);


    jumpToStartTime.onChange([this]() {
        if (startTime.value().empty()) {
            LWARNING("Cannot jump to the animation start time: No start time is set");
            return;
        }
        global::timeManager->setTimeNextFrame(Time(startTime.value()));
    });
    jumpToStartTime.setReadOnly(startTime.value().empty());
    addProperty(jumpToStartTime);

    startTime.onChange([this]() {
        const std::string newStartTime = startTime.value();
        if (newStartTime == _previousStartTime) {
            return;
        }

        if (newStartTime.empty()) {
            LWARNING("Animation requires a start time");
            startTime = _previousStartTime;
            return;
        }

        try {
            Time::convertTime(newStartTime);
        }
        catch (const SpiceManager::SpiceException& e) {
            LWARNING(std::format("Invalid animation start time: {}", e.what()));
            startTime = _previousStartTime;
            return;
        }

        _previousStartTime = newStartTime;
        jumpToStartTime.setReadOnly(false);
    });
    addProperty(startTime);

    setStartTimeToCurrentTime.onChange([this]() {
        // Set using a script, so it shows up in the script log for the user to look at
        global::scriptEngine->queueScript(std::format(
            "openspace.setPropertyValueSingle('{}', '{}')",
            startTime.uri(),
            global::timeManager->time().ISO8601()
        ));
    });
    addProperty(setStartTimeToCurrentTime);

    addProperty(timeScale);

        if (fullParameters.animation.has_value()) {
        const Parameters::Animation& p = *fullParameters.animation;
        enabled = p.enabled.value_or(enabled);
        startTime = p.startTime.value_or(startTime.value());

        if (p.timeScale.has_value()) {
            if (std::holds_alternative<float>(*p.timeScale)) {
                timeScale = std::get<float>(*p.timeScale);
            }
            else if (std::holds_alternative<std::string>(*p.timeScale)) {
                const std::string stringUnit = std::get<std::string>(*p.timeScale);

                if (isValidTimeUnitName(stringUnit)) {
                    TimeUnit timeUnit = timeUnitFromString(stringUnit);
                    timeScale = convertTime(1.0, timeUnit, TimeUnit::Second);
                }
                else {
                    LERROR(std::format(
                        "The given unit name '{}' does not match any currently supported "
                        "unit names", stringUnit
                    ));
                    timeScale = 1.0;
                }
            }
            else {
                throw MissingCaseException();
            }
        }

        if (p.playbackMode.has_value()) {
            switch (*p.playbackMode) {
            case Parameters::Animation::PlaybackMode::LoopFromStart:
                playbackMode = static_cast<int>(AnimationMode::LoopFromStart);
                break;
            case Parameters::Animation::PlaybackMode::LoopInfinitely:
                playbackMode = static_cast<int>(AnimationMode::LoopInfinitely);
                break;
            case Parameters::Animation::PlaybackMode::BounceFromStart:
                playbackMode = static_cast<int>(AnimationMode::BounceFromStart);
                break;
            case Parameters::Animation::PlaybackMode::BounceInfinitely:
                playbackMode = static_cast<int>(AnimationMode::BounceInfinitely);
                break;
            case Parameters::Animation::PlaybackMode::Once:
                playbackMode = static_cast<int>(AnimationMode::Once);
                break;
            }
        }
    }

    _previousStartTime = startTime.value();
}

RenderableModel::RenderableModel(const Dictionary& dictionary)
    : Renderable(dictionary, { .automaticallyUpdateRenderBin = false })
    , Shadower(dictionary)
    , _animation(dictionary)
    , _ambientIntensity(AmbientIntensityInfo)
    , _diffuseIntensity(DiffuseIntensityInfo)
    , _specularIntensity(SpecularIntensityInfo)
    , _specularPower(SpecularPowerInfo)
    , _performShading(ShadingInfo)
    , _enableFaceCulling(EnableFaceCullingInfo)
    , _modelTransform(ModelTransformInfo)
    , _pivot(PivotInfo)
    , _modelScale(ModelScaleInfo)
    , _rotationVec(RotationVecInfo)
    , _enableDepthTest(EnableDepthTestInfo)
    , _blendingFuncOption(BlendingOptionInfo)
    , _renderWireframe(RenderWireframeInfo)
    , _overrideColor(OverrideColorInfo)
    , _lightSourcePropertyOwner({ "LightSources", "Light Sources" })
    , _customNodeTransformsOwner(CustomNodeTransformsInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _animation.timeScale.onChange([this]() {
        if (_geometry && _geometry->hasAnimation()) {
            _geometry->setTimeScale(
                static_cast<float>(_animation.timeScale.value())
            );
        }
    });

    addProperty(Fadeable::_opacity);

    _forceRenderInvisible = p.forceRenderInvisible.value_or(_forceRenderInvisible);
    if (p.forceRenderInvisible.has_value() && !_forceRenderInvisible) {
        // Asset file have specifically said to not render invisible parts, do not notify
        // in the log if invisible parts are detected and dropped
        _notifyInvisibleDropped = false;
    }

    _file = p.geometryFile;
    if (!std::filesystem::exists(_file)) {
        throw RuntimeError(std::format("Cannot find model file '{}'", _file));
    }

    _invertModelScale = p.invertModelScale.value_or(_invertModelScale);

    if (p.modelScale.has_value()) {
        if (std::holds_alternative<std::string>(*p.modelScale)) {
            const std::string stringUnit = std::get<std::string>(*p.modelScale);

            // Find matching unit name in list of supported unit names
            if (isValidDistanceUnitName(stringUnit)) {
                DistanceUnit distanceUnit = distanceUnitFromString(stringUnit);
                _modelScale = toMeter(distanceUnit);
            }
            else {
                LERROR(std::format(
                    "The given unit name '{}' does not match any currently supported "
                    "unit names", stringUnit
                ));
                _modelScale = 1.0;
            }
        }
        else if (std::holds_alternative<double>(*p.modelScale)) {
            _modelScale = std::get<double>(*p.modelScale);
        }
        else {
            throw MissingCaseException();
        }

        if (_invertModelScale) {
            _modelScale = 1.0 / _modelScale;
        }
    }

    _modelTransform = p.modelTransform.value_or(_modelTransform);
    _pivot = p.pivot.value_or(_pivot);

    _ambientIntensity = p.ambientIntensity.value_or(_ambientIntensity);
    _diffuseIntensity = p.diffuseIntensity.value_or(_diffuseIntensity);
    _specularIntensity = p.specularIntensity.value_or(_specularIntensity);
    _specularPower = p.specularPower.value_or(_specularPower);
    _performShading = p.performShading.value_or(_performShading);
    _enableDepthTest = p.enableDepthTest.value_or(_enableDepthTest);
    _enableFaceCulling = p.enableFaceCulling.value_or(_enableFaceCulling);
    _renderWireframe = p.renderWireframe.value_or(_renderWireframe);

    _vertexShaderPath = p.vertexShader.value_or(_vertexShaderPath);
    _fragmentShaderPath = p.fragmentShader.value_or(_fragmentShaderPath);

    if (p.lightSources.has_value()) {
        const std::vector<Dictionary> lightsources = *p.lightSources;

        for (const Dictionary& lsDictionary : lightsources) {
            std::unique_ptr<LightSource> lightSource =
                LightSource::createFromDictionary(lsDictionary);
            _lightSourcePropertyOwner.addPropertySubOwner(lightSource.get());
            _lightSources.push_back(std::move(lightSource));
        }
    }

    _overrideColor = p.overrideColor.value_or(_overrideColor);

    addPropertySubOwner(_lightSourcePropertyOwner);
    addProperty(_ambientIntensity);
    addProperty(_diffuseIntensity);
    addProperty(_specularIntensity);
    addProperty(_specularPower);
    addProperty(_performShading);
    addProperty(_enableFaceCulling);
    addProperty(_enableDepthTest);
    addProperty(_renderWireframe);
    addProperty(_castShadow);
    addProperty(_frustumSize);
    addProperty(_modelTransform);
    addProperty(_pivot);
    addProperty(_rotationVec);
    _overrideColor.setViewOption(Property::ViewOptions::Color);
    addProperty(_overrideColor);

    addProperty(_modelScale);

    _modelScale.onChange([this]() {
        if (!_geometry) {
            LWARNING(std::format(
                "Cannot set scale for model '{}': Not loaded yet", _file
            ));
            return;
        }

        setBoundingSphere(_geometry->boundingRadius() * _modelScale);

        // Set Interaction sphere size to be 10% of the bounding sphere
        setInteractionSphere(boundingSphere() * 0.1);

        if (!_hasFrustumSize) {
            const double bounds = _geometry->boundingRadius();
            PropertyOwner* pOwner = owner();
            if (dynamic_cast<SceneGraphNode*>(pOwner)) {
                const double scale = _modelScale * glm::compMax(parent()->scale());
                // The *2 is a fudge-factor to make the shadowing work for most cases
                const float r = static_cast<float>(bounds * scale * 2.f);
                _frustumSize = r;
                _frustumSize.setMinValue(r * 0.1f);
                _frustumSize.setMaxValue(r * 3.f);
            }
        }
    });

    _rotationVec.onChange([this]() {
        _modelTransform = glm::mat4_cast(glm::quat(glm::radians(_rotationVec.value())));
    });

    addPropertySubOwner(_animation);

    _animation.enabled.onChange([this]() {
        if (!_modelHasAnimation) {
            LWARNING(std::format(
                "Cannot enable animation for model '{}': It does not have any", _file
            ));
        }
        else if (_animation.enabled && _animation.startTime.value().empty()) {
            LWARNING(std::format(
                "Cannot enable animation for model '{}': It does not have a start time",
                _file
            ));
            _animation.enabled = false;
        }
        else {
            if (!_geometry) {
                LWARNING(std::format(
                    "Cannot enable animation for model '{}': Not loaded yet", _file
                ));
                return;
            }
            _geometry->enableAnimation(_animation.enabled);
        }
    });

    _castShadow.onChange([this]() {
        if (_castShadow) {
            createDepthMapResources();
        }
        else {
            releaseDepthMapResources();
        }
    });

    if (p.rotationVector.has_value()) {
        _rotationVec = *p.rotationVector;
    }

    _blendingFuncOption.addOption(DefaultBlending, "Default");
    _blendingFuncOption.addOption(AdditiveBlending, "Additive");
    _blendingFuncOption.addOption(PolygonBlending, "Polygon");
    _blendingFuncOption.addOption(ColorAddingBlending, "Color Adding");

    addProperty(_blendingFuncOption);

    if (p.blendingOption.has_value()) {
        const Parameters::Blending blending = *p.blendingOption;
        switch (blending) {
            case Parameters::Blending::Default:
                _blendingFuncOption = DefaultBlending;
                break;
            case Parameters::Blending::Additive:
                _blendingFuncOption = AdditiveBlending;
                break;
            case Parameters::Blending::PointsAndLines:
                _blendingFuncOption = PointsAndLinesBlending;
                break;
            case Parameters::Blending::Polygon:
                _blendingFuncOption = PolygonBlending;
                break;
            case Parameters::Blending::ColorAdding:
                _blendingFuncOption = ColorAddingBlending;
                break;
        }
    };

    _originalRenderBin = renderBin();

    _replaceWithCustomNodeTransforms =
        p.replaceWithCustomNodeTransforms.value_or(_replaceWithCustomNodeTransforms);

    if (p.customTransforms.has_value()) {
        for (const auto& [nodeName, nodeTransform] : *p.customTransforms) {
            std::string cleanNodeName = makeIdentifier(nodeName);

            _nodeTransformOwners.push_back(PropertyOwner(CustomNodeTransformInfo));
            _nodeTransformOwners.back().setIdentifier(cleanNodeName);
            _nodeTransformOwners.back().setGuiName(nodeName);

            _customNodeTransforms.insert({ nodeName, NodeTransform() });

            if (nodeTransform.translation.has_value()) {
                _customNodeTransforms[nodeName].translation =
                    Translation::createFromDictionary(*nodeTransform.translation);

                LDEBUG(std::format(
                    "Applied custom translation on node '{}' for model '{}'",
                    nodeName, _file
                ));
            }
            else {
                Dictionary translation;
                translation.setValue("Type", std::string("StaticTranslation"));
                translation.setValue("Position", glm::dvec3(0.0));
                _customNodeTransforms[nodeName].translation =
                    Translation::createFromDictionary(translation);
            }

            if (nodeTransform.rotation.has_value()) {
                _customNodeTransforms[nodeName].rotation = Rotation::createFromDictionary(
                    *nodeTransform.rotation
                );

                LDEBUG(std::format(
                    "Applied custom rotation on node '{}' for model '{}'",
                    nodeName, _file
                ));
            }
            else {
                Dictionary rotation;
                rotation.setValue("Type", std::string("StaticRotation"));
                rotation.setValue("Rotation", glm::dvec3(0.0));
                _customNodeTransforms[nodeName].rotation =
                    Rotation::createFromDictionary(rotation);
            }

            if (nodeTransform.scale.has_value()) {
                _customNodeTransforms[nodeName].scale =
                    Scale::createFromDictionary(*nodeTransform.scale);

                LDEBUG(std::format(
                    "Applied custom scale on node '{}' for model '{}'",
                    nodeName, _file
                ));
            }
            else {
                Dictionary scale;
                scale.setValue("Type", std::string("StaticScale"));
                scale.setValue("Scale", 1.0);
                _customNodeTransforms[nodeName].scale =
                    Scale::createFromDictionary(scale);
            }

            _nodeTransformOwners.back().addPropertySubOwner(
                _customNodeTransforms[nodeName].translation.get()
            );
            _nodeTransformOwners.back().addPropertySubOwner(
                _customNodeTransforms[nodeName].rotation.get()
            );
            _nodeTransformOwners.back().addPropertySubOwner(
                _customNodeTransforms[nodeName].scale.get()
            );

            _customNodeTransformsOwner.addPropertySubOwner(_nodeTransformOwners.back());
        }
        addPropertySubOwner(_customNodeTransformsOwner);
    }
}

void RenderableModel::initialize() {
    ZoneScoped;

    for (const auto& [nodeName, nodeTransform] : _customNodeTransforms) {
        if (nodeTransform.translation) {
            nodeTransform.translation->initialize();
        }
        if (nodeTransform.rotation) {
            nodeTransform.rotation->initialize();
        }
        if (nodeTransform.scale) {
            nodeTransform.scale->initialize();
        }
    }

    for (const std::unique_ptr<LightSource>& ls : _lightSources) {
        ls->initialize();
    }
}

void RenderableModel::initializeGL() {
    ZoneScoped;

    // Load model
    _geometry = io::ModelReader::ref().loadModel(
        _file,
        io::ModelReader::ForceRenderInvisible(_forceRenderInvisible),
        io::ModelReader::NotifyInvisibleDropped(_notifyInvisibleDropped)
    );
    _modelHasAnimation = _geometry->hasAnimation();
    _geometry->setReplaceWithCustomTransforms(_replaceWithCustomNodeTransforms);

    // @TODO (abock, 2023-06-03) Leaving this here to address issue #2731. The
    // _modelHasAnimation has not been set to true in the constructor causing the
    // `enableAnimation` function not to be called
    if (_animation.enabled) {
        _geometry->enableAnimation(true);
    }

    if (!_modelHasAnimation) {
        if (!_animation.startTime.value().empty()) {
            LWARNING(std::format(
                "Animation start time given to model '{}' without animation", _file
            ));
        }

        if (_animation.enabled) {
            LWARNING(std::format(
                "Cannot enable animation for model '{}': It does not have any", _file
            ));
            _animation.enabled = false;
        }

        removePropertySubOwner(_animation);
    }
    else {
        if (_animation.enabled && _animation.startTime.value().empty()) {
            LWARNING(std::format(
                "Cannot enable animation for model '{}': It does not have a start time",
                _file
            ));
        }
        else if (!_animation.enabled) {
            LINFO(std::format(
                "Model '{}' with deactivated animation was found. The animation can be "
                "activated by entering a start time in the asset file", _file
            ));
        }

        // Set animation settings
        _geometry->setTimeScale(
            static_cast<float>(_animation.timeScale.value())
        );
    }

    // Initialize shaders
    std::string program = std::string(ProgramName);
    if (!_vertexShaderPath.empty()) {
        program += "|vs=" + _vertexShaderPath.string();
    }
    if (!_fragmentShaderPath.empty()) {
        program += "|fs=" + _fragmentShaderPath.string();
    }
    _program = BaseModule::ProgramObjectManager.request(
        program,
        [this, program]() -> std::unique_ptr<opengl::ProgramObject> {
            const std::filesystem::path vs =
                _vertexShaderPath.empty() ?
                absPath("${MODULE_BASE}/shaders/model_vs.glsl") :
                _vertexShaderPath;
            const std::filesystem::path fs =
                _fragmentShaderPath.empty() ?
                absPath("${MODULE_BASE}/shaders/model_fs.glsl") :
                _fragmentShaderPath;

            return global::renderEngine->buildRenderProgram(program, vs, fs);
        }
    );
    // We don't really know what kind of shader the user provides us with, so we can't
    // make the assumption that we are going to use all uniforms
    _program->setIgnoreUniformLocationError(
        opengl::ProgramObject::IgnoreError::Yes
    );

    opengl::updateUniformLocations(*_program, _uniformCache);

    _quadProgram = BaseModule::ProgramObjectManager.request(
        "ModelOpacityProgram",
        [&]() -> std::unique_ptr<opengl::ProgramObject> {
            const std::filesystem::path vs =
                absPath("${MODULE_BASE}/shaders/modelopacity_vs.glsl");
            const std::filesystem::path fs =
                absPath("${MODULE_BASE}/shaders/modelopacity_fs.glsl");

            return global::renderEngine->buildRenderProgram(
                "ModelOpacityProgram",
                vs,
                fs
            );
        }
    );
    opengl::updateUniformLocations(*_quadProgram, _uniformOpacityCache);

    // Screen quad VAO
    glCreateBuffers(1, &_vbo);
    struct Vertex {
        float x;
        float y;
        float s;
        float t;
    };
    constexpr std::array<Vertex, 6> QuadVtx = {
        Vertex{ -1.f, -1.f,  0.f,  0.f },
        Vertex{  1.f,  1.f,  1.f,  1.f },
        Vertex{ -1.f,  1.f,  0.f,  1.f },
        Vertex{ -1.f, -1.f,  0.f,  0.f },
        Vertex{  1.f, -1.f,  1.f,  0.f },
        Vertex{  1.f,  1.f,  1.f,  1.f }
    };
    glNamedBufferStorage(_vbo, sizeof(QuadVtx), QuadVtx.data(), GL_NONE_BIT);

    glCreateVertexArrays(1, &_vao);
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, sizeof(Vertex));

    glEnableVertexArrayAttrib(_vao, 0);
    glVertexArrayAttribFormat(_vao, 0, 2, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 0, 0);

    glEnableVertexArrayAttrib(_vao, 1);
    glVertexArrayAttribFormat(_vao, 1, 2, GL_FLOAT, GL_FALSE, offsetof(Vertex, s));
    glVertexArrayAttribBinding(_vao, 1, 0);

    // Generate the frame buffer. The textures are attached when rendering as they are
    // owned by the FramebufferRenderer and change with the rendering resolution
    glCreateFramebuffers(1, &_framebuffer);
    glObjectLabel(GL_FRAMEBUFFER, _framebuffer, "RenderableModel Framebuffer");

    // Initialize geometry
    _geometry->initialize();
    _geometry->calculateBoundingRadius();
    setBoundingSphere(_geometry->boundingRadius() * _modelScale);

    if (!_hasFrustumSize) {
        const double bounds = _geometry->boundingRadius();
        PropertyOwner* p = owner();
        if (dynamic_cast<SceneGraphNode*>(p)) {
            const double scale = _modelScale * glm::compMax(parent()->scale());
            // The *2 is a fudge-factor to make the shadowing work for most cases
            const float r = static_cast<float>(bounds * scale * 2.f);
            _frustumSize = r;
            _frustumSize.setMinValue(r * 0.1f);
            _frustumSize.setMaxValue(r * 3.f);
        }
    }

    // Set Interaction sphere size to be 10% of the bounding sphere
    setInteractionSphere(boundingSphere() * 0.1);

    if (_castShadow) {
        createDepthMapResources();
    }
}

void RenderableModel::deinitializeGL() {
    _geometry->deinitialize();
    _geometry.reset();

    glDeleteFramebuffers(1, &_framebuffer);

    glDeleteVertexArrays(1, &_vao);
    glDeleteBuffers(1, &_vbo);

    std::string program = std::string(ProgramName);
    if (!_vertexShaderPath.empty()) {
        program += "|vs=" + _vertexShaderPath.string();
    }
    if (!_fragmentShaderPath.empty()) {
        program += "|fs=" + _fragmentShaderPath.string();
    }
    BaseModule::ProgramObjectManager.release(
        program,
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );

    BaseModule::ProgramObjectManager.release(
        "ModelOpacityProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );

    _program = nullptr;
    _quadProgram = nullptr;
    opengl::FramebufferObject::deactivate();

    if (_castShadow) {
        releaseDepthMapResources();
    }
}

void RenderableModel::createDepthMapResources() {
    _depthMapProgram = BaseModule::ProgramObjectManager.request(
        "ModelDepthMapProgram",
        [&]() -> std::unique_ptr<opengl::ProgramObject> {
            std::filesystem::path vs =
                absPath("${MODULE_BASE}/shaders/model_depth_vs.glsl");
            std::filesystem::path fs =
                absPath("${MODULE_BASE}/shaders/model_depth_fs.glsl");

            std::unique_ptr<opengl::ProgramObject> p =
                global::renderEngine->buildRenderProgram("ModelDepthMapProgram", vs, fs);
            p->setIgnoreAttributeLocationError(opengl::ProgramObject::IgnoreError::Yes);
            p->setIgnoreUniformLocationError(opengl::ProgramObject::IgnoreError::Yes);
            return p;
        }
    );
}

void RenderableModel::releaseDepthMapResources() {
    BaseModule::ProgramObjectManager.release(
        "ModelDepthMapProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
}

void RenderableModel::render(const RenderData& data, RendererTasks&) {
    const double distanceToCamera = glm::distance(
        data.camera.position(),
        data.modelTransform.translation
    );

    // This distance will be enough to render the model as one pixel if the field of view
    // is 'fov' radians and the screen resolution is 'res' pixels.
    // Formula from RenderableGlobe
    constexpr double Tfov = 0.5773502691896257;
    constexpr int Res = 2880;

    // @TODO (malej 13-APR-23): This should only use the boundingSphere function once that
    // takes the gui scale into account too for all renderables
    const double maxDistance =
        Res * boundingSphere() * glm::compMax(data.modelTransform.scale) / Tfov;

    // Don't render if model is too far away
    if (distanceToCamera >= maxDistance) {
        return;
    }

    _program->activate();

    // Model transform and view transform needs to be in double precision
    glm::dmat4 modelTransform = calcModelTransform(data);
    modelTransform = glm::translate(modelTransform, glm::dvec3(_pivot.value()));
    modelTransform *= glm::scale(_modelTransform.value(), glm::dvec3(_modelScale));
    const glm::dmat4 modelViewTransform = calcModelViewTransform(data, modelTransform);

    int nLightSources = 0;
    _lightIntensitiesBuffer.resize(_lightSources.size());
    _lightDirectionsViewSpaceBuffer.resize(_lightSources.size());
    for (const std::unique_ptr<LightSource>& lightSource : _lightSources) {
        if (!lightSource->isEnabled()) {
            continue;
        }
        _lightIntensitiesBuffer[nLightSources] = lightSource->intensity();
        _lightDirectionsViewSpaceBuffer[nLightSources] =
            lightSource->directionViewSpace(data);

        nLightSources++;
    }

    if (_uniformCache.performShading != -1) {
        _program->setUniform(_uniformCache.performShading, _performShading);
    }

    if (_performShading) {
        _program->setUniform(_uniformCache.nLightSources, nLightSources);
        _program->setUniform(_uniformCache.lightIntensities, _lightIntensitiesBuffer);
        _program->setUniform(
            _uniformCache.lightDirectionsViewSpace,
            _lightDirectionsViewSpaceBuffer
        );

        _program->setUniform(_uniformCache.ambientIntensity, _ambientIntensity);
        _program->setUniform(_uniformCache.diffuseIntensity, _diffuseIntensity);
        _program->setUniform(_uniformCache.specularIntensity, _specularIntensity);
        _program->setUniform(_uniformCache.specularPower, _specularPower);
    }

    _program->setUniform(_uniformCache.modelViewTransform, glm::mat4(modelViewTransform));

    const glm::dmat4 normalTransform = glm::transpose(glm::inverse(modelViewTransform));
    _program->setUniform(_uniformCache.normalTransform, glm::mat4(normalTransform));

    _program->setUniform(
        _uniformCache.projectionTransform,
        data.camera.projectionMatrix()
    );

    if (_enableFaceCulling) {
        glEnable(GL_CULL_FACE);
    }
    else {
        glDisable(GL_CULL_FACE);
    }

    // Configure blending
    glEnablei(GL_BLEND, 0);
    switch (_blendingFuncOption) {
        case DefaultBlending:
            glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
            break;
        case AdditiveBlending:
            glBlendFunc(GL_ONE, GL_ONE);
            break;
        case PolygonBlending:
            glBlendFunc(GL_SRC_ALPHA_SATURATE, GL_ONE);
            break;
        case ColorAddingBlending:
            glBlendFunc(GL_SRC_COLOR, GL_DST_COLOR);
            break;
    }

    if (_enableDepthTest) {
        glEnable(GL_DEPTH_TEST);
    }
    else {
        glDisable(GL_DEPTH_TEST);
    }

    // Does only really need to be set when _castShadow changes
    _program->setUniform(_uniformCache.has_shadow_depth_map, _castShadow);

    opengl::TextureUnit shadowUnit;
    if (_castShadow && _lightSource) {
        ShadowInfo sm = global::renderEngine->renderer().shadowInformation(_shadowGroup);

        _program->setUniform(_uniformCache.model, modelTransform);
        _program->setUniform(_uniformCache.light_vp, sm.viewProjectionMatrix);

        shadowUnit.bind(sm.depthMap.texture);
        _program->setUniform(_uniformCache.shadow_depth_map, shadowUnit);
    }

    _program->setUniform(_uniformCache.has_override_color, _overrideColor.isEnabled());
    if (_overrideColor.isEnabled()) {
        _program->setUniform(_uniformCache.override_color, _overrideColor);
    }

    if (!_shouldRenderTwice) {
        // Reset manual depth test
        _program->setUniform(_uniformCache.performManualDepthTest, false);

        if (hasOverrideRenderBin()) {
            // If override render bin is set then use the opacity values as normal
            _program->setUniform(_uniformCache.opacity, opacity());
        }
        else {
            // Otherwise reset to 1
            _program->setUniform(_uniformCache.opacity, 1.f);
        }

        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_LINE);
        }

        _geometry->render(*_program);

        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_FILL);
        }
    }
    else {
        // Prepare framebuffer
        const GLint defaultFBO = opengl::FramebufferObject::getActiveObject();

        // The textures are re-attached every frame as the first one is the currently not
        // used Ping-Pong texture in the FramebufferRenderer and all of them are recreated
        // when the rendering resolution changes
        const FramebufferRenderer& renderer = global::renderEngine->renderer();
        glNamedFramebufferTexture(
            _framebuffer,
            GL_COLOR_ATTACHMENT0,
            renderer.additionalColorTexture1(),
            0
        );
        glNamedFramebufferTexture(
            _framebuffer,
            GL_COLOR_ATTACHMENT1,
            renderer.additionalColorTexture2(),
            0
        );
        glNamedFramebufferTexture(
            _framebuffer,
            GL_COLOR_ATTACHMENT2,
            renderer.additionalColorTexture3(),
            0
        );
        glNamedFramebufferTexture(
            _framebuffer,
            GL_DEPTH_ATTACHMENT,
            renderer.additionalDepthTexture(),
            0
        );
        const GLenum status = glCheckNamedFramebufferStatus(_framebuffer, GL_FRAMEBUFFER);
        if (status != GL_FRAMEBUFFER_COMPLETE) {
            LERROR("Framebuffer is not complete");
        }

        constexpr std::array<GLenum, 3> ColorAttachmentArray = {
           GL_COLOR_ATTACHMENT0,
           GL_COLOR_ATTACHMENT1,
           GL_COLOR_ATTACHMENT2,
        };
        glNamedFramebufferDrawBuffers(_framebuffer, 3, ColorAttachmentArray.data());

        glBindFramebuffer(GL_FRAMEBUFFER, _framebuffer);

        glClearColor(0.f, 0.f, 0.f, 0.f);
        glClear(GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT);
        glClearNamedFramebufferfv(
            _framebuffer,
            GL_COLOR,
            1,
            glm::value_ptr(PosBufferClearVal)
        );

        // Use a manual depth test to make the models aware of the rest of the scene
        _program->setUniform(_uniformCache.performManualDepthTest, _enableDepthTest);

        // Bind the G-buffer depth texture for a manual depth test towards the rest of the
        // scene
        opengl::TextureUnit gBufferDepthTextureUnit;
        gBufferDepthTextureUnit.bind(
            global::renderEngine->renderer().gBufferDepthTexture()
        );
        _program->setUniform(_uniformCache.gBufferDepthTexture, gBufferDepthTextureUnit);

        // Will also need the resolution to get a texture coordinate for the G-buffer
        // depth texture
        _program->setUniform(
            _uniformCache.resolution,
            glm::vec2(global::windowDelegate->currentDrawBufferResolution())
        );

        // Make sure opacity in first pass is always 1
        _program->setUniform(_uniformCache.opacity, 1.f);

        // Render Pass 1
        // Render all parts of the model into the new framebuffer without opacity
        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_LINE);
        }

        _geometry->render(*_program);
        _program->deactivate();

        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_FILL);
        }

        // Render pass 2
        // Render the whole model into the G-buffer with the correct opacity
        glBindFramebuffer(GL_FRAMEBUFFER, defaultFBO);

        // Screen-space quad should not be discarded due to depth test, but we still want
        // to be able to write to the depth buffer -> GL_ALWAYS
        glEnable(GL_DEPTH_TEST);
        glDepthFunc(GL_ALWAYS);

        _quadProgram->activate();

        _quadProgram->setUniform(_uniformOpacityCache.opacity, opacity());

        // Bind textures
        opengl::TextureUnit colorTextureUnit;
        colorTextureUnit.bind(global::renderEngine->renderer().additionalColorTexture1());
        _quadProgram->setUniform(_uniformOpacityCache.colorTexture, colorTextureUnit);

        opengl::TextureUnit depthTextureUnit;
        depthTextureUnit.bind(global::renderEngine->renderer().additionalDepthTexture());
        _quadProgram->setUniform(_uniformOpacityCache.depthTexture, depthTextureUnit);

        // Will also need the resolution and viewport to get a texture coordinate
        _quadProgram->setUniform(
            _uniformOpacityCache.resolution,
            glm::vec2(global::windowDelegate->currentDrawBufferResolution())
        );

        std::array<GLint, 4> vp = {};
        global::renderEngine->openglStateCache().viewport(vp.data());
        glm::ivec4 viewport = glm::ivec4(vp[0], vp[1], vp[2], vp[3]);
        _quadProgram->setUniform(
            _uniformOpacityCache.viewport,
            viewport[0],
            viewport[1],
            viewport[2],
            viewport[3]
        );

        glBindVertexArray(_vao);
        glDrawArrays(GL_TRIANGLES, 0, 6);
        _quadProgram->deactivate();
    }

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
}

void RenderableModel::update(const UpdateData& data) {
    if (_program->isDirty()) [[unlikely]] {
        _program->rebuildFromFile();
        opengl::updateUniformLocations(*_program, _uniformCache);
    }

    if (_quadProgram->isDirty()) [[unlikely]] {
        _quadProgram->rebuildFromFile();
        opengl::updateUniformLocations(*_quadProgram, _uniformOpacityCache);
    }

    if (!hasOverrideRenderBin()) {
        // Only render two pass if the model is in any way transparent
        const float o = opacity();
        if ((o >= 0.f && o < 1.f) || _geometry->isTransparent()) {
            setRenderBin(Renderable::RenderBin::PostDeferredTransparent);
            _shouldRenderTwice = true;
        }
        else {
            setRenderBin(_originalRenderBin);
            _shouldRenderTwice = false;
        }
    }

    for (const auto& [nodeName, nodeTransform] : _customNodeTransforms) {
        glm::dmat4 translation(1.0);
        if (nodeTransform.translation) {
            nodeTransform.translation->update(data);
            translation = glm::translate(
                glm::dmat4(1.0),
                nodeTransform.translation->position()
            );
        }

        glm::dmat4 rotation(1.0);
        if (nodeTransform.rotation) {
            nodeTransform.rotation->update(data);
            rotation = glm::dmat4(nodeTransform.rotation->matrix());
        }

        glm::dmat4 scaling(1.0);
        if (nodeTransform.scale) {
            nodeTransform.scale->update(data);
            scaling = glm::scale(
                glm::dmat4(1.0),
                nodeTransform.scale->scaleValue()
            );
        }

        glm::dmat4 finalTransform = translation * rotation * scaling;

        _geometry->updateCustomNodeTransform(nodeName, finalTransform);
    }

    if (_geometry->hasAnimation() && !_animation.startTime.value().empty()) {
        double relativeTime = 0.0;
        const double now = data.time.j2000Seconds();
        const double startTime = Time::convertTime(_animation.startTime.value());
        const double duration = _geometry->animationDuration();

        // The animation works in a time range 0 to duration where 0 in the animation is
        // the given _animationStart time in OpenSpace. The time in OpenSpace then has to
        // be converted to the animation time range, so the animation knows which
        // keyframes it should interpolate between for each frame. The conversion is done
        // in different ways depending on the animation mode.
        // Explanation: s indicates start time, / indicates animation is played once
        // forwards, \ indicates animation is played once backwards, time moves to the
        // right.
        switch (static_cast<AnimationMode>(_animation.playbackMode.value())) {
            case AnimationMode::LoopFromStart:
                // Start looping from the start time
                // s//// ...
                relativeTime = std::fmod(now - startTime, duration);
                break;
            case AnimationMode::LoopInfinitely:
                // Loop both before and after the start time where the model is in the
                // initial position at the start time. std::fmod is not a true modulo
                // function, it just calculates the remainder of the division which can be
                // negative. To make it true modulo it is bumped up to positive values
                // when it is negative
                // //s// ...
                relativeTime = std::fmod(now - startTime, duration);
                if (relativeTime < 0.0) {
                    relativeTime += duration;
                }
                break;
            case AnimationMode::BounceFromStart:
                // Bounce from the start position. Bounce means to do the animation and
                // when it ends, play the animation in reverse to make sure the model goes
                // back to its initial position before starting again. Avoids a visible
                // jump from the last position to the first position when loop starts
                // again
                // s/\/\/\/\ ...
                relativeTime =
                    duration - std::abs(fmod(now - startTime, 2 * duration) - duration);
                break;
            case AnimationMode::BounceInfinitely: {
                // Bounce both before and after the start time where the model is in the
                // initial position at the start time
                // /\/\s/\/\ ...
                double modulo = fmod(now - startTime, 2 * duration);
                if (modulo < 0.0) {
                    modulo += 2 * duration;
                }
                relativeTime = duration - std::abs(modulo - duration);
                break;
            }
            case AnimationMode::Once:
                // Play animation once starting from the start time and stay at the
                // animation's last position when animation is over
                // s/
                relativeTime = now - startTime;
                if (relativeTime > duration) {
                    relativeTime = duration;
                }
                break;
        }
        _geometry->update(relativeTime);
    }
}

void RenderableModel::renderForDepthMap(const glm::dmat4& vp) const {
    _depthMapProgram->activate();

    const glm::dmat4 model =
        parent()->modelTransform() *
        glm::translate(glm::dmat4(1.0), glm::dvec3(_pivot.value())) *
        glm::scale(_modelTransform.value(), glm::dvec3(_modelScale));

    _depthMapProgram->setUniform("model", model);
    _depthMapProgram->setUniform("light_vp", vp);

    glCullFace(GL_FRONT);
    if (isEnabled()) {
        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_LINE);
        }

        _geometry->render(*_depthMapProgram, false, true);

        if (_renderWireframe) {
            glPolygonMode(GL_FRONT_AND_BACK, GL_FILL);
        }
    }
    glCullFace(GL_BACK);
}

glm::dvec3 RenderableModel::center() const {
    glm::dmat4 transform = glm::translate(glm::dmat4(1.0), glm::dvec3(_pivot.value()));
    transform *= glm::scale(_modelTransform.value(), glm::dvec3(_modelScale));
    glm::dmat4 model = parent()->modelTransform() * transform;
    return model * glm::dvec4(0.0, 0.0, 0.0, 1.0);
}

LuaLibrary RenderableModel::luaLibrary() {
    return {
        "model",
        {
            codegen::lua::PrintModelTree
        }
    };
}

} // namespace openspace
