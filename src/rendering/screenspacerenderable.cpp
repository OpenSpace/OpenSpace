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

#include <openspace/rendering/screenspacerenderable.h>

#include <openspace/camera/camera.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/texture.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/helper.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scripting/scriptengine.h>
#include <openspace/scene/scene.h>
#include <openspace/util/factorymanager.h>
#include <algorithm>
#include <cmath>
#include <format>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

namespace {
    using namespace openspace;

    constexpr BoolPropertyInfo EnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Determines whether this screen space object will be rendered or "
            "not.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr StringPropertyInfo TypeInfo = {
        .identifier = "Type",
        .name = "Type",
        .description = "The type of the screenspace renderable.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr PropertyOwner::PropertyOwnerInfo PlacementInfo = {
        .identifier = "Placement",
        .name = "Placement",
        .description = "Properties to determine where the screen space object will be "
            "placed on the screen."
    };

    constexpr BoolPropertyInfo UseRadiusAzimuthElevationInfo = {
        .identifier = "UseRadiusAzimuthElevation",
        .name = "Use radius azimuth and elevation",
        .description = "Determines whether the location of this screen space plane will "
            "be specified using radius, azimuth and elevation (if 'true') or using "
            "Cartesian coordinates. The Cartesian coordinate system is useful if a "
            "regular rendering is applied, whereas the radius azimuth elevation are most "
            "useful in a planetarium environment.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = false
        }
    };

    constexpr Vec3PropertyInfo CartesianPositionInfo = {
        .identifier = "CartesianPosition",
        .name = "Cartesian coordinates",
        .description = "Determines the position of this screen space plane in Cartesian "
            "three-dimensional coordinates (meters).",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.f, 0.f, -2.f),
            .minMax = { glm::vec3(-4.f, -4.f, -10.f), glm::vec3(4.f, 4.f, 0.f) }
        }
    };

    constexpr Vec3PropertyInfo RadiusAzimuthElevationInfo = {
        .identifier = "RadiusAzimuthElevation",
        .name = "Radius azimuth elevation",
        .description = "Determines the position of this screen space plane in a "
            "coordinate system based on radius (meters), azimuth (radians), and "
            "elevation (radians).",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(2.f, 0.f, 0.f),
            .minMax = {
                glm::vec3(0.f, -glm::pi<float>(), -glm::half_pi<float>()),
                glm::vec3(10.f, glm::pi<float>(), glm::half_pi<float>())
            }
        }
    };

    constexpr PropertyOwner::PropertyOwnerInfo BorderInfo = {
        .identifier = "Border",
        .name = "Border",
        .description = "Properties to control the look of the border surrounding the "
            "screen space object."
    };

    constexpr FloatPropertyInfo BorderWidthInfo = {
        .identifier = "Width",
        .name = "Border width",
        .description = "The width of the border.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 1000.f }
        }
    };

    constexpr Vec3PropertyInfo BorderColorInfo = {
        .identifier = "Color",
        .name = "Border color",
        .description = "The color of the border.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr BoolPropertyInfo BorderFeatherInfo = {
        .identifier = "Feather",
        .name = "Feather",
        .description = "If this value is enabled and a border width is set, the border "
            "will be rendered as a feathered border rather than a hard corner.",
        .defaults = {
            .value = false
        }
    };

    constexpr PropertyOwner::PropertyOwnerInfo StyleInfo = {
        .identifier = "Style",
        .name = "Style",
        .description = "Properties to control the visual style of the screen space "
            "object, such as gamma settings, borders, and background colors."
    };

    constexpr Vec3PropertyInfo MultiplyColorInfo = {
        .identifier = "MultiplyColor",
        .name = "Multiply color",
        .description = "If set, the plane's texture is multiplied with this color. "
            "Useful for applying a color to grayscale images.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec3(1.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr Vec4PropertyInfo BackgroundColorInfo = {
        .identifier = "BackgroundColor",
        .name = "Background color",
        .description = "A fixed color that is combined with the screen space renderable "
            "to create the final color. The actual color of the screen space renderable "
            "is alpha-blended with the background color to produce the final result.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec4(0.f),
            .minMax = { glm::vec4(0.f), glm::vec4(1.f) }
        }
    };

    constexpr FloatPropertyInfo GammaOffsetInfo = {
        .identifier = "GammaOffset",
        .name = "Gamma correction offset",
        .description = "Sets the gamma correction of the texture that is applied in "
            "addition to the global gamma value.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.f,
            .minMax = { -1.f, 10.f }
        }
    };

    constexpr BoolPropertyInfo RenderDuringBlackoutInfo = {
        .identifier = "RenderDuringBlackout",
        .name = "Render during blackout",
        .description = "If true, this screen space renderable is going to ignore the "
            "global blackout factor from the Render Engine and will always render at "
            "full opacity. If false, it will adhere to the factor and fade out like the "
            "rest of the 3D rendering.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr FloatPropertyInfo ScaleInfo = {
        .identifier = "Scale",
        .name = "Scale",
        .description = "A scale factor for the plane that can be used to increase or "
            "decrease the visual size. The default size is determined separately for "
            "each screen space renderable type and may for example be affected by the "
            "size of an image being displayed.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.25f,
            .minMax = { 0.f, 2.f }
        }
    };

    constexpr Vec3PropertyInfo LocalRotationInfo = {
        .identifier = "Rotation",
        .name = "Local rotation",
        .description = "An Euler rotation (roll, pitch, yaw) to apply to the screen "
            "space object.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(-glm::pi<float>()), glm::vec3(glm::pi<float>()) }
        }
    };

    constexpr BoolPropertyInfo FaceCameraInfo = {
        .identifier = "FaceCamera",
        .name = "Face camera",
        .description = "If enabled, the object will be rotated to face the camera "
            "position. Any local rotation is then applied after this rotation.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo GuiIsHiddenInfo = {
        .identifier = "GuiHidden",
        .name = "GUI Hidden",
        .description = "If this value is set to `true`, this ScreenSpaceRenderable will "
            "indicate to the user interface that it should not be shown.",
        .visibility = Visibility::Hidden,
        .defaults = {
            .value = false
        }
    };

    float wrap(float value, float min, float max) {
        return glm::mod(value - min, max - min) + min;
    }

    // This is the base class of all `ScreenSpaceRenderable` types, which are objects
    // that are rendered in their own coordinate system on top of the other 3D rendering.
    //
    // The coordinate system of these renderables is a custom one that has its own depth,
    // to control how the screen space objects are sorted. There are also two ways of
    // specifying the position of the object: in Cartesian coordinates using XYZ, or
    // spherical using radius, azimuth, and elevation. The latter might be more useful in
    // a planetarium context.
    //
    // Most screen space renderables are instantiated as image planes in one way or
    // another, and this base class includes some properties for setting things like
    // gamma settings, border and background colors, et cetera.
    struct [[codegen::Dictionary(ScreenSpaceRenderable)]] Parameters {
        // The type of the `ScreenSpaceRenderable` that is to be created.
        std::string type [[codegen::annotation("Must name a valid ScreenSpaceRenderable"),
            codegen::private()]];

        // The name of the `ScreenSpaceRenderable`, which will be shown in the GUI. This
        // does not have to be unique to the scene, but it is recommended to be.
        std::optional<std::string> name;

        // The unique identifier for this screen space renderable. It has to be unique
        // amongst all existing screen space nodes that have been added to the scene.
        std::optional<std::string> identifier [[codegen::identifier()]];

        std::optional<bool> enabled [[codegen::Info(EnabledInfo)]];

        std::optional<bool> renderDuringBlackout
            [[codegen::Info(RenderDuringBlackoutInfo)]];

        // The opacity of the screen space object. If 1, the object is completely opaque.
        // If 0, the object is completely transparent.
        std::optional<float> opacity [[codegen::inrange(0.f, 1.f)]];

        struct Placement {
            std::optional<bool> useRadiusAzimuthElevation
                [[codegen::Info(UseRadiusAzimuthElevationInfo)]];

            std::optional<bool> faceCamera [[codegen::Info(FaceCameraInfo)]];

            std::optional<glm::vec3> cartesianPosition
                [[codegen::Info(CartesianPositionInfo)]];

            std::optional<glm::vec3> radiusAzimuthElevation
                [[codegen::Info(RadiusAzimuthElevationInfo)]];

            std::optional<float> scale [[codegen::Info(ScaleInfo)]];

            std::optional<glm::vec3> rotation [[codegen::Info(LocalRotationInfo)]];
        };

        std::optional<Placement> placement [[codegen::Info(PlacementInfo)]];

        struct Style {
            std::optional<float> gammaOffset [[codegen::Info(GammaOffsetInfo)]];

            std::optional<glm::vec3> multiplyColor
                [[codegen::Info(MultiplyColorInfo), codegen::color()]];

            std::optional<glm::vec4> backgroundColor
                [[codegen::Info(BackgroundColorInfo), codegen::color()]];

            struct Border {
                std::optional<float> width
                    [[codegen::Info(BorderWidthInfo), codegen::greater(0.0)]];

                std::optional<glm::vec3> color
                    [[codegen::Info(BorderColorInfo), codegen::color()]];

                std::optional<bool> feather [[codegen::Info(BorderFeatherInfo)]];
            };

            std::optional<Border> border [[codegen::Info(BorderInfo)]];
        };

        std::optional<Style> style [[codegen::Info(StyleInfo)]];

        // Defines either a single or multiple tags that apply to this
        // `ScreenSpaceRenderable`, thus making it possible to address multiple, separate
        // Renderables with a single property change.
        std::optional<std::variant<std::string, std::vector<std::string>>> tag;

        std::optional<bool> hidden [[codegen::Info(GuiIsHiddenInfo)]];

        // Before the placement and style values were grouped, they were given directly
        // in the dictionary. The old keys are still read, so that an asset written for
        // an earlier version keeps its placement. A value in `Placement` or `Style`
        // takes precedence
        std::optional<bool> useRadiusAzimuthElevation [[codegen::private()]];
        std::optional<bool> faceCamera [[codegen::private()]];
        std::optional<glm::vec3> cartesianPosition [[codegen::private()]];
        std::optional<glm::vec3> radiusAzimuthElevation [[codegen::private()]];
        std::optional<float> scale [[codegen::private()]];
        std::optional<glm::vec3> rotation [[codegen::private()]];
        std::optional<float> gammaOffset [[codegen::private()]];
        std::optional<glm::vec3> multiplyColor [[codegen::private()]];
        std::optional<glm::vec4> backgroundColor [[codegen::private()]];
        std::optional<float> borderWidth [[codegen::private()]];
        std::optional<glm::vec3> borderColor [[codegen::private()]];
        std::optional<bool> borderFeather [[codegen::private()]];
    };

    // Takes the value of the old key if the new one was not given
    template <typename T>
    void useOldKey(std::optional<T>& value, const std::optional<T>& oldValue) {
        if (!value.has_value()) {
            value = oldValue;
        }
    }
} // namespace
#include "screenspacerenderable_codegen.cpp"

namespace openspace {

Documentation ScreenSpaceRenderable::Documentation() {
    return codegen::doc<Parameters>("core_screenspacerenderable");
}

std::unique_ptr<ScreenSpaceRenderable> ScreenSpaceRenderable::createFromDictionary(
                                                             const Dictionary& dictionary)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    ScreenSpaceRenderable* ssr =
        FactoryManager::ref().factory<ScreenSpaceRenderable>()->create(
            p.type,
            dictionary
        );
    ssr->_type = p.type;
    return std::unique_ptr<ScreenSpaceRenderable>(ssr);
}

std::string ScreenSpaceRenderable::makeUniqueIdentifier(std::string name) {
    std::vector<ScreenSpaceRenderable*> rs =
        global::renderEngine->screenSpaceRenderables();

    auto nameTaken = [&rs](const std::string& n) {
        const bool taken = std::ranges::any_of(
            rs,
            [&n](ScreenSpaceRenderable* r) { return r->identifier() == n; }
        );
        return taken;
    };

    const std::string baseName = name;
    int i = 1;
    while (nameTaken(name)) {
        name = std::format("{}{}", baseName, i);
        i++;
    }
    return name;
}

ScreenSpaceRenderable::ScreenSpaceRenderable(const Dictionary& dictionary)
    : PropertyOwner({ "" })
    , _enabled(EnabledInfo)
    , _renderableType(TypeInfo)
    , _placement {
        .owner = PropertyOwner(PlacementInfo),
        .useRadiusAzimuthElevation = BoolProperty(UseRadiusAzimuthElevationInfo),
        .cartesian = Vec3Property(CartesianPositionInfo),
        .rae = Vec3Property(RadiusAzimuthElevationInfo),
        .scale = FloatProperty(ScaleInfo),
        .localRotation = Vec3Property(LocalRotationInfo),
        .faceCamera = BoolProperty(FaceCameraInfo)
    }
    , _style {
        .owner = PropertyOwner(StyleInfo),
        .multiplyColor = Vec3Property(MultiplyColorInfo),
        .backgroundColor = Vec4Property(BackgroundColorInfo),
        .gammaOffset = FloatProperty(GammaOffsetInfo),
        .border = {
            .owner = PropertyOwner(BorderInfo),
            .width = FloatProperty(BorderWidthInfo),
            .color = Vec3Property(BorderColorInfo),
            .feather = BoolProperty(BorderFeatherInfo)
        }
    }
    , _renderDuringBlackout(RenderDuringBlackoutInfo)
    , _guiIsHidden(GuiIsHiddenInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.identifier.has_value()) {
        setIdentifier(*p.identifier);
    }

    if (p.name.has_value()) {
        setGuiName(*p.name);
    }

    // Type for UI
    _renderableType = p.type;
    addProperty(_renderableType);

    _enabled = p.enabled.value_or(_enabled);
    addProperty(_enabled);

    _opacity = p.opacity.value_or(_opacity);
    addProperty(Fadeable::_opacity);
    addProperty(Fadeable::_fade);

    //
    // Placement
    //
    Parameters::Placement placement = p.placement.value_or(Parameters::Placement());
    useOldKey(placement.useRadiusAzimuthElevation, p.useRadiusAzimuthElevation);
    useOldKey(placement.cartesianPosition, p.cartesianPosition);
    useOldKey(placement.radiusAzimuthElevation, p.radiusAzimuthElevation);
    useOldKey(placement.scale, p.scale);
    useOldKey(placement.rotation, p.rotation);
    useOldKey(placement.faceCamera, p.faceCamera);

    _placement.useRadiusAzimuthElevation = placement.useRadiusAzimuthElevation.value_or(
        _placement.useRadiusAzimuthElevation
    );
    _placement.useRadiusAzimuthElevation.onChange([this]() {
        if (_placement.useRadiusAzimuthElevation) {
            _placement.rae = sphericalToRae(cartesianToSpherical(_placement.cartesian));
        }
        else {
            _placement.cartesian = sphericalToCartesian(raeToSpherical(_placement.rae));
        }
    });
    _placement.owner.addProperty(_placement.useRadiusAzimuthElevation);

    _placement.cartesian = placement.cartesianPosition.value_or(_placement.cartesian);
    _placement.owner.addProperty(_placement.cartesian);

    _placement.rae = placement.radiusAzimuthElevation.value_or(_placement.rae);
    _placement.owner.addProperty(_placement.rae);

    _placement.scale = placement.scale.value_or(_placement.scale);
    _placement.owner.addProperty(_placement.scale);

    _placement.localRotation = placement.rotation.value_or(_placement.localRotation);
    _placement.owner.addProperty(_placement.localRotation);

    _placement.faceCamera = placement.faceCamera.value_or(_placement.faceCamera);
    _placement.owner.addProperty(_placement.faceCamera);

    addPropertySubOwner(_placement.owner);
    addPropertyAlias(
        "UseRadiusAzimuthElevation",
        &_placement.useRadiusAzimuthElevation
    );
    addPropertyAlias("CartesianPosition", &_placement.cartesian);
    addPropertyAlias("RadiusAzimuthElevation", &_placement.rae);
    addPropertyAlias("Scale", &_placement.scale);
    addPropertyAlias("Rotation", &_placement.localRotation);
    addPropertyAlias("FaceCamera", &_placement.faceCamera);

    //
    // Style
    //
    Parameters::Style style = p.style.value_or(Parameters::Style());
    useOldKey(style.multiplyColor, p.multiplyColor);
    useOldKey(style.backgroundColor, p.backgroundColor);
    useOldKey(style.gammaOffset, p.gammaOffset);

    _style.multiplyColor = style.multiplyColor.value_or(_style.multiplyColor);
    _style.multiplyColor.setViewOption(Property::ViewOptions::Color);
    _style.owner.addProperty(_style.multiplyColor);

    _style.backgroundColor = style.backgroundColor.value_or(_style.backgroundColor);
    _style.backgroundColor.setViewOption(Property::ViewOptions::Color);
    _style.owner.addProperty(_style.backgroundColor);

    _style.gammaOffset = style.gammaOffset.value_or(_style.gammaOffset);
    _style.owner.addProperty(_style.gammaOffset);

    Parameters::Style::Border border = style.border.value_or(
        Parameters::Style::Border()
    );
    useOldKey(border.width, p.borderWidth);
    useOldKey(border.color, p.borderColor);
    useOldKey(border.feather, p.borderFeather);

    _style.border.width = border.width.value_or(_style.border.width);
    _style.border.owner.addProperty(_style.border.width);

    _style.border.color = border.color.value_or(_style.border.color);
    _style.border.color.setViewOption(Property::ViewOptions::Color);
    _style.border.owner.addProperty(_style.border.color);

    _style.border.feather = border.feather.value_or(_style.border.feather);
    _style.border.owner.addProperty(_style.border.feather);
    _style.owner.addPropertySubOwner(_style.border.owner);

    addPropertySubOwner(_style.owner);
    addPropertyAlias("MultiplyColor", &_style.multiplyColor);
    addPropertyAlias("BackgroundColor", &_style.backgroundColor);
    addPropertyAlias("GammaOffset", &_style.gammaOffset);
    addPropertyAlias("BorderWidth", &_style.border.width);
    addPropertyAlias("BorderColor", &_style.border.color);
    addPropertyAlias("BorderFeather", &_style.border.feather);

    _renderDuringBlackout = p.renderDuringBlackout.value_or(_renderDuringBlackout);
    addProperty(_renderDuringBlackout);

    if (p.tag.has_value()) {
        if (std::holds_alternative<std::string>(*p.tag)) {
            addTag(std::get<std::string>(*p.tag));
        }
        else if (std::holds_alternative<std::vector<std::string>>(*p.tag)) {
            for (const std::string& t : std::get<std::vector<std::string>>(*p.tag)) {
                if (!t.empty()) {
                    addTag(t);
                }
            }
        }
        else {
            throw MissingCaseException();
        }
    }

    _guiIsHidden = p.hidden.value_or(_guiIsHidden);
    addProperty(_guiIsHidden);
}

ScreenSpaceRenderable::~ScreenSpaceRenderable() {}

void ScreenSpaceRenderable::initialize() {}

void ScreenSpaceRenderable::initializeGL() {
    createShaders();
}

void ScreenSpaceRenderable::deinitialize() {}

void ScreenSpaceRenderable::deinitializeGL() {
    if (_shader) {
        global::renderEngine->removeRenderProgram(_shader.get());
        _shader = nullptr;
    }
}

void ScreenSpaceRenderable::render(const RenderData& renderData) {
    ZoneScoped;

    const glm::mat4 mat =
        globalRotationMatrix() *
        translationMatrix() *
        localRotationMatrix() *
        scaleMatrix();
    draw(mat, renderData);
}

void ScreenSpaceRenderable::update() {}

bool ScreenSpaceRenderable::isEnabled() const {
    return _enabled;
}

bool ScreenSpaceRenderable::isUsingRaeCoords() const {
    return _placement.useRadiusAzimuthElevation;
}

bool ScreenSpaceRenderable::isFacingCamera() const {
    return _placement.faceCamera;
}

void ScreenSpaceRenderable::setEnabled(bool isEnabled) {
    _enabled = isEnabled;
}

float ScreenSpaceRenderable::depth() {
    return _placement.useRadiusAzimuthElevation ?
        _placement.rae.value().x :
        cartesianToSpherical(_placement.cartesian).x;
}

float ScreenSpaceRenderable::scale() const {
    return _placement.scale;
}

void ScreenSpaceRenderable::createShaders(Dictionary dict) {
    auto res = global::windowDelegate->currentDrawBufferResolution();
    Dictionary rendererData;
    rendererData.setValue(
        "fragmentRendererPath",
        std::string("${SHADERS}/framebuffer/renderframebuffer_fs.glsl")
    );
    rendererData.setValue("windowWidth", res.x);
    rendererData.setValue("windowHeight", res.y);
    rendererData.setValue(
        "hdrExposure",
        static_cast<double>(global::renderEngine->hdrExposure())
    );
    rendererData.setValue("disableHDR", true);

    dict.setValue("rendererData", rendererData);
    dict.setValue(
        "fragmentPath",
        std::string("${SHADERS}/core/screenspace_fs.glsl")
    );
    _shader = opengl::ProgramObject::Build(
        "ScreenSpaceProgram",
        absPath("${SHADERS}/core/screenspace_vs.glsl"),
        absPath("${SHADERS}/render_fs.glsl"),
        dict
    );

    opengl::updateUniformLocations(*_shader, _uniformCache);
}

glm::mat4 ScreenSpaceRenderable::scaleMatrix() {
    // To scale the plane
    const float textureRatio =
        static_cast<float>(_objectSize.y) / static_cast<float>(_objectSize.x);

    glm::mat4 scale = glm::scale(
        glm::mat4(1.f),
        glm::vec3(_placement.scale.value(), textureRatio * _placement.scale, 1.f)
    );

    return scale;
}

glm::vec2 ScreenSpaceRenderable::screenSpacePosition() {
    return glm::vec2(_placement.cartesian.value());
}

glm::vec2 ScreenSpaceRenderable::screenSpaceDimensions() {
    const float ratio =
        static_cast<float>(_objectSize.x) / static_cast<float>(_objectSize.y);
    return glm::vec2(2.f * _placement.scale * ratio, 2.f * _placement.scale);
}

glm::vec2 ScreenSpaceRenderable::upperRightCornerScreenSpace() {
    return screenSpacePosition() + (screenSpaceDimensions() / 2.0f);
}

glm::vec2 ScreenSpaceRenderable::lowerLeftCornerScreenSpace() {
    return screenSpacePosition() - (screenSpaceDimensions() / 2.0f);
}

bool ScreenSpaceRenderable::isIntersecting(const glm::vec2& coord) {
    const bool isUnderTopBorder = coord.x < upperRightCornerScreenSpace().x;
    const bool isLeftToRightBorder = coord.y < upperRightCornerScreenSpace().y;
    const bool isRightToLeftBorder = coord.x > lowerLeftCornerScreenSpace().x;
    const bool isOverBottomBorder = coord.y > lowerLeftCornerScreenSpace().y;

    return isUnderTopBorder && isLeftToRightBorder &&
           isRightToLeftBorder && isOverBottomBorder;
}

void ScreenSpaceRenderable::translate(glm::vec2 translation, glm::vec2 position) {
    const glm::mat4 translationMatrix = glm::translate(
        glm::mat4(1.f),
        glm::vec3(translation, 0.f)
    );
    const glm::vec4 origin = glm::vec4(position, _placement.cartesian.value().z, 1.f);
    _placement.cartesian = translationMatrix * origin;
}

void ScreenSpaceRenderable::setCartesianPosition(const glm::vec3& position) {
    _placement.cartesian = position;
}

void ScreenSpaceRenderable::setRaeFromCartesianPosition(const glm::vec3& position) {
    _placement.rae = cartesianToRae(position);
}

glm::vec3 ScreenSpaceRenderable::raePosition() const {
    return _placement.rae;
}

glm::mat4 ScreenSpaceRenderable::globalRotationMatrix() {
    // We do not want the screen space planes to be affected by
    // 1. The global rotation of the view applied in the render engine
    // 2. sgct's scene matrix (also called model matrix by sgct)

    const glm::mat4 inverseRotation = glm::inverse(
        global::renderEngine->globalRotation() *
        global::windowDelegate->modelMatrix()
    );

    // The rotation of all screen space renderables is adjustable in the render engine
    return global::renderEngine->screenSpaceRotation() * inverseRotation;
}

glm::mat4 ScreenSpaceRenderable::localRotationMatrix() {
    glm::mat4 rotation = glm::mat4(1.f);
    if (_placement.faceCamera) {
        const glm::vec3 translation = _placement.useRadiusAzimuthElevation ?
            sphericalToCartesian(raeToSpherical(_placement.rae)) :
            _placement.cartesian;

        rotation = glm::inverse(glm::lookAt(
            glm::vec3(0.f),
            glm::normalize(translation),
            glm::vec3(0.f, 1.f, 0.f)
        ));
    }

    const float roll = _placement.localRotation.value().x;
    const float pitch = _placement.localRotation.value().y;
    const float yaw = _placement.localRotation.value().z;
    return rotation * glm::mat4(glm::quat(glm::vec3(pitch, yaw, roll)));
}

glm::vec3 ScreenSpaceRenderable::raeToCartesian(const glm::vec3& rae) const {
    return sphericalToCartesian(raeToSpherical(rae));
}

glm::vec3 ScreenSpaceRenderable::cartesianToRae(const glm::vec3& cartesian) const {
    return sphericalToRae(cartesianToSpherical(cartesian));
}

glm::mat4 ScreenSpaceRenderable::translationMatrix() {
    const glm::vec3 translation = _placement.useRadiusAzimuthElevation ?
        sphericalToCartesian(raeToSpherical(_placement.rae)) :
        _placement.cartesian;

    return glm::translate(glm::mat4(1.f), translation);
}

void ScreenSpaceRenderable::draw(const glm::mat4& modelTransform,
                                 const RenderData& renderData,
                                 bool useAcceleratedRendering)
{
    glDisable(GL_CULL_FACE);

    _shader->activate();
    // Calculate the border from pixels to UV coordinates
    const glm::vec2 borderUV = glm::vec2(
        _style.border.width / static_cast<float>(_objectSize.x),
        _style.border.width / static_cast<float>(_objectSize.y)
    );

    _shader->setUniform(_uniformCache.color, _style.multiplyColor);
    _shader->setUniform(_uniformCache.opacity, opacity());
    _shader->setUniform(
        _uniformCache.blackoutFactor,
        _renderDuringBlackout ? 1.f : renderData.blackoutFactor
    );
    _shader->setUniform(_uniformCache.hue, renderData.hue);
    _shader->setUniform(_uniformCache.value, renderData.value);
    _shader->setUniform(_uniformCache.saturation, renderData.saturation);
    _shader->setUniform(_uniformCache.gamma, renderData.gamma + _style.gammaOffset);
    _shader->setUniform(_uniformCache.backgroundColor, _style.backgroundColor);
    _shader->setUniform(_uniformCache.borderWidth, borderUV);
    _shader->setUniform(_uniformCache.borderColor, _style.border.color);
    _shader->setUniform(_uniformCache.borderFeather, _style.border.feather);
    _shader->setUniform(_uniformCache.useAcceleratedRendering, useAcceleratedRendering);
    _shader->setUniform(
        _uniformCache.mvpMatrix,
        global::renderEngine->scene()->camera()->viewProjectionMatrix() * modelTransform
    );

    opengl::TextureUnit unit;
    bindTexture(unit);
    _shader->setUniform(_uniformCache.tex, unit);

    glBindVertexArray(rendering::vertexObjects.square.vao);
    glDrawArrays(GL_TRIANGLES, 0, 6);

    glEnable(GL_CULL_FACE);

    _shader->deactivate();
}

void ScreenSpaceRenderable::unbindTexture() {}

glm::vec3 ScreenSpaceRenderable::sanitizeSphericalCoordinates(glm::vec3 spherical) const {
    const float r = spherical.x;
    float phi = spherical.z;

    // Sanitize coordinates
    float theta = wrap(spherical.y, 0.f, glm::two_pi<float>());
    if (theta > glm::pi<float>()) {
        theta = glm::two_pi<float>() - theta;
        phi += glm::pi<float>();
    }

    return glm::vec3(r, theta, phi);
}

glm::vec3 ScreenSpaceRenderable::sphericalToCartesian(glm::vec3 spherical) const {
    // First convert to ISO convention spherical coordinates according to
    // https://en.wikipedia.org/wiki/Spherical_coordinate_system
    // (radius, theta, phi), where theta is the polar angle from the z axis,
    // and phi is the azimuth

    const glm::vec3 sanitized = sanitizeSphericalCoordinates(std::move(spherical));
    const float x = sanitized[0] * std::sin(sanitized[1]) * std::cos(sanitized[2]);
    const float y = sanitized[0] * std::sin(sanitized[1]) * std::sin(sanitized[2]);
    const float z = sanitized[0] * std::cos(sanitized[1]);

    // Now, convert rotate the coordinate system, so that z maps to y,
    // and y maps to -z. We want the pole to be in y instead of z
    return glm::vec3(x, -z, y);
}

glm::vec3 ScreenSpaceRenderable::cartesianToSpherical(const glm::vec3& cartesian) const {
    // Rotate cartesian coordinates
    const glm::vec3 rotated = glm::vec3(cartesian.x, cartesian.z, -cartesian.y);

    const float r = std::sqrt(
        std::pow(rotated.x, 2.f) + std::pow(rotated.y, 2.f) + std::pow(rotated.z, 2.f)
    );
    const float theta = std::acos(r != 0.f ? rotated.z / r : rotated.z);
    const float phi = std::atan2(rotated.y, rotated.x);
    return sanitizeSphericalCoordinates(glm::vec3(r, theta, phi));
}

glm::vec3 ScreenSpaceRenderable::raeToSpherical(const glm::vec3& rae) const {
    const float r = rae.x;

    // Polar angle, theta, is elevation + pi/2
    const float theta = rae.z + glm::half_pi<float>();

    // Azimuth in ISO spherical coordinates (phi) is angle from x, as opposed to from
    // negative y on screen
    const float phi = rae.y - glm::half_pi<float>();

    return glm::vec3(r, theta, phi);
}

glm::vec3 ScreenSpaceRenderable::sphericalToRae(const glm::vec3& spherical) const {
    const float r = spherical.x;

    // Azimuth on screen is angle from negative y, as opposed to from x.
    const float azimuth = spherical.z + glm::half_pi<float>();

    // Elevation is polar angle - pi/2
    const float elevation = wrap(
        spherical.y - glm::half_pi<float>(),
        -glm::pi<float>(),
        glm::pi<float>()
    );

    return glm::vec3(
        r,
        wrap(azimuth, -glm::pi<float>(), glm::pi<float>()),
        wrap(elevation, -glm::pi<float>(), glm::pi<float>())
    );
}

} // namespace openspace
