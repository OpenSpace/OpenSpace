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

#include <modules/base/rendering/screenspacerenderablerenderable.h>

#include <openspace/camera/camera.h>
#include <openspace/documentation/documentation.h>
#include <openspace/misc/dictionary.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/rendering/renderable.h>
#include <openspace/scene/rotation.h>
#include <openspace/scene/scale.h>
#include <openspace/scene/translation.h>
#include <openspace/util/time.h>
#include <openspace/util/updatestructures.h>
#include <limits>
#include <optional>
#include <utility>

namespace {
    using namespace openspace;

    constexpr DoublePropertyInfo TimeInfo = {
        .identifier = "Time",
        .name = "Time",
        .description = "The time (in J2000 seconds) that is used to calculate "
            "transformations and the renderable's data.",
        .defaults = {
            .value = 0.0
        }
    };

    constexpr Vec3PropertyInfo CameraPositionInfo = {
        .identifier = "CameraPosition",
        .name = "Camera position",
        .description = "Specifies the location of the virtual camera that is showing the "
            "renderable class. This position is provided in meters.",
        .defaults = {
            .value = glm::vec3(0.f, 2.f, 2.f),
            .minMax = { glm::vec3(-10.f), glm::vec3(10.f) }
        }
    };

    constexpr Vec3PropertyInfo CameraCenterInfo = {
        .identifier = "CameraCenter",
        .name = "Camera center",
        .description = "The location of the camera's focal point. The camera's view "
            "direction will always be pointing at the provided center location. This "
            "position is provided in meters.",
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(-1.f), glm::vec3(1.f) }
        }
    };

    constexpr Vec3PropertyInfo CameraUpInfo = {
        .identifier = "CameraUp",
        .name = "Camera up",
        .description = "The direction that is 'up' for the provided camera. This value "
            "does not have any units.",
        .defaults = {
            .value = glm::vec3(0.f, 1.f, 0.f),
            .minMax = { glm::vec3(-1.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo CameraFovInfo = {
        .identifier = "CameraFov",
        .name = "Camera field of view",
        .description = "The camera's field of view in degrees.",
        .defaults = {
            .value = 45.f,
            .minMax = { 5.f, 90.f }
        }
    };

    constexpr PropertyOwner::PropertyOwnerInfo TransformInfo = {
        .identifier = "Transform",
        .name = "Transform",
        .description = "The Translation, Rotation, and Scale that are applied to the "
            "rendered Renderable."
    };

    // Renders any [Renderable](#core_renderable) type into an image that is shown in
    // screen space. This can be used to display a rendered object as an overlay in front
    // of the regular 3D rendering of the scene.
    //
    // Note that to use this `ScreenSpaceRenderable`, it might be necessary to specify the
    // `size` parameter, which determines the resolution of the inset window into which
    // the Renderable is rendered. For many use cases, the default should suffice,
    // however.
    //
    // A possible use-case for the ScreenSpaceRenderable would be to show a 3D model of a
    // spacecraft without the need to place it at a position in the 3D scene with the need
    // to fly to that object to talk about it.
    struct [[codegen::Dictionary(ScreenSpaceRenderableRenderable)]] Parameters {
        std::optional<std::string> identifier [[codegen::private()]];

        // The [Renderable](#core_renderable) object that is shown in this ScreenSpace
        // object. See the list of creatable renderable objects for options that can be
        // used for this type.
        Dictionary renderable [[codegen::reference("core_renderable")]];

        struct Transform {
            // The [Translation](#core_translation) object that is used for the provided
            // [Renderable](#core_renderable). If no value is specified, a
            // [StaticTranslation](#base_translation_static) is created instead.
            std::optional<Dictionary> translation
                [[codegen::reference("core_translation")]];

            // The [Rotation](#core_rotation) object that is used for the provided
            // [Renderable](#core_renderable). If no value is specified, a
            // [StaticRotation](#base_rotation_static) is created instead.
            std::optional<Dictionary> rotation
                [[codegen::reference("core_rotation")]];

            // The [Scale](#core_scale) object that is used for the provided
            // [Renderable](#core_renderable). If no value is specified, a
            // [StaticScale](#base_scale_static) is created instead.
            std::optional<Dictionary> scale [[codegen::reference("core_scale")]];
        };
        // The collection of transformations that are applied to the
        // [Renderable](#core_renderable) before it is shown on screen.
        std::optional<Transform> transform;

        // Specifies the start date that is used to control the renderable and the
        // transforms. If no value is specified the date of 2000 JAN 01 12:00:00 is used
        // instead.
        std::optional<std::string> time [[codegen::datetime()]];

        std::optional<glm::vec3> cameraPosition [[codegen::Info(CameraPositionInfo)]];

        std::optional<glm::vec3> cameraCenter [[codegen::Info(CameraCenterInfo)]];

        std::optional<glm::vec3> cameraUp [[codegen::Info(CameraUpInfo)]];

        std::optional<float> cameraFov [[codegen::Info(CameraFovInfo)]];
    };
} // namespace
#include "screenspacerenderablerenderable_codegen.cpp"

namespace openspace {

Documentation ScreenSpaceRenderableRenderable::Documentation() {
    return codegen::doc<Parameters>(
        "base_screenspace_renderable",
        ScreenSpaceRenderableFramebuffer::Documentation()
    );
}

ScreenSpaceRenderableRenderable::ScreenSpaceRenderableRenderable(
                                                             const Dictionary& dictionary)
    : ScreenSpaceRenderableFramebuffer(dictionary)
    , _time(TimeInfo)
    , _cameraPosition(CameraPositionInfo)
    , _cameraCenter(CameraCenterInfo)
    , _cameraUp(CameraUpInfo)
    , _cameraFov(CameraFovInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    std::string identifier = p.identifier.value_or("ScreenSpaceRenderableRenderable");
    setIdentifier(makeUniqueIdentifier(std::move(identifier)));

    if (p.time.has_value()) {
        _time = Time(*p.time).j2000Seconds();
    }
    _time.onChange([this]() { _previousTime = _time; });
    _time.setViewOption(Property::ViewOptions::Time);
    addProperty(_time);

    _cameraPosition = p.cameraPosition.value_or(_cameraPosition);
    addProperty(_cameraPosition);
    _cameraCenter = p.cameraCenter.value_or(_cameraCenter);
    addProperty(_cameraCenter);
    _cameraUp = p.cameraUp.value_or(_cameraUp);
    addProperty(_cameraUp);
    _cameraFov = p.cameraFov.value_or(_cameraFov);
    addProperty(_cameraFov);

    _renderable = Renderable::createFromDictionary(p.renderable);
    addPropertySubOwner(_renderable.get());

    _transform.parent = mm_unique_ptr<PropertyOwner>(new PropertyOwner(TransformInfo));
    addPropertySubOwner(_transform.parent.get());

    if (p.transform.has_value() && p.transform->translation.has_value()) {
        _transform.translation =
            Translation::createFromDictionary(*p.transform->translation);
    }
    else {
        Dictionary translation;
        translation.setValue("Type", std::string("StaticTranslation"));
        translation.setValue("Position", glm::dvec3(0.0));
        _transform.translation = Translation::createFromDictionary(translation);
    }
    _transform.parent->addPropertySubOwner(_transform.translation.get());

    if (p.transform.has_value() && p.transform->rotation.has_value()) {
        _transform.rotation = Rotation::createFromDictionary(*p.transform->rotation);
    }
    else {
        Dictionary rotation;
        rotation.setValue("Type", std::string("StaticRotation"));
        rotation.setValue("Rotation", glm::dvec3(0.0));
        _transform.rotation = Rotation::createFromDictionary(rotation);
    }
    _transform.parent->addPropertySubOwner(_transform.rotation.get());

    if (p.transform.has_value() && p.transform->scale.has_value()) {
        _transform.scale = Scale::createFromDictionary(*p.transform->scale);
    }
    else {
        Dictionary scale;
        scale.setValue("Type", std::string("StaticScale"));
        scale.setValue("Scale", 1.0);
        _transform.scale = Scale::createFromDictionary(scale);
    }
    _transform.parent->addPropertySubOwner(_transform.scale.get());
}

ScreenSpaceRenderableRenderable::~ScreenSpaceRenderableRenderable() {}

void ScreenSpaceRenderableRenderable::initialize() {
    ScreenSpaceRenderableFramebuffer::initialize();
    _transform.translation->initialize();
    _transform.rotation->initialize();
    _transform.scale->initialize();
    _renderable->initialize();
}

void ScreenSpaceRenderableRenderable::initializeGL() {
    ScreenSpaceRenderableFramebuffer::initializeGL();

    _renderable->initializeGL();

    addRenderFunction([this]() {
        // The renderable's shaders write reversed depth, as in the main scene
        const opengl::DepthConventionScope reversedDepth = opengl::DepthConventionScope(
            opengl::DepthConvention::Reversed
        );

        glm::vec4 bg = _style.backgroundColor;
        glClearColor(bg.r, bg.g, bg.b, bg.a);
        glClear(GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT);

        Camera camera;
        // @TODO (2025-03-24, abock): These two lines can be removed once #3573 is fixed
        camera.setPosition(glm::dvec3(0.0));
        camera.setRotation(glm::dvec3(0.0));

        glm::mat4 view = glm::lookAt(
            _cameraPosition.value(),
            _cameraCenter.value(),
            glm::normalize(_cameraUp.value())
        );
        camera.sgctInternal.setViewMatrix(view);

        glm::mat4 proj = glm::perspectiveFov(
            glm::radians(_cameraFov.value()),
            _size.value().x,
            _size.value().y,
            0.1f,
            20.f
        );
        camera.sgctInternal.setProjectionMatrix(proj);

        const openspace::RenderData renderData = {
            .camera = camera,
            .time = Time(_time),
            .modelTransform = {
                .translation = _transform.translation->position(),
                .rotation = _transform.rotation->matrix(),
                .scale = _transform.scale->scaleValue()
            }
        };
        RendererTasks tasks;
        _renderable->render(renderData, tasks);
    });
}

void ScreenSpaceRenderableRenderable::deinitializeGL() {
    _renderable->deinitializeGL();
    _renderable->deinitialize();

    ScreenSpaceRenderableFramebuffer::deinitializeGL();
}

void ScreenSpaceRenderableRenderable::update() {
    UpdateData updateData = {
        .time = Time(_time),
        .previousFrameTime = Time(_previousTime)
    };

    _transform.translation->update(updateData);
    updateData.modelTransform.translation = _transform.translation->position();

    _transform.rotation->update(updateData);
    updateData.modelTransform.rotation = _transform.rotation->matrix();

    _transform.scale->update(updateData);
    updateData.modelTransform.scale = _transform.scale->scaleValue();

    _renderable->update(updateData);
}

} // namespace openspace
