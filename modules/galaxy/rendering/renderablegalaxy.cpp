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

#include <modules/galaxy/rendering/renderablegalaxy.h>

#include <modules/galaxy/rendering/galaxyraycaster.h>
#include <modules/volume/rawvolume.h>
#include <modules/volume/rawvolumereader.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/cachemanager.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/io/texture/texturereader.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/profiling.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/texture.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/raycastermanager.h>
#include <openspace/rendering/relativetoeye.h>
#include <openspace/rendering/renderable.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/distanceconstants.h>
#include <openspace/util/updatestructures.h>
#include <glm/gtc/matrix_transform.hpp>
#include <glm/gtx/component_wise.hpp>
#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <sstream>
#include <utility>

namespace {
    using namespace openspace;

    constexpr int8_t CurrentCacheVersion = 1;

    constexpr std::string_view _loggerCat = "RenderableGalaxy";

    enum StarRenderingMethod {
        Points,
        Billboards
    };

    constexpr BoolPropertyInfo VolumeRenderingEnabledInfo = {
        .identifier = "VolumeRenderingEnabled",
        .name = "Volume rendering",
        .description = "Decides whether the volume rendering component of the galaxy "
            "rendering should be enabled or not. If disabled, the volume rendering is "
            "skipped.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo StarRenderingEnabledInfo = {
        .identifier = "StarRenderingEnabled",
        .name = "Star rendering",
        .description = "Decides whether the point-based star rendering component of the "
            "galaxy rendering should be enabled or not. If disabled, the point-based "
            "star rendering is skipped.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr FloatPropertyInfo StepSizeInfo = {
        .identifier = "StepSize",
        .name = "Step size",
        .description = "Determines the distance between steps taken in the volume "
            "rendering. The lower the number is, the better the rendering looks, but "
            "also takes more computational resources to render.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.01f,
            .minMax = { 0.001f, 0.05f },
            .stepSize = 0.001f
        }
    };

    constexpr FloatPropertyInfo AbsorptionMultiplyInfo = {
        .identifier = "AbsorptionMultiply",
        .name = "Absorption multiplier",
        .description = "A unit-less scale factor for the probability of dust absorbing a "
            "light particle. The amount of absorption determines the spectrum of the "
            "light that is emitted from the galaxy.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 40.f,
            .minMax = { 0.f, 200.f }
        }
    };

    constexpr FloatPropertyInfo EmissionMultiplyInfo = {
        .identifier = "EmissionMultiply",
        .name = "Emission multiplier",
        .description = "A unit-less scale factor for the amount of light being emitted "
            "by dust in the galaxy.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 200.f,
            .minMax = { 0.f, 1000.f }
        }
    };

    constexpr Vec3PropertyInfo RotationInfo = {
        .identifier = "Rotation",
        .name = "Euler rotation",
        .description = "The internal rotation of the volume rendering in Euler angles.",
        .visibility = Visibility::Developer,
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(0.f), glm::vec3(glm::two_pi<float>()) }
        }
    };

    constexpr OptionPropertyInfo StarRenderingMethodInfo = {
        .identifier = "StarRenderingMethod",
        .name = "Star rendering method",
        .description = "The rendering method used for visualizing the stars.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr FloatPropertyInfo EnabledPointsRatioInfo = {
        .identifier = "EnabledPointsRatio",
        .name = "Enabled points",
        .description = "The ratio of point-like stars that are rendered to produce the "
            "overall galaxy image. At a value of 0, no stars are rendered, at a value of "
            "1 all points contained in the dataset are rendered. The specific value "
            "chosen is a compromise between image fidelity and rendering performance.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.5f,
            .minMax = { 0.01f, 1.f }
        }
    };

    constexpr FloatPropertyInfo DownscaleVolumeRenderingInfo = {
        .identifier = "Downscale",
        .name = "Downscale factor volume rendering",
        .description = "The downscaling factor used when rendering the volume.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.1f, 1.f }
        }
    };

    constexpr FloatPropertyInfo NumberOfRayCastingStepsInfo = {
        .identifier = "Steps",
        .name = "Number of raycasting steps",
        .description = "The number of integration steps used during the raycasting "
            "procedure.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 1000.f,
            .minMax = { 1.f, 1000.f }
        }
    };

    void saveCachedFile(const std::filesystem::path& file,
                        const std::vector<glm::vec3>& positions,
                        const std::vector<glm::vec3>& colors, int64_t nPoints,
                        float pointsRatio)
    {
        std::ofstream f = std::ofstream(file, std::ofstream::binary);

        if (!f.good()) {
            LERROR(std::format("Error opening file '{}' for save cache file", file));
            return;
        }

        f.write(reinterpret_cast<const char*>(&CurrentCacheVersion), sizeof(int8_t));
        f.write(reinterpret_cast<const char*>(&nPoints), sizeof(int64_t));
        f.write(reinterpret_cast<const char*>(&pointsRatio), sizeof(float));
        uint64_t nPositions = positions.size();
        f.write(reinterpret_cast<const char*>(&nPositions), sizeof(uint64_t));
        f.write(
            reinterpret_cast<const char*>(positions.data()),
            positions.size() * sizeof(glm::vec3)
        );
        uint64_t nColors = colors.size();
        f.write(reinterpret_cast<const char*>(&nColors), sizeof(uint64_t));
        f.write(
            reinterpret_cast<const char*>(colors.data()),
            colors.size() * sizeof(glm::vec3)
        );
    }

    float safeLength(const glm::vec3& vector) {
        const float maxComponent = std::max(
            std::max(std::abs(vector.x), std::abs(vector.y)), std::abs(vector.z)
        );
        return glm::length(vector / maxComponent) * maxComponent;
    }

    struct [[codegen::Dictionary(RenderableGalaxy)]] Parameters {
        std::optional<bool> volumeRenderingEnabled
            [[codegen::Info(VolumeRenderingEnabledInfo)]];

        std::optional<bool> starRenderingEnabled
            [[codegen::Info(StarRenderingEnabledInfo)]];

        std::optional<float> stepSizeInfo [[codegen::Info(StepSizeInfo)]];

        std::optional<float> absorptionMultiply [[codegen::Info(AbsorptionMultiplyInfo)]];

        std::optional<float> emissionMultiply [[codegen::Info(EmissionMultiplyInfo)]];

        // If specified, the default raycasting shader is overwritten and the shader at
        // this location is used instead.
        std::optional<std::filesystem::path> raycastingShader;

        enum class [[codegen::map(StarRenderingMethod)]] StarRenderingMethod {
            Points,
            Billboards
        };
        std::optional<StarRenderingMethod> starRenderingMethod
            [[codegen::Info(StarRenderingMethodInfo)]];

        std::optional<glm::vec3> rotation [[codegen::Info(RotationInfo)]];

        struct Volume {
            std::filesystem::path filename;
            glm::ivec3 dimensions;
            glm::vec3 size;

            std::optional<float> steps
                [[codegen::Info(NumberOfRayCastingStepsInfo), codegen::greater(0.f)]];

            std::optional<float> downscale [[codegen::Info(DownscaleVolumeRenderingInfo),
                codegen::inrange(0.f, 1.f)]];
        };
        Volume volume;

        struct Points {
            std::filesystem::path filename;
            std::filesystem::path texture;

            std::optional<float> enabledPointsRatio
                [[codegen::Info(EnabledPointsRatioInfo)]];
        };
        Points points;
    };
} // namespace
#include "renderablegalaxy_codegen.cpp"

namespace openspace {

Documentation RenderableGalaxy::Documentation() {
    return codegen::doc<Parameters>(
        "galaxy_renderable_galaxy",
        Renderable::Documentation()
    );
}

RenderableGalaxy::RenderableGalaxy(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _volumeRenderingEnabled(VolumeRenderingEnabledInfo)
    , _starRenderingEnabled(StarRenderingEnabledInfo)
    , _stepSize(StepSizeInfo)
    , _absorptionMultiply(AbsorptionMultiplyInfo)
    , _emissionMultiply(EmissionMultiplyInfo)
    , _starRenderingMethod(StarRenderingMethodInfo)
    , _enabledPointsRatio(EnabledPointsRatioInfo)
    , _rotation(RotationInfo)
    , _downScaleVolumeRendering(DownscaleVolumeRenderingInfo)
    , _numberOfRayCastingSteps(NumberOfRayCastingStepsInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _volumeRenderingEnabled = p.volumeRenderingEnabled.value_or(_volumeRenderingEnabled);
    _starRenderingEnabled = p.starRenderingEnabled.value_or(_starRenderingEnabled);
    _volumeRenderingEnabled = p.volumeRenderingEnabled.value_or(_volumeRenderingEnabled);
    _stepSize = p.stepSizeInfo.value_or(_stepSize);
    _absorptionMultiply = p.absorptionMultiply.value_or(_absorptionMultiply);
    _emissionMultiply = p.emissionMultiply.value_or(_emissionMultiply);
    _raycastingShader = p.raycastingShader.value_or(_raycastingShader);

    _starRenderingMethod.addOptions({
        { StarRenderingMethod::Points, "Points" },
        { StarRenderingMethod::Billboards, "Billboards" }
    });
    if (p.starRenderingMethod.has_value()) {
        _starRenderingMethod = codegen::map<StarRenderingMethod>(*p.starRenderingMethod);
    }

    _rotation = p.rotation.value_or(_rotation);

    _volumeFilename = p.volume.filename;
    _volumeDimensions = p.volume.dimensions;
    _volumeSize = p.volume.size;
    _numberOfRayCastingSteps = p.volume.steps.value_or(_numberOfRayCastingSteps);
    _downScaleVolumeRendering = p.volume.downscale.value_or(_downScaleVolumeRendering);

    _pointsFilename = p.points.filename;
    _enabledPointsRatio = p.points.enabledPointsRatio.value_or(_enabledPointsRatio);
    _pointSpreadFunctionTexturePath = p.points.texture;
    _pointSpreadFunctionFile = std::make_unique<filesystem::File>(
        _pointSpreadFunctionTexturePath
    );

    auto onChange = [this](bool enabled) {
        if (enabled) {
            global::raycasterManager->attachRaycaster(*_raycaster);
        }
        else {
            global::raycasterManager->detachRaycaster(*_raycaster);
        }
    };

    onEnabledChange(onChange);

    addProperty(_volumeRenderingEnabled);
    addProperty(_starRenderingEnabled);
    addProperty(_stepSize);
    addProperty(_absorptionMultiply);
    addProperty(_emissionMultiply);
    addProperty(_starRenderingMethod);
    addProperty(_enabledPointsRatio);
    addProperty(_rotation);
    _downScaleVolumeRendering.setVisibility(Visibility::Developer);
    addProperty(_downScaleVolumeRendering);
    addProperty(_numberOfRayCastingSteps);

    // Use max component instead of length, to avoid problems with taking square of huge
    // value
    setBoundingSphere(glm::compMax(0.5f * _volumeSize));
}

void RenderableGalaxy::initialize() {
    ZoneScoped;

    // Aspect is currently hardcoded to cubic voxels
    const glm::vec3 d = _volumeDimensions;
    _aspect = d / glm::compMax(d);

    // The volume
    RawVolumeReader<glm::tvec4<GLubyte>> reader(_volumeFilename, _volumeDimensions);
    _volume = reader.read();

    std::filesystem::path cachedPointsFile = FileSys.cacheManager()->cachedFilename(
        _pointsFilename
    );
    const bool hasCachedFile = std::filesystem::is_regular_file(cachedPointsFile);
    if (hasCachedFile) {
        LINFO(std::format("Cached file '{}' used for galaxy point file '{}'",
            cachedPointsFile, _pointsFilename
        ));

        Result res = loadCachedFile(cachedPointsFile);
        if (res.success) {
            _pointPositionsCache = std::move(res.positions);
            _pointColorsCache = std::move(res.color);
        }
        else {
            FileSys.cacheManager()->removeCacheFile(_pointsFilename);
            Result resPoint = loadPointFile();
            _pointPositionsCache = std::move(resPoint.positions);
            _pointColorsCache = std::move(resPoint.color);
            saveCachedFile(
                cachedPointsFile,
                _pointPositionsCache,
                _pointColorsCache,
                _nPoints,
                _enabledPointsRatio
            );
        }
    }
    else {
        Result res = loadPointFile();
        assert_msg(res.success, "Point file loading failed");
        _pointPositionsCache = std::move(res.positions);
        _pointColorsCache = std::move(res.color);
        saveCachedFile(
            cachedPointsFile,
            _pointPositionsCache,
            _pointColorsCache,
            _nPoints,
            _enabledPointsRatio
        );
    }
}

void RenderableGalaxy::initializeGL() {
    ZoneScoped;

    _texture = std::make_unique<opengl::Texture>(
        opengl::Texture::FormatInit {
            .dimensions = _volumeDimensions,
            .type = GL_TEXTURE_3D,
            .format = opengl::Texture::Format::RGBA,
            .dataType = GL_UNSIGNED_BYTE
        },
        opengl::Texture::SamplerInit {
            .wrapping = opengl::Texture::WrappingMode::ClampToEdge
        },
        reinterpret_cast<std::byte*>(_volume->data())
    );

    if (_raycastingShader.empty()) {
        _raycaster = std::make_unique<GalaxyRaycaster>(*_texture);
    }
    else {
        _raycaster = std::make_unique<GalaxyRaycaster>(*_texture, _raycastingShader);
    }
    _raycaster->initialize();

    // We no longer need the data
    _volume = nullptr;

    global::raycasterManager->attachRaycaster(*_raycaster);

    // Initialize points
    if (_pointsFilename.empty()) {
        return;
    }

    _pointsProgram = global::renderEngine->buildRenderProgram(
        "Galaxy points",
        absPath("${MODULE_GALAXY}/shaders/points_vs.glsl"),
        absPath("${MODULE_GALAXY}/shaders/points_fs.glsl")
    );
    _billboardsProgram = global::renderEngine->buildRenderProgram(
        "Galaxy billboard",
        absPath("${MODULE_GALAXY}/shaders/billboard_vs.glsl"),
        absPath("${MODULE_GALAXY}/shaders/billboard_fs.glsl"),
        absPath("${MODULE_GALAXY}/shaders/billboard_gs.glsl")
    );

    if (!_pointSpreadFunctionTexturePath.empty()) {
        _pointSpreadFunctionTexture = io::texture::loadTexture(
            absPath(_pointSpreadFunctionTexturePath),
            2,
            { .filter = opengl::Texture::FilterMode::AnisotropicMipMap }
        );

        LDEBUG(std::format(
            "Loaded texture from '{}'", absPath(_pointSpreadFunctionTexturePath)
        ));

        _pointSpreadFunctionFile = std::make_unique<filesystem::File>(
            _pointSpreadFunctionTexturePath
        );
    }

    opengl::updateUniformLocations(*_pointsProgram, _uniformCachePoints);
    opengl::updateUniformLocations(*_billboardsProgram, _uniformCacheBillboards);

    glCreateBuffers(1, &_positionVbo);
    glNamedBufferStorage(
        _positionVbo,
        _pointPositionsCache.size() * sizeof(glm::vec3),
        _pointPositionsCache.data(),
        GL_NONE_BIT
    );
    _pointPositionsCache.clear();
    _pointPositionsCache.shrink_to_fit();

    glCreateBuffers(1, &_colorVbo);
    glNamedBufferStorage(
        _colorVbo,
        _pointColorsCache.size() * sizeof(glm::vec3),
        _pointColorsCache.data(),
        GL_NONE_BIT
    );
    _pointColorsCache.clear();
    _pointColorsCache.shrink_to_fit();

    glCreateVertexArrays(1, &_pointsVao);
    glVertexArrayVertexBuffer(_pointsVao, 0, _positionVbo, 0, sizeof(glm::vec3));
    glVertexArrayVertexBuffer(_pointsVao, 1, _colorVbo, 0, sizeof(glm::vec3));

    glEnableVertexArrayAttrib(_pointsVao, 0);
    glVertexArrayAttribFormat(_pointsVao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_pointsVao, 0, 0);

    glEnableVertexArrayAttrib(_pointsVao, 1);
    glVertexArrayAttribFormat(_pointsVao, 1, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_pointsVao, 1, 1);
}

void RenderableGalaxy::deinitializeGL() {
    if (_raycaster) {
        global::raycasterManager->detachRaycaster(*_raycaster);
        _raycaster = nullptr;
    }

    global::renderEngine->removeRenderProgram(_pointsProgram.get());
    _pointsProgram = nullptr;
    global::renderEngine->removeRenderProgram(_billboardsProgram.get());
    _billboardsProgram = nullptr;

    glDeleteVertexArrays(1, &_pointsVao);
    glDeleteBuffers(1, &_positionVbo);
    glDeleteBuffers(1, &_colorVbo);
}

void RenderableGalaxy::update(const UpdateData& data) {
    if (!_raycaster) {
        return;
    }
    const glm::vec3 eulerRotation = static_cast<glm::vec3>(_rotation);
    glm::mat4 transform =
        glm::rotate(glm::mat4(1.f), eulerRotation.x, glm::vec3(1.f, 0.f, 0.f));
    transform = glm::rotate(transform, eulerRotation.y, glm::vec3(0.f, 1.f, 0.f));
    transform = glm::rotate(transform, eulerRotation.z,  glm::vec3(0.f, 0.f, 1.f));

    const glm::mat4 volumeTransform = glm::scale(transform, _volumeSize);
    _pointTransform = transform;

    _raycaster->setDownscaleRender(_downScaleVolumeRendering);
    _raycaster->setMaxSteps(static_cast<int>(_numberOfRayCastingSteps));
    _raycaster->setStepSize(_stepSize);
    _raycaster->setAspect(_aspect);
    _raycaster->setModelTransform(volumeTransform);
    _raycaster->setAbsorptionMultiplier(_absorptionMultiply);
    _raycaster->setEmissionMultiplier(_emissionMultiply);
    _raycaster->setTime(data.time.j2000Seconds());
}

void RenderableGalaxy::render(const RenderData& data, RendererTasks& tasks) {
    if (_raycaster && _volumeRenderingEnabled) {
        const RaycasterTask task {
            .raycaster = _raycaster.get(),
            .renderData = data
        };

        const glm::vec3 position = data.camera.position();
        const float length = safeLength(position);
        const glm::vec3 galaxySize = _volumeSize;

        const float maxDim = glm::compMax(galaxySize);

        const float lowerRampStart = maxDim * 0.01f;
        const float lowerRampEnd = maxDim * 0.1f;

        const float upperRampStart = maxDim * 2.f;
        const float upperRampEnd = maxDim * 10.f;

        float opacityCoefficient = 1.f;
        if (length < lowerRampStart) {
            // Camera really close
            opacityCoefficient = 0.f;
        }
        else if (length < lowerRampEnd) {
            opacityCoefficient = (length - lowerRampStart) /
                                 (lowerRampEnd - lowerRampStart);
        }
        else if (length < upperRampStart) {
            // Sweet spot (max)
            opacityCoefficient = 1.f;
        }
        else if (length < upperRampEnd) {
            // Fade out
            opacityCoefficient =
                1.f - (length - upperRampStart) / (upperRampEnd - upperRampStart);
        }
        else {
            opacityCoefficient = 0;
        }

        _opacityCoefficient = opacityCoefficient * opacity();
        assert_msg(
            _opacityCoefficient >= 0.f && _opacityCoefficient <= 1.f,
            "Opacity coefficient was not between 0 and 1"
        );
        if (opacityCoefficient > 0.f) {
            _raycaster->setOpacityCoefficient(_opacityCoefficient);
            tasks.raycasterTasks.push_back(task);
        }
    }

    if (!_starRenderingEnabled || _opacityCoefficient <= 0.f) {
        return;
    }

    if (_starRenderingMethod == 1) {
        if (_billboardsProgram) {
            renderBillboards(data);
        }
    }
    else {
        if (_pointsProgram) {
            renderPoints(data);
        }
    }
}

void RenderableGalaxy::renderPoints(const RenderData& data) {
    glBlendFunc(GL_SRC_ALPHA, GL_ONE);
    glDepthMask(false);
    glDisable(GL_DEPTH_TEST);

    _pointsProgram->activate();

    const glm::dmat4 rotMatrix = glm::rotate(
        glm::dmat4(1.0),
        glm::pi<double>(),
        glm::dvec3(1.0, 0.0, 0.0)
    ) * glm::rotate(glm::dmat4(1.0), 3.1248, glm::dvec3(0.0, 1.0, 0.0)) *
        glm::rotate(glm::dmat4(1.0), 4.45741, glm::dvec3(0.0, 0.0, 1.0)
    );

    const AlternativeTransform altTransform = {
        .rotation = glm::dmat4(data.modelTransform.rotation) * rotMatrix
    };
    const glm::dmat4 modelTransform = calcModelTransform(data, altTransform);

    // The points are rendered in world space relative to the eye position
    const glm::dvec3 eyePosition = glm::dvec3(
        glm::inverse(data.camera.combinedViewMatrix()) *
        glm::dvec4(0.0, 0.0, 0.0, 1.0)
    );
    const RelativeToEye rte = relativeToEye(modelTransform, eyePosition);
    const glm::mat4 cameraViewProjectionMatrix = data.camera.projectionMatrix() *
        relativeViewMatrix(data.camera.combinedViewMatrix(), eyePosition);

    _pointsProgram->setUniform(_uniformCachePoints.modelMatrix, rte.transform);
    _pointsProgram->setUniform(_uniformCachePoints.eyeHigh, rte.eyeHigh);
    _pointsProgram->setUniform(_uniformCachePoints.eyeLow, rte.eyeLow);
    _pointsProgram->setUniform(
        _uniformCachePoints.viewProjectionMatrix,
        cameraViewProjectionMatrix
    );
    _pointsProgram->setUniform(
        _uniformCachePoints.eyePosition,
        glm::vec3(eyePosition)
    );
    _pointsProgram->setUniform(
        _uniformCachePoints.opacityCoefficient,
        _opacityCoefficient
    );

    glBindVertexArray(_pointsVao);
    glDrawArrays(GL_POINTS, 0, static_cast<GLsizei>(_nPoints * _enabledPointsRatio));
    glBindVertexArray(0);

    _pointsProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
}

void RenderableGalaxy::renderBillboards(const RenderData& data) {
    glBlendFunc(GL_SRC_ALPHA, GL_ONE);
    glDepthMask(false);
    glDisable(GL_DEPTH_TEST);

    _billboardsProgram->activate();

    const glm::dmat4 rotMatrix = glm::rotate(
        glm::dmat4(1.0),
        glm::pi<double>(),
        glm::dvec3(1.0, 0.0, 0.0)
    ) * glm::rotate(glm::dmat4(1.0), 3.1248, glm::dvec3(0.0, 1.0, 0.0)) *
        glm::rotate(glm::dmat4(1.0), 4.45741, glm::dvec3(0.0, 0.0, 1.0)
    );

    const AlternativeTransform altTransform = {
        .rotation = glm::dmat4(data.modelTransform.rotation) * rotMatrix
    };
    const glm::dmat4 modelTransform = calcModelTransform(data, altTransform);

    // The billboards are rendered in world space relative to the eye position
    const glm::dvec3 eyePosition = glm::dvec3(
        glm::inverse(data.camera.combinedViewMatrix()) *
        glm::dvec4(0.0, 0.0, 0.0, 1.0)
    );
    const RelativeToEye rte = relativeToEye(modelTransform, eyePosition);
    const glm::mat4 cameraViewProjectionMatrix = data.camera.projectionMatrix() *
        relativeViewMatrix(data.camera.combinedViewMatrix(), eyePosition);

    _billboardsProgram->setUniform(_uniformCacheBillboards.modelMatrix, rte.transform);
    _billboardsProgram->setUniform(_uniformCacheBillboards.eyeHigh, rte.eyeHigh);
    _billboardsProgram->setUniform(_uniformCacheBillboards.eyeLow, rte.eyeLow);
    _billboardsProgram->setUniform(
        _uniformCacheBillboards.viewProjectionMatrix,
        cameraViewProjectionMatrix
    );
    _billboardsProgram->setUniform(
        _uniformCacheBillboards.eyePosition,
        glm::vec3(eyePosition)
    );

    const glm::vec3 cameraUp = glm::vec3(data.camera.lookUpVectorWorldSpace());
    _billboardsProgram->setUniform(_uniformCacheBillboards.cameraUp, cameraUp);

    opengl::TextureUnit psfUnit;
    psfUnit.bind(*_pointSpreadFunctionTexture);
    _billboardsProgram->setUniform(_uniformCacheBillboards.psfTexture, psfUnit);

    glBindVertexArray(_pointsVao);
    glDrawArrays(GL_POINTS, 0, static_cast<GLsizei>(_nPoints * _enabledPointsRatio));
    glBindVertexArray(0);

    _billboardsProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
}

RenderableGalaxy::Result RenderableGalaxy::loadPointFile() {
    std::ifstream pointFile = std::ifstream(_pointsFilename, std::ios::in);

    // Read header for OFF (Object File Format)
    std::string line;
    openspace::getline(pointFile, line);

    // Read point count
    openspace::getline(pointFile, line);
    std::istringstream iss = std::istringstream(line);
    int64_t nPoints = 0;
    iss >> nPoints;

    // Prepare point reading
    _nPoints = static_cast<size_t>(nPoints);

    std::vector<glm::vec3> pointPositions;
    std::vector<glm::vec3> pointColors;
    // Read points
    for (size_t i = 0;
        i < static_cast<size_t>(_nPoints * _enabledPointsRatio.maxValue()) + 1;
        i++)
    {
        float x = 0.f;
        float y = 0.f;
        float z = 0.f;
        float r = 0.f;
        float g = 0.f;
        float b = 0.f;
        float a = 0.f;
        openspace::getline(pointFile, line);
        std::istringstream issp = std::istringstream(line);
        issp >> x >> y >> z >> r >> g >> b >> a;

        // Convert kiloparsec to meters
        glm::vec3 position = glm::vec3(x, y, z);
        position *= (distanceconstants::Parsec * 100);

        pointPositions.emplace_back(position);
        pointColors.emplace_back(r, g, b);
    }

    return {
        .success = true,
        .positions = std::move(pointPositions),
        .color = std::move(pointColors)
    };
}

RenderableGalaxy::Result RenderableGalaxy::loadCachedFile(
                                                        const std::filesystem::path& file)
{
    ZoneScoped;

    std::ifstream fileStream = std::ifstream(file, std::ifstream::binary);
    if (!fileStream.good()) {
        LERROR(std::format("Error opening file '{}' for loading cache file", file));
        return { .success = false };
    }

    int8_t cacheVersion = 0;
    fileStream.read(reinterpret_cast<char*>(&cacheVersion), sizeof(int8_t));
    if (cacheVersion != CurrentCacheVersion) {
        LINFO(std::format("Removing cache file '{}' as the version changed", file));
        return { .success = false };
    }

    int64_t nPoints = 0;
    fileStream.read(reinterpret_cast<char*>(&nPoints), sizeof(int64_t));
    _nPoints = static_cast<size_t>(nPoints);

    float enabledPointsRatio = false;
    fileStream.read(reinterpret_cast<char*>(&enabledPointsRatio), sizeof(float));
    _enabledPointsRatio = enabledPointsRatio;

    uint64_t nPositions = 0;
    fileStream.read(reinterpret_cast<char*>(&nPositions), sizeof(uint64_t));
    std::vector<glm::vec3> positions;
    positions.resize(nPositions);
    fileStream.read(
        reinterpret_cast<char*>(positions.data()),
        nPositions * sizeof(glm::vec3)
    );

    uint64_t nColors = 0;
    fileStream.read(reinterpret_cast<char*>(&nColors), sizeof(uint64_t));
    std::vector<glm::vec3> colors;
    colors.resize(nColors);
    fileStream.read(reinterpret_cast<char*>(colors.data()), nColors * sizeof(glm::vec3));

    return {
        .success = true,
        .positions = std::move(positions),
        .color = std::move(colors)
    };
}

} // namespace openspace
