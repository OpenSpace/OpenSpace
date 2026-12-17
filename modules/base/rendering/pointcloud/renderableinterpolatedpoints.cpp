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

#include <modules/base/rendering/pointcloud/renderableinterpolatedpoints.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/glm.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/programobject.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scripting/scriptengine.h>
#include <filesystem>
#include <limits>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableInterpolatedPoints";

    void triggerInterpolation(std::string_view identifier, float v, float d) {
        std::string script = std::format(
            "openspace.setPropertyValueSingle(\"{}\", {}, {})",
            identifier, v, d
        );
        // No syncing, as this was triggered from a property change (which happened based
        // on an already synced script)
        global::scriptEngine->queueScript({
            .code = script,
            .synchronized = ScriptEngine::Script::ShouldBeSynchronized::No,
            .sendToRemote = ScriptEngine::Script::ShouldSendToRemote::No
        });
    }

    constexpr FloatPropertyInfo InterpolationValueInfo = {
        .identifier = "Value",
        .name = "Value",
        .description = "The value used for interpolation. The max value is set from the "
            "number of steps in the dataset, so a step of one corresponds to one step in "
            "the dataset and values in-between will be determined using interpolation.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr UIntPropertyInfo StepsInfo = {
        .identifier = "NumberOfSteps",
        .name = "Number of steps",
        .description = "The number of steps available in the dataset, including the "
            "initial positions.",
        .visibility = Visibility::User,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = 1
        }
    };

    constexpr TriggerPropertyInfo JumpToNextInfo = {
        .identifier = "JumpToNext",
        .name = "Jump to next",
        .description = "Immediately set the interpolation value to correspond to the "
            "next set of point positions compared to the current.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo JumpToPrevInfo = {
        .identifier = "JumpToPrevious",
        .name = "Jump to previous",
        .description = "Immediately set the interpolation value to correspond to the "
            "previous set of point positions compared to the current.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo InterpolateToNextInfo = {
        .identifier = "InterpolateToNext",
        .name = "Interpolate to next",
        .description = "Trigger an interpolation to the next set of point positions. The "
            "duration of the interpolation is set based on the Interpolation Speed "
            "property.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo InterpolateToPrevInfo = {
        .identifier = "InterpolateToPrevious",
        .name = "Interpolate to previous",
        .description = "Trigger an interpolation to the previous set of point positions. "
            "The duration of the interpolation is set based on the Interpolation Speed "
            "property.",
        .visibility = Visibility::User
    };

    constexpr TriggerPropertyInfo InterpolateToEndInfo = {
        .identifier = "InterpolateToEnd",
        .name = "Interpolate to end",
        .description = "Trigger an interpolation all the way to the final set of "
            "positions. The duration of the interpolation is set based on the "
            "Interpolation Speed property.",
        .visibility = Visibility::NoviceUser
    };

    constexpr TriggerPropertyInfo InterpolateToStartInfo = {
        .identifier = "InterpolateToStart",
        .name = "Interpolate to start",
        .description = "Trigger an inverted interpolation to the initial set of "
            "positions. The duration of the interpolation is set based on the "
            "Interpolation Speed property.",
        .visibility = Visibility::NoviceUser
    };

    constexpr FloatPropertyInfo InterpolationSpeedInfo = {
        .identifier = "Speed",
        .name = "Interpolation speed",
        .description = "Affects how long the interpolation takes when triggered using "
            "one of the trigger properties. A value of 1 means that a step takes 1 "
            "second.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.01f, 100.f }
        }
    };

    constexpr BoolPropertyInfo UseSplineInfo = {
        .identifier = "UseSplineInterpolation",
        .name = "Use spline interpolation",
        .description = "If true, the points will be interpolated using a Catmull-Rom "
            "spline instead of linearly. This leads to a smoother transition at the "
            "breakpoints, i.e. between each step.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    // This is a version of the [RenderablePointCloud](#base_renderable_pointcloud) where
    // the dataset may contain multiple time steps that can be interpolated between. It
    // supports interpolation of both positions and data values used for color mapping
    // or size.
    //
    // The dataset should be structured in a way so that the first N rows correspond to
    // the first set of positions for the objects, the next N rows to the second set of
    // positions, and so on. The number of objects in the dataset must be specified in the
    // asset.
    //
    // Note that if using multiple textures for the points based on values in the dataset,
    // the used texture will be decided based on the first N set of points.
    struct [[codegen::Dictionary(RenderableInterpolatedPoints)]] Parameters {
        // The number of objects to read from the dataset. Every N:th datapoint will
        // be interpreted as the same point, but at a different step in the interpolation.
        int numberOfObjects [[codegen::greaterequal(1)]];

        struct Interpolation {
            std::optional<float> value
                [[codegen::Info(InterpolationValueInfo), codegen::inrange(0.f, 1.f)]];

            std::optional<float> speed
                [[codegen::Info(InterpolationSpeedInfo), codegen::greater(0.f)]];

            std::optional<bool> useSplineInterpolation [[codegen::Info(UseSplineInfo)]];
        };
        // Initial settings for the interpolation.
        std::optional<Interpolation> interpolation;
    };
} // namespace
#include "renderableinterpolatedpoints_codegen.cpp"

namespace openspace {

Documentation RenderableInterpolatedPoints::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_interpolatedpoints",
        RenderablePointCloud::Documentation()
    );
}

RenderableInterpolatedPoints::Interpolation::Interpolation()
    : PropertyOwner({ "Interpolation", "Interpolation", "" })
    , value(InterpolationValueInfo)
    , nSteps(StepsInfo)
    , goToNextStep(JumpToNextInfo)
    , goToPrevStep(JumpToPrevInfo)
    , interpolateToNextStep(InterpolateToNextInfo)
    , interpolateToPrevStep(InterpolateToPrevInfo)
    , interpolateToEnd(InterpolateToEndInfo)
    , interpolateToStart(InterpolateToStartInfo)
    , speed(InterpolationSpeedInfo)
    , useSpline(UseSplineInfo)
{
    addProperty(value);

    interpolateToEnd.onChange([this]() {
        const float remaining = value.maxValue() - value;
        const float duration = remaining / speed;
        triggerInterpolation(
            value.uri(),
            value.maxValue(),
            duration
        );
    });
    addProperty(interpolateToEnd);

    interpolateToStart.onChange([this]() {
        const float duration = value / speed;
        triggerInterpolation(value.uri(), 0.f, duration);
    });
    addProperty(interpolateToStart);

    interpolateToNextStep.onChange([this]() {
        const float prevValue = std::floor(value);
        const float newValue = std::min(prevValue + 1.f, value.maxValue());
        const float duration = 1.f / speed;
        triggerInterpolation(value.uri(), newValue, duration);
    });
    addProperty(interpolateToNextStep);

    interpolateToPrevStep.onChange([this]() {
        const float prevValue = std::ceil(value);
        const float newValue = std::max(prevValue - 1.f, value.minValue());
        const float duration = 1.f / speed;
        triggerInterpolation(value.uri(), newValue, duration);
    });
    addProperty(interpolateToPrevStep);

    addProperty(speed);

    goToNextStep.onChange([this]() {
        float prevValue = std::floor(value);
        value = std::min(prevValue + 1.f, value.maxValue());
    });
    addProperty(goToNextStep);

    goToPrevStep.onChange([this]() {
        float prevValue = std::ceil(value);
        value = std::max(prevValue - 1.f, value.minValue());
    });
    addProperty(goToPrevStep);

    addProperty(nSteps);
    addProperty(useSpline);
}

RenderableInterpolatedPoints::RenderableInterpolatedPoints(const Dictionary& dictionary)
    : RenderablePointCloud(dictionary)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addPropertySubOwner(_interpolation);

    if (p.interpolation.has_value()) {
        _interpolation.value = p.interpolation->value.value_or(_interpolation.value);
        _interpolation.speed = p.interpolation->speed.value_or(_interpolation.speed);
        _interpolation.useSpline = p.interpolation->useSplineInterpolation.value_or(
            _interpolation.useSpline
        );
    }

    _prevInterpolationValue = _interpolation.value;
    _interpolation.value.onChange([this]() {
        bool passedAKnot =
            std::ceil(_interpolation.value) != std::ceil(_prevInterpolationValue);

        if (passedAKnot) {
            _dataIsDirty = true;
        }
        _prevInterpolationValue = _interpolation.value;
    });

    _interpolation.useSpline.onChange([this]() {
        _dataIsDirty = true;
        _shouldReinitializeBufferdata = true;
    });

    _nObjectsInDataset = static_cast<unsigned int>(p.numberOfObjects);

    if (_skipFirstDataPoint) {
        LWARNING(
            "Found setting to skip first data point in asset. This is not supported for "
            "interpolated point clouds. Ignoring"
        );
        _skipFirstDataPoint = false;
    }
}

void RenderableInterpolatedPoints::loadDataset() {
    RenderablePointCloud::loadDataset();

    // At this point, the dataset has been loaded and we know how many data points it
    // contains => we can compute the number of interpolation steps
    if (_nDataPoints % _nObjectsInDataset != 0) {
        LERROR(std::format(
            "Mismatch between provided number of data entries and the specified number "
            "of points. Expected the number of entries in the data file '{}' to be "
            "evenly divisible by the number of objects", _dataFile
        ));
    }

    if (_nObjectsInDataset > 0) {
        _interpolation.nSteps = _nDataPoints / _nObjectsInDataset;
    }
    const float maxValue = static_cast<float>(_interpolation.nSteps - 1);
    _interpolation.value.setMaxValue(maxValue);
    // A newly loaded dataset might have fewer steps than the previous one
    _interpolation.value = std::min(_interpolation.value.value(), maxValue);

    // This is the property that is shown in the user interface, so update it so the user
    // can get an idea of how many points will be rendered
    _nDataPoints = _nObjectsInDataset;

    _shouldReinitializeBufferdata = true;
}

void RenderableInterpolatedPoints::initializeShadersAndGlExtras() {
    _program = BaseModule::ProgramObjectManager.request(
        "RenderablePointCloud_Interpolated",
        []() {
            std::filesystem::path path = absPath("${MODULE_BASE}/shaders/pointcloud");
            return global::renderEngine->buildRenderProgram(
                "RenderablePointCloud_Interpolated",
                path / "pointcloud_interpolated_vs.glsl",
                path / "pointcloud_fs.glsl",
                path / "pointcloud_gs.glsl"
            );
        }
    );

    opengl::updateUniformLocations(*_program, _uniformCacheInterp);
    initializeBufferData();
}

void RenderableInterpolatedPoints::deinitializeShaders() {
    BaseModule::ProgramObjectManager.release(
        "RenderablePointCloud_Interpolated",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _program = nullptr;
}

void RenderableInterpolatedPoints::setExtraUniforms(const RenderData&) {
    float t0 = computeCurrentLowerValue();
    float t = std::clamp(_interpolation.value - t0, 0.f, 1.f);

    _program->setUniform(_uniformCacheInterp.interpolationValue, t);
    _program->setUniform(_uniformCacheInterp.useSpline, useSplineInterpolation());
}

void RenderableInterpolatedPoints::preUpdate() {
    if (_shouldReinitializeBufferdata) [[unlikely]] {
        initializeBufferData();
        _shouldReinitializeBufferdata = false;
    }
}

int RenderableInterpolatedPoints::nAttributesPerPoint() const {
    int n = RenderablePointCloud::nAttributesPerPoint();

    // Always at least three extra position values (xyz)
    n += 3;
    if (useSplineInterpolation()) {
        // Use two more positions (xyz)
        n += 2 * 3;
    }
    if (useOrientationData()) {
        // Use one more orientation quaternion (wxyz)
        n += 4;
    }
    // And potentially some more color and size data
    n += hasColorData() ? 1 : 0;
    n += hasPointColorData() ? 3 : 0;
    n += hasSizeData() ? 1 : 0;

    return n;
}

bool RenderableInterpolatedPoints::useSplineInterpolation() const {
    return _interpolation.useSpline && _interpolation.nSteps > 1;
}

void RenderableInterpolatedPoints::addPositionDataForPoint(unsigned int index,
                                                           std::vector<float>& result,
                                                           double& maxRadius) const
{
    auto [firstIndex, secondIndex] = interpolationIndices(index);

    const dataloader::Dataset::Entry& e0 = _dataset.entries[firstIndex];
    const dataloader::Dataset::Entry& e1 = _dataset.entries[secondIndex];

    glm::dvec3 position0 = transformedPosition(e0);
    glm::dvec3 position1 = transformedPosition(e1);

    const double r = std::max(glm::length(position0), glm::length(position1));
    maxRadius = std::max(maxRadius, r);

    for (int j = 0; j < 3; j++) {
        result.push_back(static_cast<float>(position0[j]));
    }

    for (int j = 0; j < 3; j++) {
        result.push_back(static_cast<float>(position1[j]));
    }

    if (useSplineInterpolation()) {
        // Compute the extra positions, before and after the other ones. But make sure we
        // do not overflow the allowed bound for the current interpolation step
        int beforeIndex = std::max(static_cast<int>(firstIndex - _nDataPoints), 0);
        int maxT = static_cast<int>(_interpolation.value.maxValue() - 1.f);
        int maxAllowedindex = maxT * _nDataPoints + index;
        int afterIndex = std::min(
            static_cast<int>(secondIndex + _nDataPoints),
            maxAllowedindex
        );

        const dataloader::Dataset::Entry& e00 = _dataset.entries[beforeIndex];
        const dataloader::Dataset::Entry& e11 = _dataset.entries[afterIndex];
        glm::dvec3 positionBefore = transformedPosition(e00);
        glm::dvec3 positionAfter = transformedPosition(e11);

        for (int j = 0; j < 3; j++) {
            result.push_back(static_cast<float>(positionBefore[j]));
        }

        for (int j = 0; j < 3; j++) {
            result.push_back(static_cast<float>(positionAfter[j]));
        }
    }
}

void RenderableInterpolatedPoints::addColorAndSizeDataForPoint(unsigned int index,
                                                        std::vector<float>& result) const
{
    auto [firstIndex, secondIndex] = interpolationIndices(index);
    const dataloader::Dataset::Entry& e0 = _dataset.entries[firstIndex];
    const dataloader::Dataset::Entry& e1 = _dataset.entries[secondIndex];

    if (hasColorData()) {
        const int colorParamIndex = currentColorParameterIndex();
        result.push_back(e0.data[colorParamIndex]);
        result.push_back(e1.data[colorParamIndex]);
    }

    if (hasPointColorData()) {
        for (int i : _pointColorIndices) {
            result.push_back(e0.data[i]);
        }
        for (int i : _pointColorIndices) {
            result.push_back(e1.data[i]);
        }
    }

    if (hasSizeData()) {
        const int sizeParamIndex = currentSizeParameterIndex();
        // @TODO: Consider more detailed control over the scaling. Currently the value is
        // multiplied with the value as is. Should have similar mapping properties as the
        // color mapping

        // Convert to diameter if data is given as radius
        float multiplier = _sizeSettings.sizeMapping->isRadius ? 2.f : 1.f;
        result.push_back(multiplier * e0.data[sizeParamIndex]);
        result.push_back(multiplier * e1.data[sizeParamIndex]);
    }
}

void RenderableInterpolatedPoints::addOrientationDataForPoint(unsigned int index,
                                                         std::vector<float>& result) const
{
    auto [firstIndex, secondIndex] = interpolationIndices(index);
    const dataloader::Dataset::Entry& e0 = _dataset.entries[firstIndex];
    const dataloader::Dataset::Entry& e1 = _dataset.entries[secondIndex];

    glm::quat q0 = orientationQuaternion(e0);
    glm::quat q1 = orientationQuaternion(e1);

    result.push_back(q0.x);
    result.push_back(q0.y);
    result.push_back(q0.z);
    result.push_back(q0.w);

    result.push_back(q1.x);
    result.push_back(q1.y);
    result.push_back(q1.z);
    result.push_back(q1.w);
}

void RenderableInterpolatedPoints::initializeBufferData() {
    if (_vao == 0) {
        glCreateVertexArrays(1, &_vao);
        LDEBUG(std::format("Generating Vertex Array id '{}'", _vao));
    }
    if (_vbo == 0) {
        glCreateBuffers(1, &_vbo);
        LDEBUG(std::format("Generating Vertex Buffer Object id '{}'", _vbo));
    }
    if (_velocityVbo == 0) {
        glCreateBuffers(1, &_velocityVbo);
        glVertexArrayVertexBuffer(_vao, 1, _velocityVbo, 0,2 * sizeof(VelocityVBOLayout));
        LDEBUG(std::format("Generating Vertex Buffer Object id '{}'", _velocityVbo));
    }

    // Allocate the memory for the buffer (we will want to upload the data quite often)
    const unsigned int bufferSize = nAttributesPerPoint() * _nDataPoints * sizeof(float);
    glNamedBufferData(_vbo, bufferSize, nullptr, GL_DYNAMIC_DRAW);

    const GLsizei stride = static_cast<GLsizei>(nAttributesPerPoint() * sizeof(float));
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, stride);

    int offset = 0;
    offset = bufferVertexAttribute("in_position0", 3, offset, 0);
    offset = bufferVertexAttribute("in_position1", 3, offset, 0);

    if (useSplineInterpolation()) {
        offset = bufferVertexAttribute("in_positionBefore", 3, offset, 0);
        offset = bufferVertexAttribute("in_positionAfter", 3, offset, 0);
    }

    if (hasColorData()) {
        offset = bufferVertexAttribute("in_colorParameter0", 1, offset, 0);
        offset = bufferVertexAttribute("in_colorParameter1", 1, offset, 0);
    }

    if (hasPointColorData()) {
        offset = bufferVertexAttribute("in_pointColor0", 3, offset, 0);
        offset = bufferVertexAttribute("in_pointColor1", 3, offset, 0);
    }

    if (hasSizeData()) {
        offset = bufferVertexAttribute("in_scalingParameter0", 1, offset, 0);
        offset = bufferVertexAttribute("in_scalingParameter1", 1, offset, 0);
    }

    if (useOrientationData()) {
        offset = bufferVertexAttribute("in_orientation0", 4, offset, 0);
        offset = bufferVertexAttribute("in_orientation1", 4, offset, 0);
    }

    if (_hasSpriteTexture) {
        offset = bufferVertexAttribute("in_textureLayer", 1, offset, 0);
    }
}

void RenderableInterpolatedPoints::updateBufferData() {
    if (!_hasDataFile || _dataset.entries.empty()) {
        return;
    }

    ZoneScopedN("Data dirty");
    TracyGpuZone("Data dirty");
    LDEBUG("Regenerating data");

    // Regenerate data and update buffer
    std::vector<float> slice = createDataSlice();
    glNamedBufferSubData(_vbo, 0, slice.size() * sizeof(float), slice.data());

    _dataIsDirty = false;
}

bool RenderableInterpolatedPoints::isAtKnot() const {
    float v = _interpolation.value;
    return (v - std::floor(v)) < std::numeric_limits<float>::epsilon();
}

float RenderableInterpolatedPoints::computeCurrentLowerValue() const {
    float t0 = std::floor(_interpolation.value);

    if (isAtKnot()) {
        t0 = t0 - 1.f;
    }

    const float maxTValue = _interpolation.value.maxValue();
    const float maxAllowedT0 = std::max(maxTValue - 1.f, 0.f);
    t0 = std::clamp(t0, 0.f, maxAllowedT0);
    return t0;
}

float RenderableInterpolatedPoints::computeCurrentUpperValue() const {
    const float t0 = computeCurrentLowerValue();
    const float t1 = std::clamp(t0 + 1.f, 0.f, _interpolation.value.maxValue());
    return t1;
}

std::pair<size_t, size_t>
RenderableInterpolatedPoints::interpolationIndices(unsigned int index) const
{
    const float t0 = computeCurrentLowerValue();
    const float t1 = computeCurrentUpperValue();
    const unsigned int t0Index = static_cast<unsigned int>(t0);
    const unsigned int t1Index = static_cast<unsigned int>(t1);

    const size_t lower = size_t(t0Index * _nDataPoints + index);
    const size_t upper = size_t(t1Index * _nDataPoints + index);

    return std::pair(lower, upper);
}

} // namespace openspace
