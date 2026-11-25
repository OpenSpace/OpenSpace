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

#include <modules/base/rendering/renderabletrail.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/bufferbinding.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/translation.h>
#include <openspace/util/time.h>
#include <openspace/util/updatestructures.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
#include <memory>
#include <optional>

namespace {
    using namespace openspace;

    // The possible values for the _renderingModes property
    enum RenderingMode {
        RenderingModeLines = 0,
        RenderingModePoints,
        RenderingModeLinesPoints
    };

    // Fragile! Keep in sync with documentation
    const std::map<std::string, RenderingMode> RenderingModeConversion = {
        { "Lines", RenderingModeLines },
        { "Points", RenderingModePoints },
        { "Lines+Points", RenderingModeLinesPoints },
        { "Points+Lines", RenderingModeLinesPoints }
    };

    constexpr Vec3PropertyInfo LineColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "This value determines the RGB main color for the lines and "
            "points of the trail.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(1.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr BoolPropertyInfo EnableFadeInfo = {
        .identifier = "EnableFade",
        .name = "Enable line fading of old points",
        .description = "Toggles whether the trail should fade older points out. If this "
            "value is true, the 'Fade' parameter determines the speed of fading. If this "
            "value is false, the entire trail is rendered at full opacity and color.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = true
        }
    };

    constexpr FloatPropertyInfo LineLengthInfo = {
        .identifier = "LineLength",
        .name = "Line length",
        .description = "The extent of the rendered trail. A value of 0 will result in no "
            "trail and a value of 1 will result in a trail that covers the entire "
            "extent. The setting only applies if 'EnableFade' is true. If it is false, "
            "this setting has no effect.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo LineFadeAmountInfo = {
        .identifier = "LineFadeAmount",
        .name = "Line fade amount",
        .description = "The amount of the trail that should be faded. If the value is 0 "
            "then the trail will have no fading applied. A value of 0.6 will result in a "
            "trail where 60% of the extent of the trail will have fading applied to it. "
            "In other words, the 40% closest to the head of the trail will be solid and "
            "the rest will fade until completely transparent at the end of the trail. A "
            "value of 1 will result in a trail that starts fading immediately, becoming "
            "fully transparent by the end of the trail.This setting only applies if the "
            "'EnableFade' value is true. If it is false, this setting has no effect.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo LineWidthInfo = {
        .identifier = "LineWidth",
        .name = "Line width",
        .description = "Specifies the line width of the trail lines, if the selected "
            "rendering method includes lines. If the rendering mode is Points, this "
            "value is ignored.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 10.f,
            .minMax = { 1.f, 20.f }
        }
    };

    constexpr IntPropertyInfo PointSizeInfo = {
        .identifier = "PointSize",
        .name = "Point size",
        .description = "Specifies the base size of the points along the line, if the "
            "selected rendering method includes points. If the rendering mode is Lines, "
            "this value is ignored. If a subsampling of the values is performed, the "
            "subsampled values are half this size.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1,
            .minMax = { 1, 64 }
        }
    };

    constexpr OptionPropertyInfo RenderingModeInfo = {
        .identifier = "Rendering",
        .name = "Rendering mode",
        .description = "Determines how the trail should be rendered. If 'Lines' is "
            "selected, only the line part is visible, if 'Points' is selected, only the "
            "corresponding points (and subpoints) are shown. 'Lines+Points' shows both "
            "parts.",
        .visibility = Visibility::AdvancedUser
    };

    struct [[codegen::Dictionary(RenderableTrail)]] Parameters {
        // A translation used to compute locations along the path.
        Dictionary translation [[codegen::reference("core_translation")]];

        glm::vec3 color [[codegen::Info(LineColorInfo), codegen::color()]];

        std::optional<bool> enableFade [[codegen::Info(EnableFadeInfo)]];

        std::optional<float> lineLength
            [[codegen::Info(LineLengthInfo), codegen::inrange(0.f, 1.f)]];

        std::optional<float> lineFadeAmount
            [[codegen::Info(LineFadeAmountInfo), codegen::inrange(0.f, 1.f)]];

        std::optional<float> lineWidth
            [[codegen::Info(LineWidthInfo), codegen::greaterequal(0.f)]];

        std::optional<int> pointSize
            [[codegen::Info(PointSizeInfo), codegen::greaterequal(0)]];

        enum class RenderingMode {
            Lines,
            Points,
            LinesPoints [[codegen::key("Lines+Points")]],
            PointsLines [[codegen::key("Lines+Points")]]
        };
        std::optional<RenderingMode> renderingMode
            [[codegen::Info(RenderingModeInfo), codegen::key("Rendering")]];
    };
} // namespace
#include "renderabletrail_codegen.cpp"

namespace openspace {

Documentation RenderableTrail::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_trail",
        Renderable::Documentation()
    );
}

RenderableTrail::Appearance::Appearance()
    : PropertyOwner({
        "Appearance",
        "Appearance",
        "The appearance of the trail"
    })
    , lineColor(LineColorInfo)
    , useLineFade(EnableFadeInfo)
    , lineWidth(LineWidthInfo)
    , pointSize(PointSizeInfo)
    , renderingModes(RenderingModeInfo)
    , lineLength(LineLengthInfo)
    , lineFadeAmount(LineFadeAmountInfo)
{
    renderingModes.addOptions({
        { RenderingModeLines, "Lines" },
        { RenderingModePoints, "Points" },
        { RenderingModeLinesPoints, "Lines+Points" }
    });

    lineColor.setViewOption(Property::ViewOptions::Color);
    addProperty(lineColor);
    addProperty(lineWidth);
    addProperty(pointSize);
    addProperty(renderingModes);
    addProperty(useLineFade);
    addProperty(lineLength);
    addProperty(lineFadeAmount);
}

RenderableTrail::RenderableTrail(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _startTime(StartTimeInfo)
    , _endTime(EndTimeInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    setRenderBin(RenderBin::Overlay);
    addProperty(Fadeable::_opacity);

    _translation = Translation::createFromDictionary(p.translation);
    addPropertySubOwner(_translation.get());
    _translation->onParameterChange([this]() { _needsFullSweep = true; });

    _startTime.onChange([this]() { _needsFullSweep = true; });
    _endTime.onChange([this]() { _needsFullSweep = true; });

    _appearance.lineColor = p.color;
    _appearance.lineWidth = p.lineWidth.value_or(_appearance.lineWidth);
    _appearance.pointSize = p.pointSize.value_or(_appearance.pointSize);
    _appearance.useLineFade = p.enableFade.value_or(_appearance.useLineFade);
    _appearance.lineLength = p.lineLength.value_or(_appearance.lineLength);
    _appearance.lineFadeAmount = p.lineFadeAmount.value_or(_appearance.lineFadeAmount);

    if (p.renderingMode.has_value()) {
        switch (*p.renderingMode) {
            case Parameters::RenderingMode::Lines:
                _appearance.renderingModes = RenderingModeLines;
                break;
            case Parameters::RenderingMode::Points:
                _appearance.renderingModes = RenderingModePoints;
                break;
            case Parameters::RenderingMode::LinesPoints:
            case Parameters::RenderingMode::PointsLines:
                _appearance.renderingModes = RenderingModeLinesPoints;
                break;
        }
    }
    else {
        _appearance.renderingModes = RenderingModeLines;
    }

    addPropertySubOwner(_appearance);
}

void RenderableTrail::initialize() {
    Renderable::initialize();
    _translation->initialize();
}

void RenderableTrail::initializeGL() {
    ZoneScoped;

    _programObject = BaseModule::ProgramObjectManager.request(
        "EphemerisProgram",
        []() -> std::unique_ptr<opengl::ProgramObject> {
            return global::renderEngine->buildRenderProgram(
                "EphemerisProgram",
                absPath("${MODULE_BASE}/shaders/renderabletrail_vs.glsl"),
                absPath("${MODULE_BASE}/shaders/renderabletrail_fs.glsl")
            );
        }
    );

    opengl::updateUniformLocations(*_programObject, _uniformCache);
}

void RenderableTrail::deinitializeGL() {
    BaseModule::ProgramObjectManager.release(
        "EphemerisProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _programObject = nullptr;
}

glm::dvec3 RenderableTrail::translationPosition(Time time) const {
    // Use empty modelTransform (local coordinates) and time 0; previous frame time
    // doesn't matter
    const UpdateData data = { {}, time, Time(0.0) };
    // (2025-06-09, emmbr) No need to call update here, since it's only for caching the
    // position and kills the trail performance. If behavior changes or we add a
    // translation type that needs pre-update, we need add the update and address
    // performance
    //_translation->update(data);
    return _translation->position(data);
}

void RenderableTrail::createBuffers() {
    glCreateBuffers(1, &_renderInformation._vbo);
    glCreateBuffers(1, &_renderInformation._anchorBuffer);
    glCreateVertexArrays(1, &_renderInformation._vao);
    glVertexArrayVertexBuffer(
        _renderInformation._vao,
        0,
        _renderInformation._vbo,
        0,
        sizeof(glm::vec3)
    );

    glEnableVertexArrayAttrib(_renderInformation._vao, 0);
    glVertexArrayAttribFormat(_renderInformation._vao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_renderInformation._vao, 0, 0);
}

void RenderableTrail::deleteBuffers() {
    glDeleteVertexArrays(1, &_renderInformation._vao);
    glDeleteBuffers(1, &_renderInformation._vbo);
    glDeleteBuffers(1, &_renderInformation._ibo);
    glDeleteBuffers(1, &_renderInformation._anchorBuffer);
}

void RenderableTrail::rebaseChunk(int chunk, const glm::dvec3& anchor) {
    _anchors[chunk] = anchor;
    const int begin = chunk * ChunkSize;
    const int end = std::min(begin + ChunkSize, static_cast<int>(_positions.size()));
    for (int i = begin; i < end; i++) {
        _vertexArray[i] = glm::vec3(_positions[i] - anchor);
    }
}

void RenderableTrail::rebaseAllChunks() {
    const int nPositions = static_cast<int>(_positions.size());
    _vertexArray.resize(nPositions);
    _anchors.resize((nPositions + ChunkSize - 1) / ChunkSize);

    for (int chunk = 0; chunk < static_cast<int>(_anchors.size()); chunk++) {
        const int mid = std::min(chunk * ChunkSize + ChunkSize / 2, nPositions - 1);
        rebaseChunk(chunk, _positions[mid]);
    }
}

void RenderableTrail::updateTimeRange() {
    _startJ2000 = _startTime.value().empty() ? 0.0 : Time::convertTime(_startTime);
    _endJ2000 = _endTime.value().empty() ? 0.0 : Time::convertTime(_endTime);
}

void RenderableTrail::updateBoundingSphere() {
    glm::dvec3 maxVertex(-std::numeric_limits<double>::max());
    glm::dvec3 minVertex(std::numeric_limits<double>::max());
    for (const glm::dvec3& p : _positions) {
        maxVertex = glm::max(maxVertex, p);
        minVertex = glm::min(minVertex, p);
    }

    setBoundingSphere(glm::distance(maxVertex, minVertex) / 2.0);
}

void RenderableTrail::uploadAll(GLenum usage) {
    glNamedBufferData(
        _renderInformation._vbo,
        _vertexArray.size() * sizeof(glm::vec3),
        _vertexArray.data(),
        usage
    );
    glNamedBufferData(
        _renderInformation._anchorBuffer,
        _anchors.size() * sizeof(glm::dvec3),
        _anchors.data(),
        usage
    );
}

void RenderableTrail::uploadChunk(int chunk) {
    const int begin = chunk * ChunkSize;
    const int n = std::min(ChunkSize, static_cast<int>(_vertexArray.size()) - begin);
    glNamedBufferSubData(
        _renderInformation._vbo,
        begin * sizeof(glm::vec3),
        sizeof(glm::vec3) * n,
        _vertexArray.data() + begin
    );
    glNamedBufferSubData(
        _renderInformation._anchorBuffer,
        chunk * sizeof(glm::dvec3),
        sizeof(glm::dvec3),
        &_anchors[chunk]
    );
}

void RenderableTrail::render(const RenderData& data, RendererTasks&) {
    ZoneScoped;

    _programObject->activate();
    _programObject->setUniform(_uniformCache.opacity, opacity());

    const glm::dmat4 modelTransform = calcModelTransform(data);

    // We pass in the model view transformation matrix as double in order to maintain high
    // precision for vertices; especially for the trails, a high vertex precision is
    // necessary as they are usually far away from their reference
    _programObject->setUniform(
        _uniformCache.modelViewTransform,
        calcModelViewTransform(data, modelTransform)
    );
    _programObject->setUniform(
        _uniformCache.projectionTransform,
        data.camera.projectionMatrix()
    );

    _programObject->setUniform(_uniformCache.color, _appearance.lineColor);
    _programObject->setUniform(_uniformCache.useLineFade, _appearance.useLineFade);
    if (_appearance.useLineFade) {
        const float startPoint = 1.f - _appearance.lineLength;
        const float remainingRange = 1.f - startPoint;
        const float delta = remainingRange * _appearance.lineFadeAmount;
        const float endPoint = std::min(startPoint + delta, 1.f);
        _programObject->setUniform(_uniformCache.lineLength, startPoint);
        _programObject->setUniform(_uniformCache.lineFadeAmount, endPoint);
    }

    const int sorting = [](RenderInformation::VertexSorting s) {
        switch (s) {
            case RenderInformation::VertexSorting::NewestFirst: return 0;
            case RenderInformation::VertexSorting::OldestFirst: return 1;
            case RenderInformation::VertexSorting::NoSorting:   return 2;
            default:                                         throw MissingCaseException();
        }
    }(_renderInformation.sorting);

    // The vertex sorting method is used to tweak the fading along the trajectory
    _programObject->setUniform(_uniformCache.vertexSortingMethod, sorting);

    // The index buffer might be used, so we might need to start at an offset
    const int ringOffset = (_renderInformation._ibo == 0) ? 0 : _renderInformation.first;

    // This value is subtracted from the vertex id in the case of a potential ring buffer
    // (as used in RenderableTrailOrbit) to keep the first vertex at its brightest
    _programObject->setUniform(_uniformCache.idOffset, ringOffset);

    // The number of vertices is used to convert the vertex id to a [0,1] range for the
    // fading. The last vertex is not counted, so that the last segment ends at 1
    _programObject->setUniform(
        _uniformCache.nVertices,
        std::max(1, _renderInformation.count - 1)
    );
    _programObject->setUniform(_uniformCache.chunkSize, ChunkSize);
    _programObject->setUniform(_uniformCache.headVertex, _headVertex);
    _programObject->setUniform(_uniformCache.headPosition, _headPosition);

    std::array<GLint, 4> viewport;
    global::renderEngine->openglStateCache().viewport(viewport.data());
    _programObject->setUniform(
        _uniformCache.viewport,
        static_cast<float>(viewport[0]),
        static_cast<float>(viewport[1]),
        static_cast<float>(viewport[2]),
        static_cast<float>(viewport[3])
    );
    const float lineWidth =
        std::ceil((2.f * 1.f + _appearance.lineWidth) * std::sqrt(2.f));
    _programObject->setUniform(_uniformCache.lineWidth, lineWidth);

    glDepthMask(false);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE);

    const bool renderLines = (_appearance.renderingModes == RenderingModeLines) ||
                             (_appearance.renderingModes == RenderingModeLinesPoints);

    const bool renderPoints = (_appearance.renderingModes == RenderingModePoints) ||
                              (_appearance.renderingModes == RenderingModeLinesPoints);

    if (renderLines) {
        glLineWidth(lineWidth);
    }
    if (renderPoints) {
        // The stride parameter determines the distance between larger points and smaller
        // ones
        _programObject->setUniform(_uniformCache.stride, _renderInformation.stride);
        _programObject->setUniform(_uniformCache.pointSize, _appearance.pointSize);
        glEnable(GL_PROGRAM_POINT_SIZE);
    }

    // Fragile! Keep in sync with fragment shader
    enum RenderPhase {
        RenderPhaseLines = 0,
        RenderPhasePoints
    };

    glBindVertexArray(_renderInformation._vao);

    opengl::BufferBinding<opengl::bufferbinding::Buffer::ShaderStorage> anchorBinding;
    glBindBufferBase(
        GL_SHADER_STORAGE_BUFFER,
        anchorBinding.bindingNumber(),
        _renderInformation._anchorBuffer
    );
    _programObject->setSsboBinding("ChunkAnchors", anchorBinding.bindingNumber());

    // Subclasses of this renderer might be using the index array or might not be so we
    // check if there is data available and if there isn't, we use the glDrawArrays draw
    // call; otherwise the glDrawElements
    const auto draw = [this](GLenum mode) {
        if (_renderInformation._ibo == 0) {
            glDrawArrays(mode, _renderInformation.first, _renderInformation.count);
        }
        else {
            glDrawElements(
                mode,
                _renderInformation.count,
                GL_UNSIGNED_INT,
                reinterpret_cast<void*>(_renderInformation.first * sizeof(unsigned int))
            );
        }
    };

    if (renderLines) {
        _programObject->setUniform(_uniformCache.renderPhase, RenderPhaseLines);
        draw(GL_LINE_STRIP);
    }
    if (renderPoints) {
        _programObject->setUniform(_uniformCache.renderPhase, RenderPhasePoints);
        draw(GL_POINTS);
        glDisable(GL_PROGRAM_POINT_SIZE);
    }

    glBindVertexArray(0);

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();

    _programObject->deactivate();
}

} // namespace openspace
