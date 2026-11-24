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
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    setRenderBin(RenderBin::Overlay);
    addProperty(Fadeable::_opacity);

    _translation = Translation::createFromDictionary(p.translation);
    addPropertySubOwner(_translation.get());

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

void RenderableTrail::internalRender(bool renderLines, bool renderPoints,
                                     const RenderData& data,
                                     const glm::dmat4& modelTransform,
                                     RenderInformation& info, int nVertices,
                                     int ringOffset, bool useSplitRenderMode,
                                     int numberOfUniqueVertices, int floatingOffset)
{
    ZoneScoped;

    // We pass in the model view transformation matrix as double in order to maintain high
    // precision for vertices; especially for the trails, a high vertex precision is
    // necessary as they are usually far away from their reference
    const glm::dmat4 modelViewTransform = calcModelViewTransform(data, modelTransform);
    _programObject->setUniform(
        _uniformCache.modelViewTransform,
        modelViewTransform * info._localTransform
    );

    const int sorting = [](RenderInformation::VertexSorting s) {
        switch (s) {
            case RenderInformation::VertexSorting::NewestFirst: return 0;
            case RenderInformation::VertexSorting::OldestFirst: return 1;
            case RenderInformation::VertexSorting::NoSorting:   return 2;
            default:                                         throw MissingCaseException();
        }
    }(info.sorting);

    // The vertex sorting method is used to tweak the fading along the trajectory
    _programObject->setUniform(_uniformCache.vertexSortingMethod, sorting);

    // This value is subtracted from the vertex id in the case of a potential ring buffer
    // (as used in RenderableTrailOrbit) to keep the first vertex at its brightest
    _programObject->setUniform(_uniformCache.idOffset, ringOffset);

    _programObject->setUniform(_uniformCache.nVertices, nVertices);
    _programObject->setUniform(_uniformCache.floatingOffset, floatingOffset);
    _programObject->setUniform(_uniformCache.chunkSize, info.chunkSize);
    _programObject->setUniform(_uniformCache.useSplitRenderMode, useSplitRenderMode);
    _programObject->setUniform(
        _uniformCache.numberOfUniqueVertices,
        numberOfUniqueVertices
    );

    std::array<GLint, 4> viewport;
    global::renderEngine->openglStateCache().viewport(viewport.data());
    _programObject->setUniform(
        _uniformCache.viewport,
        static_cast<float>(viewport[0]),
        static_cast<float>(viewport[1]),
        static_cast<float>(viewport[2]),
        static_cast<float>(viewport[3])
    );
    _programObject->setUniform(
        _uniformCache.lineWidth,
        std::ceil((2.f * 1.f + _appearance.lineWidth) * std::sqrt(2.f))
    );

    if (renderPoints) {
        // The stride parameter determines the distance between larger points and smaller
        // ones
        _programObject->setUniform(_uniformCache.stride, info.stride);
        _programObject->setUniform(_uniformCache.pointSize, _appearance.pointSize);
    }

    // Fragile! Keep in sync with fragment shader
    enum RenderPhase {
        RenderPhaseLines = 0,
        RenderPhasePoints
    };

    glBindVertexArray(info._vao);

    opengl::BufferBinding<opengl::bufferbinding::Buffer::ShaderStorage> anchorBinding;
    if (info.chunkSize > 0) {
        glBindBufferBase(
            GL_SHADER_STORAGE_BUFFER,
            anchorBinding.bindingNumber(),
            info._anchorBuffer
        );
        _programObject->setSsboBinding("ChunkAnchors", anchorBinding.bindingNumber());
    }

    if (renderLines) {
        _programObject->setUniform(_uniformCache.renderPhase, RenderPhaseLines);
        // Subclasses of this renderer might be using the index array or might now be so
        // we check if there is data available and if there isn't, we use the glDrawArrays
        // draw call; otherwise the glDrawElements
        if (info._ibo == 0) {
            glDrawArrays(
                GL_LINE_STRIP,
                info.first,
                info.count
            );
        }
        else {
            glDrawElements(
                GL_LINE_STRIP,
                info.count,
                GL_UNSIGNED_INT,
                reinterpret_cast<void*>(info.first * sizeof(unsigned int))
            );
        }
    }
    if (renderPoints) {
        // Subclasses of this renderer might be using the index array or might now be so
        // we check if there is data available and if there isn't, we use the glDrawArrays
        // draw call; otherwise the glDrawElements
        _programObject->setUniform(_uniformCache.renderPhase, RenderPhasePoints);
        if (info._ibo == 0) {
            glDrawArrays(GL_POINTS, info.first, info.count);
        }
        else {
            glDrawElements(
                GL_POINTS,
                info.count,
                GL_UNSIGNED_INT,
                reinterpret_cast<void*>(info.first * sizeof(unsigned int))
            );
        }
    }
}

void RenderableTrail::render(const RenderData& data, RendererTasks&) {
    ZoneScoped;

    _programObject->activate();
    _programObject->setUniform(_uniformCache.opacity, opacity());

    const glm::dmat4 modelTransform = calcModelTransform(data);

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

    glDepthMask(false);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE);

    const bool renderLines = (_appearance.renderingModes == RenderingModeLines) ||
                             (_appearance.renderingModes == RenderingModeLinesPoints);

    const bool renderPoints = (_appearance.renderingModes == RenderingModePoints) ||
                              (_appearance.renderingModes == RenderingModeLinesPoints);

    if (renderLines) {
        glLineWidth(std::ceil((2.f * 1.f + _appearance.lineWidth) * std::sqrt(2.f)));
    }
    if (renderPoints) {
        glEnable(GL_PROGRAM_POINT_SIZE);
    }

    // The combined size of vertices; -1 because we duplicate the penultimate point
    const int totalNumber = _primaryRenderInformation.count +
                            _floatingRenderInformation.count - 1;

    // The primary information might use an index buffer, so we might need to start at an
    // offset
    const int primaryOffset = (_primaryRenderInformation._ibo == 0) ?
        0 :
        _primaryRenderInformation.first;

    // Culling
    //const glm::dvec3 trailPosWorld = glm::dvec3(
    //    modelTransform * _primaryRenderInformation._localTransform *
    //    glm::dvec4(0.0, 0.0, 0.0, 1.0)
    //);
    //const double distance = glm::distance(trailPosWorld, data.camera.eyePositionVec3());

    //if (distance > boundingSphere() * DISTANCE_CULLING_RADII) {
    //    // Reset
    //    global::renderEngine->openglStateCache().resetBlendState();
    //    global::renderEngine->openglStateCache().resetDepthState();
    //    return;
    //}

    if (_useSplitRenderMode) {
        // Splits the trail up into three parts for more accurate rendering of
        // RenderableTrailTrajectory trails

        internalRender(
            renderLines,
            renderPoints,
            data,
            modelTransform,
            _primaryRenderInformation,
            _primaryRenderInformation.count,
            _primaryRenderInformation.first,
            _useSplitRenderMode,
            _nUniqueVertices
        );

        const int floatingOffset = std::max(0, _primaryRenderInformation.count - 1);
        internalRender(
            renderLines,
            renderPoints,
            data,
            modelTransform,
            _floatingRenderInformation,
            _floatingRenderInformation.count,
            _floatingRenderInformation.first,
            _useSplitRenderMode,
            _nUniqueVertices,
            floatingOffset
        );

        const int offset = (_floatingRenderInformation.count > 0) ? 1 : 0;
        internalRender(
            renderLines,
            renderPoints,
            data,
            modelTransform,
            _secondaryRenderInformation,
            _secondaryRenderInformation.count,
            _secondaryRenderInformation.first,
            _useSplitRenderMode,
            _nUniqueVertices,
            offset
        );

    }
    else {
        // Render the primary batch of vertices
        internalRender(
            renderLines,
            renderPoints,
            data,
            modelTransform,
            _primaryRenderInformation,
            totalNumber,
            primaryOffset
        );

        // The secondary batch is optional. We need to check whether we have any data
        if (_floatingRenderInformation._vao != 0 && _floatingRenderInformation.count != 0)
        {
            internalRender(
                renderLines,
                renderPoints,
                data,
                modelTransform,
                _floatingRenderInformation,
                totalNumber,
                // -1 because we duplicate the penultimate point between the vertices
                -(primaryOffset + _primaryRenderInformation.count - 1)
            );
        }
    }


    if (renderPoints) {
        glDisable(GL_PROGRAM_POINT_SIZE);
    }

    glBindVertexArray(0);

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();

    _programObject->deactivate();
}

} // namespace openspace
