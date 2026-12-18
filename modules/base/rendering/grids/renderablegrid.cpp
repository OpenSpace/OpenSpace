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

#include <modules/base/rendering/grids/renderablegrid.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/glm.h>
#include <openspace/misc/dictionary.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/rendering/relativetoeye.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/updatestructures.h>
#include <cmath>

namespace {
    using namespace openspace;

    constexpr Vec3PropertyInfo ColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "The color of the grid lines.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.5f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr Vec3PropertyInfo HighlightColorInfo = {
        .identifier = "HighlightColor",
        .name = "Highlight color",
        .description = "The color of the highlighted lines in the grid.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.8f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr IVec2PropertyInfo SegmentsInfo = {
        .identifier = "Segments",
        .name = "Number of segments",
        .description = "The number of segments to split the grid into, in each direction "
            "(x and y).",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::uvec2(10),
            .minMax = { glm::uvec2(1), glm::uvec2(200) }
        }
    };

    constexpr IVec2PropertyInfo HighlightRateInfo = {
        .identifier = "HighlightRate",
        .name = "Highlight rate",
        .description = "The rate that the columns and rows are highlighted, counted with "
            "respect to the center of the grid. If the number of segments in the grid is "
            "odd, the highlighting might be offset from the center.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::uvec2(0),
            .minMax = { glm::uvec2(0), glm::uvec2(200) }
        }
    };

    constexpr FloatPropertyInfo LineWidthInfo = {
        .identifier = "LineWidth",
        .name = "Line width",
        .description = "The width of the grid lines. The larger number, the thicker the "
            "lines.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.5f,
            .minMax = { 1.f, 20.f }
        }
    };

    constexpr FloatPropertyInfo HighlightLineWidthInfo = {
        .identifier = "HighlightLineWidth",
        .name = "Highlight line width",
        .description = "The width of the highlighted grid lines. The larger number, the "
            "thicker the lines.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.5f,
            .minMax = { 1.f, 20.f }
        }
    };

    constexpr Vec2PropertyInfo SizeInfo = {
        .identifier = "Size",
        .name = "Grid size",
        .description = "The size of the grid (in the x and y direction), given in "
            "meters.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec2(1.f),
            .minMax = { glm::vec2(1.f), glm::vec2(1e11f) }
        }
    };

    constexpr PropertyOwner::PropertyOwnerInfo LabelsInfo = {
        .identifier = "Labels",
        .name = "Labels",
        .description = "The labels for the grid."
    };

    // Creates a planar grid, that can be useful to for example illustrate distances in 3D
    // space.
    //
    // The grid is created by specifying a size and how many segments to split each
    // dimension into. A secondary color can be used to highlight grid lines with a given
    // interval.
    struct [[codegen::Dictionary(RenderableGrid)]] Parameters {
        std::optional<glm::vec3> color [[codegen::Info(ColorInfo), codegen::color()]];

        std::optional<glm::vec3> highlightColor
            [[codegen::Info(HighlightColorInfo), codegen::color()]];

        std::optional<glm::ivec2> segments
            [[codegen::Info(SegmentsInfo), codegen::greater(glm::ivec2(0))]];

        std::optional<glm::ivec2> highlightRate
            [[codegen::Info(HighlightRateInfo), codegen::greater(glm::ivec2(0))]];

        std::optional<float> lineWidth
            [[codegen::Info(LineWidthInfo), codegen::greaterequal(0.f)]];

        std::optional<float> highlightLineWidth
            [[codegen::Info(HighlightLineWidthInfo), codegen::greaterequal(0.f)]];

        std::optional<glm::vec2> size [[codegen::Info(SizeInfo)]];

        std::optional<Dictionary> labels
            [[codegen::Info(LabelsInfo), codegen::reference("core_labelscomponent")]];
    };
} // namespace
#include "renderablegrid_codegen.cpp"

namespace openspace {

Documentation RenderableGrid::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_grid",
        Renderable::Documentation()
    );
}

RenderableGrid::RenderableGrid(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _color(ColorInfo)
    , _highlightColor(HighlightColorInfo)
    , _segments(SegmentsInfo)
    , _highlightRate(HighlightRateInfo)
    , _lineWidth(LineWidthInfo)
    , _highlightLineWidth(HighlightLineWidthInfo)
    , _size(SizeInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    _color = p.color.value_or(_color);
    _color.setViewOption(Property::ViewOptions::Color);
    addProperty(_color);

    // If no highlight color is specified then use the base color
    _highlightColor = p.highlightColor.value_or(_color);
    _highlightColor.setViewOption(Property::ViewOptions::Color);
    addProperty(_highlightColor);

    _segments = p.segments.value_or(_segments);
    _segments.onChange([this]() { _gridIsDirty = true; });
    addProperty(_segments);

    _highlightRate = p.highlightRate.value_or(_highlightRate);
    _highlightRate.onChange([this]() { _gridIsDirty = true; });
    addProperty(_highlightRate);

    _lineWidth = p.lineWidth.value_or(_lineWidth);
    addProperty(_lineWidth);

    // If no highlight line width is specified then use the base line width
    _highlightLineWidth = p.highlightLineWidth.value_or(_lineWidth);
    addProperty(_highlightLineWidth);

    _size.setExponent(10.f);
    _size = p.size.value_or(_size);
    _size.onChange([this]() { _gridIsDirty = true; });
    addProperty(_size);

    if (p.labels.has_value()) {
        _labels = std::make_unique<LabelsComponent>(*p.labels);
        _hasLabels = true;
        addPropertySubOwner(_labels.get());
        // Fading of the labels should also depend on the fading of the Renderable
        _labels->setParentFadeable(this);
    }
}

void RenderableGrid::initialize() {
    if (_hasLabels) {
        _labels->initialize();
    }
}

void RenderableGrid::initializeGL() {
    _gridProgram = BaseModule::ProgramObjectManager.request(
        "GridProgram",
        []() -> std::unique_ptr<opengl::ProgramObject> {
            return global::renderEngine->buildRenderProgram(
                "GridProgram",
                absPath("${MODULE_BASE}/shaders/grid_vs.glsl"),
                absPath("${MODULE_BASE}/shaders/grid_fs.glsl")
            );
        }
    );

    glCreateVertexArrays(1, &_vao);
    glEnableVertexArrayAttrib(_vao, 0);
    glVertexArrayAttribFormat(_vao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 0, 0);

    glCreateVertexArrays(1, &_highlightVao);
    glEnableVertexArrayAttrib(_highlightVao, 0);
    glVertexArrayAttribFormat(_highlightVao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_highlightVao, 0, 0);
}

void RenderableGrid::deinitializeGL() {
    glDeleteVertexArrays(1, &_vao);
    glDeleteVertexArrays(1, &_highlightVao);

    glDeleteBuffers(1, &_vbo);
    glDeleteBuffers(1, &_highlightVbo);

    BaseModule::ProgramObjectManager.release(
        "GridProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _gridProgram = nullptr;
}

void RenderableGrid::render(const RenderData& data, RendererTasks&) {
    _gridProgram->activate();

    const glm::dmat4 modelTransform = calcModelTransform(data);
    const glm::dmat4 modelViewTransform = calcModelViewTransform(data, modelTransform);

    const glm::dmat4 projectionMatrix = data.camera.projectionMatrix();

    const glm::dmat4 modelViewProjectionMatrix = projectionMatrix * modelViewTransform;

    const glm::vec3 lookup = data.camera.lookUpVectorWorldSpace();
    const glm::vec3 viewDirection = data.camera.viewDirectionWorldSpace();
    glm::vec3 right = glm::cross(viewDirection, lookup);
    const glm::vec3 up = glm::cross(right, viewDirection);

    const glm::mat4 worldToModelTransform = glm::inverse(modelTransform);
    glm::vec3 orthoRight = glm::normalize(
        glm::vec3(worldToModelTransform * glm::vec4(right, 0.0))
    );

    if (orthoRight == glm::vec3(0.0)) {
        const glm::vec3 otherVector = glm::vec3(lookup.y, lookup.x, lookup.z);
        right = glm::cross(viewDirection, otherVector);
        orthoRight = glm::normalize(
            glm::vec3(worldToModelTransform * glm::vec4(right, 0.0))
        );
    }

    const RelativeToEye rte = relativeToEye(modelViewTransform);
    _gridProgram->setUniform("modelView", rte.transform);
    _gridProgram->setUniform("eyeHigh", rte.eyeHigh);
    _gridProgram->setUniform("eyeLow", rte.eyeLow);
    _gridProgram->setUniform("projection", data.camera.projectionMatrix());
    _gridProgram->setUniform("opacity", opacity());
    _gridProgram->setUniform("gridColor", _color);

    glLineWidth(_lineWidth);
    glEnablei(GL_BLEND, 0);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glEnable(GL_LINE_SMOOTH);
    glEnable(GL_DEPTH_TEST);

    // Render minor grid
    glBindVertexArray(_vao);
    glDrawArrays(_mode, 0, static_cast<GLsizei>(_varray.size()));

    // Render major grid
    glLineWidth(_highlightLineWidth);
    _gridProgram->setUniform("gridColor", _highlightColor);

    glBindVertexArray(_highlightVao);
    glDrawArrays(_mode, 0, static_cast<GLsizei>(_highlightArray.size()));
    glBindVertexArray(0);
    _gridProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetLineState();
    global::renderEngine->openglStateCache().resetDepthState();

    // Draw labels
    if (_hasLabels && _labels->enabled()) {
        const glm::vec3 orthoUp = glm::normalize(
            glm::vec3(worldToModelTransform * glm::dvec4(up, 0.0))
        );
        _labels->render(data, modelViewProjectionMatrix, orthoRight, orthoUp);
    }
}

void RenderableGrid::update(const UpdateData&) {
    if (!_gridIsDirty) [[likely]] {
        return;
    }

    // The positions are calculated in double precision, but stored as floats
    auto vertex = [](double x, double y) -> Vertex {
        return { static_cast<float>(x), static_cast<float>(y), 0.f };
    };

    const glm::dvec2 halfSize = static_cast<glm::dvec2>(_size.value()) / 2.0;
    const glm::uvec2 nSegments = _segments.value();
    const glm::dvec2 step =
        static_cast<glm::dvec2>(_size.value()) / static_cast<glm::dvec2>(nSegments);

    const int nLines = (2 * nSegments.x * nSegments.y) + nSegments.x + nSegments.y;
    const int nVertices = 2 * nLines;
    _varray.clear();
    _varray.reserve(nVertices);
    _highlightArray.clear();
    _highlightArray.reserve(nVertices);
    // OBS! Could be optimized further by removing duplicate vertices

    // If the number of segments are uneven the center won't be completely centered
    const glm::uvec2 center = glm::uvec2(nSegments.x / 2.f, nSegments.y / 2.f);
    for (unsigned int i = 0; i < nSegments.x; i++) {
        for (unsigned int j = 0; j < nSegments.y; j++) {
            const double y0 = -halfSize.y + j * step.y;
            const double y1 = y0 + step.y;

            const double x0 = -halfSize.x + i * step.x;
            const double x1 = x0 + step.x;

            // Line in y direction
            bool shouldHighlight = false;
            if (_highlightRate.value().x != 0) {
                const int dist = abs(static_cast<int>(i) - static_cast<int>(center.x));
                const int rest = dist % _highlightRate.value().x;
                shouldHighlight = rest == 0;
            }

            if (shouldHighlight) {
                _highlightArray.push_back(vertex(x0, y0));
                _highlightArray.push_back(vertex(x0, y1));
            }
            else {
                _varray.push_back(vertex(x0, y0));
                _varray.push_back(vertex(x0, y1));
            }

            // Line in x direction
            shouldHighlight = false;
            if (_highlightRate.value().y != 0) {
                const int dist = abs(static_cast<int>(j) - static_cast<int>(center.y));
                const int rest = dist % _highlightRate.value().y;
                shouldHighlight = abs(rest) == 0;
            }

            if (shouldHighlight) {
                _highlightArray.push_back(vertex(x0, y0));
                _highlightArray.push_back(vertex(x1, y0));
            }
            else {
                _varray.push_back(vertex(x0, y0));
                _varray.push_back(vertex(x1, y0));
            }
        }
    }

    // Last x row
    for (unsigned int i = 0; i < nSegments.x; i++) {
        const double x0 = -halfSize.x + i * step.x;
        const double x1 = x0 + step.x;

        bool shouldHighlight = false;
        if (_highlightRate.value().y != 0) {
            const int dist = std::abs(
                static_cast<int>(nSegments.y) - static_cast<int>(center.y)
            );
            const int rest = dist % _highlightRate.value().y;
            shouldHighlight = std::abs(rest) == 0;
        }

        if (shouldHighlight) {
            _highlightArray.push_back(vertex(x0, halfSize.y));
            _highlightArray.push_back(vertex(x1, halfSize.y));
        }
        else {
            _varray.push_back(vertex(x0, halfSize.y));
            _varray.push_back(vertex(x1, halfSize.y));
        }
    }

    // Last y col
    for (unsigned int j = 0; j < nSegments.y; j++) {
        const double y0 = -halfSize.y + j * step.y;
        const double y1 = y0 + step.y;

        bool shouldHighlight = false;
        if (_highlightRate.value().x != 0) {
            const int dist = std::abs(
                static_cast<int>(nSegments.x) - static_cast<int>(center.x)
            );
            const int rest = dist % _highlightRate.value().x;
            shouldHighlight = std::abs(rest) == 0;
        }
        if (shouldHighlight) {
            _highlightArray.push_back(vertex(halfSize.x, y0));
            _highlightArray.push_back(vertex(halfSize.x, y1));
        }
        else {
            _varray.push_back(vertex(halfSize.x, y0));
            _varray.push_back(vertex(halfSize.x, y1));
        }
    }

    setBoundingSphere(glm::length(glm::dvec2(halfSize)));

    glDeleteBuffers(1, &_vbo);
    glCreateBuffers(1, &_vbo);
    glNamedBufferStorage(
        _vbo,
        _varray.size() * sizeof(Vertex),
        _varray.data(),
        GL_NONE_BIT
    );
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, sizeof(Vertex));

    glDeleteBuffers(1, &_highlightVbo);
    if (!_highlightArray.empty()) {
        glCreateBuffers(1, &_highlightVbo);
        glNamedBufferStorage(
            _highlightVbo,
            _highlightArray.size() * sizeof(Vertex),
            _highlightArray.data(),
            GL_NONE_BIT
        );
        glVertexArrayVertexBuffer(_highlightVao, 0, _highlightVbo, 0, sizeof(Vertex));
    }
}

} // namespace openspace
