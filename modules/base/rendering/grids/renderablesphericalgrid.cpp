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

#include <modules/base/rendering/grids/renderablesphericalgrid.h>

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
#include <algorithm>
#include <cmath>
#include <optional>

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

    constexpr IntPropertyInfo LongSegmentsInfo = {
        .identifier = "LongSegments",
        .name = "Number of longitudinal segments",
        .description = "The number of longitudinal segments the sphere is split into. "
            "Determines the resolution of the rendered sphere in a left/right direction "
            "when looking straight at the equator.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 36,
            .minMax = { 4, 200 }
        }
    };

    constexpr IntPropertyInfo LatSegmentsInfo = {
        .identifier = "LatSegments",
        .name = "Number of latitudinal segments",
        .description = "The number of latitudinal segments the sphere is split into. "
            "Determines the resolution of the rendered sphere in a up/down direction "
            "when looking straight at the equator.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 18,
            .minMax = { 4, 200 }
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

    constexpr PropertyOwner::PropertyOwnerInfo LabelsInfo = {
        .identifier = "Labels",
        .name = "Labels",
        .description = "The labels for the grid."
    };

    // Creates a grid with a spherical shape, given a number of segments in the latitude
    // and longitude direction.
    //
    // Note that the sphere will always be given a radius of one meter. To change its
    // size, use a `Scale` transform, such as the [StaticScale](#base_scale_static).
    //
    // The grid may be split up into equal segments in both directions using the
    // `Segments` parameter, or different number of segments in the latitudal and
    // longtudal direction using the `LatSegments` and `LongSegments` parameters.
    struct [[codegen::Dictionary(RenderableSphericalGrid)]] Parameters {
        std::optional<glm::vec3> color [[codegen::Info(ColorInfo), codegen::color()]];

        std::optional<int> longSegments
            [[codegen::Info(LongSegmentsInfo), codegen::greater(0)]];

        std::optional<int> latSegments
            [[codegen::Info(LatSegmentsInfo), codegen::greater(0)]];

        // The number of segments the sphere is split into. Determines the resolution of
        // the rendered sphere. Should be an even value (if an odd value is provided, the
        // value will be set to the new value minus one). Setting this value is equal to
        // setting `LongSegments` and `LatSegments` to the same value. If this value is
        // specified, it will overwrite the values provided in `LongSegments` and
        // `LatSegments`.
        std::optional<int> segments [[codegen::greater(0)]];

        std::optional<float> lineWidth
            [[codegen::Info(LineWidthInfo), codegen::greaterequal(0.f)]];

        std::optional<Dictionary> labels
            [[codegen::Info(LabelsInfo), codegen::reference("core_labelscomponent")]];
    };
} // namespace
#include "renderablesphericalgrid_codegen.cpp"

namespace openspace {

Documentation RenderableSphericalGrid::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_sphericalgrid",
        Renderable::Documentation()
    );
}

RenderableSphericalGrid::RenderableSphericalGrid(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _gridProgram(nullptr)
    , _color(ColorInfo)
    , _longSegments(LongSegmentsInfo)
    , _latSegments(LatSegmentsInfo)
    , _lineWidth(LineWidthInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    _color = p.color.value_or(_color);
    _color.setViewOption(Property::ViewOptions::Color);
    addProperty(_color);

    auto gridDirty = [this]() {
        _longSegments = std::max<int>(_longSegments, 3);
        _latSegments = std::max<int>(_latSegments, 3);
        _gridIsDirty = true;
    };
    _longSegments = p.segments.value_or(p.longSegments.value_or(_longSegments));
    _longSegments.onChange(gridDirty);
    addProperty(_longSegments);

    // In all use-cases of this variable, we are actually +1 this value. This is a
    // side-effect of how the individual vertices are being generated. The goal is to make
    // the user-facing value intuitive. With the +1 the number the user choose is actually
    // the number of segments and behaves the same way as the longitudinal segments
    _latSegments = p.segments.value_or(p.latSegments.value_or(_latSegments));
    _latSegments.onChange(gridDirty);
    addProperty(_latSegments);

    _lineWidth = p.lineWidth.value_or(_lineWidth);
    addProperty(_lineWidth);

    // Radius is always 1
    setBoundingSphere(1.0);

    if (p.labels.has_value()) {
        _labels = std::make_unique<LabelsComponent>(*p.labels);
        _hasLabels = true;
        addPropertySubOwner(_labels.get());
        // Fading of the labels should also depend on the fading of the Renderable
        _labels->setParentFadeable(this);
    }
}

void RenderableSphericalGrid::initialize() {
    if (_hasLabels) {
        _labels->initialize();
    }
}

void RenderableSphericalGrid::initializeGL() {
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
}

void RenderableSphericalGrid::deinitializeGL() {
    glDeleteVertexArrays(1, &_vao);
    glDeleteBuffers(1, &_vbo);

    BaseModule::ProgramObjectManager.release(
        "GridProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _gridProgram = nullptr;
}

void RenderableSphericalGrid::render(const RenderData& data, RendererTasks&) {
    _gridProgram->activate();

    auto [modelTransform, modelViewTransform, modelViewProjectionTransform] =
        calcAllTransforms(data);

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

    glBindVertexArray(_vao);

    // Render latitude rings
    glMultiDrawArrays(
        GL_LINE_LOOP,
        _latitudeRenderInfo.first.data(),
        _latitudeRenderInfo.count.data(),
        (_latSegments + 1)
    );

    // Render longitude segments
    glMultiDrawArrays(
        GL_LINE_STRIP,
        _longitudeRenderInfo.first.data(),
        _longitudeRenderInfo.count.data(),
        _longSegments
    );

    glBindVertexArray(0);

    _gridProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetLineState();
    global::renderEngine->openglStateCache().resetDepthState();

    // Draw labels
    if (_hasLabels && _labels->enabled()) {
        const glm::vec3 lookup = data.camera.lookUpVectorWorldSpace();
        const glm::vec3 viewDirection = data.camera.viewDirectionWorldSpace();
        glm::vec3 right = glm::cross(viewDirection, lookup);
        const glm::vec3 up = glm::cross(right, viewDirection);

        const glm::dmat4 worldToModelTransform = glm::inverse(modelTransform);
        glm::vec3 orthoRight = glm::normalize(
            glm::vec3(worldToModelTransform * glm::vec4(right, 0.f))
        );

        if (orthoRight == glm::vec3(0.f)) {
            const glm::vec3 otherVector = glm::vec3(lookup.y, lookup.x, lookup.z);
            right = glm::cross(viewDirection, otherVector);
            orthoRight = glm::normalize(
                glm::vec3(worldToModelTransform * glm::vec4(right, 0.f))
            );
        }
        const glm::vec3 orthoUp = glm::normalize(
            glm::vec3(worldToModelTransform * glm::dvec4(up, 0.0))
        );
        _labels->render(data, modelViewProjectionTransform, orthoRight, orthoUp);
    }

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetLineState();
    global::renderEngine->openglStateCache().resetDepthState();
}

void RenderableSphericalGrid::update(const UpdateData&) {
    if (!_gridIsDirty) [[likely]] {
        return;
    }

    // Instead of using an element buffer which didn't save that much memory and just
    // caused some indirections, we are creating two sets of vertices in the same vertex
    // buffer in this function. First all of the vertices for the longitudinal rings, one
    // ring after another. After that it is all the vertices for the latitudinal arcs, one
    // arc after another

    // * 2 since we store all vertices twice
    const unsigned int vertSize = _longSegments * (_latSegments + 1) * 2;
    std::vector<Vertex> vert;
    vert.reserve(vertSize);
    for (int lat = 0; lat < (_latSegments + 1); lat++) {
        for (int lng = 0; lng < _longSegments; lng++) {
            // Inclination angle (north to south)
            const float theta =
                static_cast<float>(lat) / static_cast<float>(_latSegments) *
                glm::pi<float>(); // 0 -> PI

            // Azimuth angle (east to west)
            // Dividing by one segment more as the points for 0 and 2*pi are identical
            const float phi =
                static_cast<float>(lng) / static_cast<float>(_longSegments) *
                2.f * glm::pi<float>();  // 0 -> 2*PI

            const float x = std::sin(phi) * std::sin(theta);  //
            const float y = std::cos(phi) * std::sin(theta);  //
            const float z = std::cos(theta);                  // up
            vert.push_back({ x, y, z });
        }
    }

    // Create the render info struct to be able to render the longitude rings using
    // glMultiDrawArrays in the render function
    _latitudeRenderInfo.first.clear();
    _latitudeRenderInfo.count.clear();
    for (int i = 0; i < (_latSegments + 1); i++) {
        _latitudeRenderInfo.first.push_back(i * _longSegments);
        _latitudeRenderInfo.count.push_back(_longSegments);
    }

    // Create the duplicate vertex entries to efficiently render the latitude arcs. We
    // take every vertex in a longitude segment and connect it to the same index along all
    // latitude arcs
    for (int lng = 0; lng < _longSegments; lng++) {
        for (int lat = 0; lat < (_latSegments + 1); lat++) {
            Vertex v = vert[lat * _longSegments + lng];
            vert.push_back(v);
        }
    }

    // Create the render info struct to be able to render the latitude arcs using
    // glMultiDrawArrays in the render function. The `base` is the offset to make this
    // render call use the vertices that are in the second "block" of the VBO
    _longitudeRenderInfo.first.clear();
    _longitudeRenderInfo.count.clear();
    const int base = _longSegments * (_latSegments + 1);
    for (int i = 0; i < _longSegments; i++) {
        _longitudeRenderInfo.first.push_back(i * (_latSegments + 1) + base);
        _longitudeRenderInfo.count.push_back(_latSegments + 1);
    }

    glDeleteBuffers(1, &_vbo);
    glCreateBuffers(1, &_vbo);
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, sizeof(Vertex));
    glNamedBufferStorage(_vbo, vertSize * sizeof(Vertex), vert.data(), GL_NONE_BIT);

    _gridIsDirty = false;
}

} // namespace openspace
