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

#include <modules/base/rendering/grids/renderableboxgrid.h>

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
#include <memory>

namespace {
    using namespace openspace;

    constexpr Vec3PropertyInfo ColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "The color used for the grid lines.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.5f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo LineWidthInfo = {
        .identifier = "LineWidth",
        .name = "Line width",
        .description = "The width of the grid lines. The larger number, the thicker the "
            "lines.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.5f,
            .minMax = { 1.f, 20.f }
        }
    };

    constexpr Vec3PropertyInfo SizeInfo = {
        .identifier = "Size",
        .name = "Grid size",
        .description = "The size of each dimension of the box, in meters.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec3(1.f),
            .minMax = { glm::vec3(0.0001f), glm::vec3(100.f) }
        }
    };

    // Creates a 3D box that is rendered using grid lines.
    //
    // Per default the box is given a uniform size of 1x1x1 meters. It can then be scaled
    // to the desired size. Alternatively, the size in each dimension can be specified.
    struct [[codegen::Dictionary(RenderableBoxGrid)]] Parameters {
        std::optional<glm::vec3> color [[codegen::Info(ColorInfo), codegen::color()]];

        std::optional<float> lineWidth
            [[codegen::Info(LineWidthInfo), codegen::greaterequal(0.f)]];

        std::optional<glm::vec3> size [[codegen::Info(SizeInfo)]];
    };
} // namespace
#include "renderableboxgrid_codegen.cpp"

namespace openspace {

Documentation RenderableBoxGrid::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_boxgrid",
        Renderable::Documentation()
    );
}

RenderableBoxGrid::RenderableBoxGrid(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _color(ColorInfo)
    , _lineWidth(LineWidthInfo)
    , _size(SizeInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    _color = p.color.value_or(_color);
    _color.setViewOption(Property::ViewOptions::Color);
    addProperty(_color);

    _lineWidth = p.lineWidth.value_or(_lineWidth);
    addProperty(_lineWidth);

    _size = p.size.value_or(_size);
    _size.onChange([this]() { _gridIsDirty = true; });
    addProperty(_size);
}

void RenderableBoxGrid::initializeGL() {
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

    glCreateBuffers(1, &_vbo);
    glNamedBufferStorage(_vbo, 16 * sizeof(Vertex), nullptr, GL_DYNAMIC_STORAGE_BIT);

    glCreateVertexArrays(1, &_vao);
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, sizeof(Vertex));

    glEnableVertexArrayAttrib(_vao, 0);
    glVertexArrayAttribFormat(_vao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 0, 0);
}

void RenderableBoxGrid::deinitializeGL() {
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

void RenderableBoxGrid::render(const RenderData& data, RendererTasks&) {
    _gridProgram->activate();

    const glm::dmat4 modelViewTransform = calcModelViewTransform(data);

    const RelativeToEye rte = relativeToEye(modelViewTransform);
    _gridProgram->setUniform("modelView", rte.transform);
    _gridProgram->setUniform("eyeHigh", rte.eyeHigh);
    _gridProgram->setUniform("eyeLow", rte.eyeLow);
    _gridProgram->setUniform("projection", data.camera.projectionMatrix());
    _gridProgram->setUniform("opacity", opacity());
    _gridProgram->setUniform("gridColor", _color);

    glLineWidth(_lineWidth);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glEnablei(GL_BLEND, 0);
    glEnable(GL_LINE_SMOOTH);
    glDepthMask(false);

    glBindVertexArray(_vao);
    glDrawArrays(_mode, 0, 16);
    glBindVertexArray(0);

    _gridProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetLineState();
    global::renderEngine->openglStateCache().resetDepthState();
}

void RenderableBoxGrid::update(const UpdateData&) {
    if (_gridIsDirty) [[unlikely]] {
        const glm::vec3 llf = -_size.value() / 2.f;
        const glm::vec3 urb =  _size.value() / 2.f;
        setBoundingSphere(glm::length(glm::dvec3(urb)));

        //     7
        //      --------------------  6
        //     /                   /
        //    /|                  /|
        // 4 / |                 / |
        //  x-------------------x  |
        //  |  |                |5 |
        //  |  |                |  |
        //  |  |                |  |
        //  | 3/----------------|--/ 2
        //  | /                 | /
        //  |/                  |/
        //  x-------------------x
        // 0                     1
        //
        //
        //  For Line strip:
        //  0 -> 1 -> 2 -> 3 -> 0 -> 4 -> 5 -> 6 -> 7 -> 4 -> 5(d) -> 1 -> 2(d) -> 6
        //  -> 7(d) -> 3

        const glm::vec3 v0 = glm::vec3(llf.x, llf.y, llf.z);
        const glm::vec3 v1 = glm::vec3(urb.x, llf.y, llf.z);
        const glm::vec3 v2 = glm::vec3(urb.x, urb.y, llf.z);
        const glm::vec3 v3 = glm::vec3(llf.x, urb.y, llf.z);
        const glm::vec3 v4 = glm::vec3(llf.x, llf.y, urb.z);
        const glm::vec3 v5 = glm::vec3(urb.x, llf.y, urb.z);
        const glm::vec3 v6 = glm::vec3(urb.x, urb.y, urb.z);
        const glm::vec3 v7 = glm::vec3(llf.x, urb.y, urb.z);

        std::array<Vertex, 16> arr = {
            Vertex{ v0.x, v0.y, v0.z },
            Vertex{ v1.x, v1.y, v1.z },
            Vertex{ v2.x, v2.y, v2.z },
            Vertex{ v3.x, v3.y, v3.z },
            Vertex{ v0.x, v0.y, v0.z },
            Vertex{ v4.x, v4.y, v4.z },
            Vertex{ v5.x, v5.y, v5.z },
            Vertex{ v6.x, v6.y, v6.z },
            Vertex{ v7.x, v7.y, v7.z },
            Vertex{ v4.x, v4.y, v4.z },
            Vertex{ v5.x, v5.y, v5.z },
            Vertex{ v1.x, v1.y, v1.z },
            Vertex{ v2.x, v2.y, v2.z },
            Vertex{ v6.x, v6.y, v6.z },
            Vertex{ v7.x, v7.y, v7.z },
            Vertex{ v3.x, v3.y, v3.z }
        };
        glNamedBufferSubData(_vbo, 0, arr.size() * sizeof(Vertex), arr.data());

        _gridIsDirty = false;
    }
}

} // namespace openspace
