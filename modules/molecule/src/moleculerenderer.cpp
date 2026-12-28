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

#include <modules/molecule/src/moleculerenderer.h>

#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/updatestructures.h>
#include <core/md_allocator.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <format>
#include <utility>

namespace {
    using namespace openspace;

    using Placement = molecule::MoleculeRenderer::Placement;
    using View = molecule::MoleculeRenderer::View;

    // The ambient occlusion and the shadows only know about what is in the image, so a
    // margin around the viewport is rendered as well. This prevents seams between the
    // faces of a dome. It is relative to the height of the viewport and is the distance
    // that the shadows of mdlib reach
    constexpr double Margin = 0.3;

    // The closest distance that is visible, relative to the size of the molecule. This
    // is only relevant if the camera is inside of the molecule
    constexpr double MinNearPlane = 1e-3;

    // The largest ratio between the far and the near plane for which the 24 bits of the
    // depth buffer are precise enough
    constexpr double MaxDepthRatio = 1e4;

    // The cosine of the largest angle between two directions of the light, about a tenth
    // of a degree, for which the difference is not visible
    constexpr double MinLightCosine = 1.0 - 1e-6;

    // The largest relative difference between two scales that are considered the same
    constexpr double MaxScaleDifference = 1e-6;

    // The uniform buffer bindings that are used by mdlib
    constexpr int NumUniformBuffers = 2;

    md_float3_t toFloat3(const glm::dvec3& v) {
        return {
            static_cast<float>(v.x),
            static_cast<float>(v.y),
            static_cast<float>(v.z)
        };
    }

    double scaleOf(const Placement& placement) {
        return glm::length(glm::dvec3(placement.modelView[0]));
    }

    // The distances from the camera between which something is, in view space
    struct DepthRange {
        double nearPlane;
        double farPlane;
    };

    DepthRange depthRange(const Placement& placement) {
        const double distance =
            -(placement.modelView * glm::dvec4(placement.center, 1.0)).z;
        const double radius = placement.radius * scaleOf(placement);
        return {
            .nearPlane = std::max(distance - radius, radius * MinNearPlane),
            .farPlane = distance + radius
        };
    }

    DepthRange combined(const DepthRange& a, const DepthRange& b) {
        return {
            .nearPlane = std::min(a.nearPlane, b.nearPlane),
            .farPlane = std::max(a.farPlane, b.farPlane)
        };
    }

    // A part of an image in pixels, from `begin` up to `end`
    struct Region {
        glm::ivec2 begin;
        glm::ivec2 end;
    };

    // Returns the part of an image that is covered by the boxes around all parts. The
    // image consists of the viewport and the margin around it
    Region coveredRegion(std::span<const molecule::MoleculeRenderer::Part> parts,
                         const View& view, const glm::ivec2& viewport, int margin)
    {
        const glm::dvec2 size = glm::dvec2(viewport + 2 * margin);
        glm::dvec2 begin = size;
        glm::dvec2 end = glm::dvec2(0.0);
        // The position is given at a distance of 1
        const auto toPixels = [&view, &viewport, margin](const glm::dvec2& position) {
            const glm::dvec2 ndc =
                glm::dvec2(view.projection * glm::dvec4(position, -1.0, 1.0));
            return (ndc * 0.5 + 0.5) * glm::dvec2(viewport) + glm::dvec2(margin);
        };
        for (const molecule::MoleculeRenderer::Part& part : parts) {
            const Placement& placement = part.placement;
            const glm::dvec2 center =
                glm::dvec2(placement.modelView * glm::dvec4(placement.center, 1.0));
            const double radius = placement.radius * scaleOf(placement);
            const auto [nearPlane, farPlane] = depthRange(placement);
            const glm::dvec2 lower = center - radius;
            const glm::dvec2 upper = center + radius;
            begin = glm::min(
                begin,
                toPixels(glm::min(lower / nearPlane, lower / farPlane))
            );
            end = glm::max(end, toPixels(glm::max(upper / nearPlane, upper / farPlane)));
        }
        return {
            .begin = glm::ivec2(glm::floor(glm::clamp(begin, glm::dvec2(0.0), size))),
            .end = glm::ivec2(glm::ceil(glm::clamp(end, glm::dvec2(0.0), size)))
        };
    }
} // namespace

namespace molecule {

MoleculeRenderer::MoleculeRenderer() {
    if (!md_gl_initialize()) {
        throw RuntimeError("Failed to initialize the renderer", "MoleculeRenderer");
    }
    _postProcessing = md_gl_post_create();

    _program = global::renderEngine->buildRenderProgram(
        "Molecule Composite",
        absPath("${MODULE_MOLECULE}/shaders/composite_vs.glsl"),
        absPath("${MODULE_MOLECULE}/shaders/composite_fs.glsl")
    );
    opengl::updateUniformLocations(*_program, _uniformCache);
    glCreateVertexArrays(1, &_vao);
}

MoleculeRenderer::~MoleculeRenderer() {
    deleteBuffers();
    glDeleteVertexArrays(1, &_vao);
    global::renderEngine->removeRenderProgram(_program.get());
    for (const History& history : _histories) {
        md_gl_post_history_destroy(history.accumulated);
    }
    md_gl_post_destroy(_postProcessing);
    md_gl_shutdown();
}

bool MoleculeRenderer::isVisible(const View& view, const Placement& placement) {
    const glm::dvec4 center = placement.modelView * glm::dvec4(placement.center, 1.0);
    const double radius = placement.radius * scaleOf(placement);
    if (center.z - radius >= 0.0) {
        return false;
    }

    // The left, right, bottom, and top planes of the view frustum
    const glm::dmat4 rows = glm::transpose(view.projection);
    const double heightToWidth = view.projection[0][0] / view.projection[1][1];
    const glm::dvec4 x = rows[3] * (1.0 + 2.0 * Margin * heightToWidth);
    const glm::dvec4 y = rows[3] * (1.0 + 2.0 * Margin);
    const std::array<glm::dvec4, 4> planes = {
        x + rows[0],
        x - rows[0],
        y + rows[1],
        y - rows[1]
    };
    return std::all_of(
        planes.begin(),
        planes.end(),
        [&center, radius](const glm::dvec4& plane) {
            return glm::dot(plane, center) >= -radius * glm::length(glm::dvec3(plane));
        }
    );
}

size_t MoleculeRenderer::gatherGroup(std::span<Part> parts) {
    if (parts.empty()) {
        return 0;
    }

    const Placement first = parts[0].placement;
    const double scale = scaleOf(first);
    DepthRange range = depthRange(first);
    size_t count = 1;
    for (size_t i = 1; i < parts.size(); i++) {
        const Placement& placement = parts[i].placement;
        const DepthRange newRange = combined(range, depthRange(placement));
        const bool hasSameScale =
            std::abs(scaleOf(placement) - scale) <= scale * MaxScaleDifference;
        const bool hasSameLight =
            glm::dot(placement.light.direction, first.light.direction) >= MinLightCosine;
        if (hasSameScale && hasSameLight &&
            newRange.farPlane <= newRange.nearPlane * MaxDepthRatio)
        {
            range = newRange;
            std::swap(parts[count], parts[i]);
            count++;
        }
    }
    return count;
}

void MoleculeRenderer::renderShared(std::span<const Part> parts, const View& view,
                                    const RenderSettings& settings, RendererTasks& tasks)
{
    if (_sharedParts.empty() && !parts.empty()) {
        tasks.opaqueTasks.emplace_back([this, view, settings]() {
            defer { _sharedParts.clear(); };
            std::span<Part> remaining = _sharedParts;
            while (!remaining.empty()) {
                const std::span<Part> group = remaining.first(gatherGroup(remaining));
                // Drawing the closest molecules first is faster, as they hide the others
                std::ranges::sort(
                    group,
                    {},
                    [](const Part& p) { return depthRange(p.placement).nearPlane; }
                );
                render(group, view, 1.f, settings);
                remaining = remaining.subspan(group.size());
            }
        });
    }
    _sharedParts.insert(_sharedParts.end(), parts.begin(), parts.end());
}

void MoleculeRenderer::render(std::span<const Part> parts, const View& view,
                              float opacity, const RenderSettings& settings)
{
    ZoneScoped;
    TracyGpuZone("Molecule");

    if (parts.empty()) {
        return;
    }

    // mdlib requires a view matrix without a scale, so the view space is measured in
    // ångström instead. As this scales all axes, it does not change the image
    const double scale = scaleOf(parts[0].placement);
    const glm::dmat4 toAngstrom = glm::scale(glm::dmat4(1.0), glm::dvec3(1.0 / scale));

    // The near and far planes enclose the molecules tightly to get the highest precision
    // out of the depth buffer
    DepthRange range = depthRange(parts[0].placement);
    for (const Part& part : parts) {
        range = combined(range, depthRange(part.placement));
    }
    const double nearPlane = range.nearPlane / scale;
    const double farPlane = range.farPlane / scale;
    if (farPlane <= nearPlane) {
        return;
    }

    GLint sceneFramebuffer = 0;
    glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING, &sceneFramebuffer);
    std::array<GLint, 4> viewport;
    glGetIntegerv(GL_VIEWPORT, viewport.data());

    const bool usesNeighbors = settings.useAmbientOcclusion || settings.useShadows;
    const int margin =
        usesNeighbors ? static_cast<int>(std::ceil(Margin * viewport[3])) : 0;
    const glm::ivec2 viewportSize = glm::ivec2(viewport[2], viewport[3]);
    const glm::ivec2 size = viewportSize + 2 * margin;
    reserveBuffers(size);

    // Only the part of the image with molecules in it is processed, and only the part of
    // that inside of the viewport is shown
    const Region region = coveredRegion(parts, view, viewportSize, margin);
    const Region visible = {
        .begin = glm::max(region.begin - margin, 0),
        .end = glm::min(region.end - margin, viewportSize)
    };
    if (glm::any(glm::lessThanEqual(visible.end, visible.begin))) {
        return;
    }

    const glm::dvec2 ratio = glm::dvec2(viewportSize) / glm::dvec2(size);
    glm::dmat4 projection =
        glm::scale(glm::dmat4(1.0), glm::dvec3(ratio, 1.0)) * view.projection;
    projection[2][2] = -(farPlane + nearPlane) / (farPlane - nearPlane);
    projection[3][2] = -2.0 * farPlane * nearPlane / (farPlane - nearPlane);
    const glm::mat4 projectionMatrix = glm::mat4(projection);

    // A history needs a lot of memory, so the images of transparent molecules, of which
    // there can be many, do not have one
    History* history = usesNeighbors && opacity >= 1.f ? &nextHistory() : nullptr;
    const auto previousModelView = [history](const md_gl_mol_t* molecule) {
        const auto it = std::ranges::find(
            history->positions,
            molecule,
            &History::Position::molecule
        );
        return it != history->positions.end() ? glm::value_ptr(it->modelView) : nullptr;
    };
    const float* previousProjection =
        history ? glm::value_ptr(history->projection) : nullptr;

    // The origin only changes if its molecule is gone, as this resets the history
    const Part* origin = &parts[0];
    if (history) {
        const auto it = std::ranges::find(parts, history->origin, &Part::molecule);
        origin = it != parts.end() ? &*it : origin;
    }
    std::vector<History::Position> positions;
    positions.reserve(parts.size());

    // mdlib only uses the lower left corner of the buffers if they are larger
    md_gl_gbuffer_t gBuffer = _gBuffer;
    gBuffer.width = size.x;
    gBuffer.height = size.y;
    {
        // mdlib uses the standard depth and not the reversed one of the scene
        const opengl::DepthConventionScope standardDepth = opengl::DepthConventionScope(
            opengl::DepthConvention::Standard
        );

        // Other shaders, such as the ones that include shaders/depth.glsl, might be using
        // the uniform buffer bindings that are overwritten by mdlib
        std::array<GLint, NumUniformBuffers> uniformBuffers;
        for (int i = 0; i < NumUniformBuffers; i++) {
            glGetIntegeri_v(GL_UNIFORM_BUFFER_BINDING, i, &uniformBuffers[i]);
        }

        const glm::dmat4 originView = toAngstrom * origin->placement.modelView;
        const glm::dmat3 worldToOrigin =
            glm::transpose(glm::dmat3(originView)) * glm::dmat3(view.view);
        const Light& sceneLight = parts[0].placement.light;
        const md_float3_t lightDirection = toFloat3(
            glm::normalize(worldToOrigin * sceneLight.direction)
        );

        // The other attachments are only used where there is something in these two
        constexpr std::array<GLfloat, 4> Nothing = { 0.f, 0.f, 0.f, 0.f };
        constexpr GLfloat FarPlane = 1.f;
        md_gl_gbuffer_bind(&gBuffer);
        glClearBufferfv(GL_COLOR, MD_GL_GBUFFER_COLOR, Nothing.data());
        glClearBufferfv(GL_DEPTH, 0, &FarPlane);

        for (const Part& part : parts) {
            const glm::mat4 modelView = glm::mat4(toAngstrom * part.placement.modelView);
            const md_temp_scope_t memory = md_temp_begin();
            defer { md_temp_end(memory); };
            const size_t maxBatches =
                md_gl_mol_batch_count(part.molecule, &part.representation);
            md_gl_batch_t* batches =
                md_temp_alloc_array(memory, md_gl_batch_t, maxBatches);
            const md_gl_frame_t frame = {
                .camera = {
                    .view = glm::value_ptr(modelView),
                    .proj = glm::value_ptr(projectionMatrix),
                    .prev_view = history ? previousModelView(part.molecule) : nullptr,
                    .prev_proj = previousProjection
                },
                .saturation = 1.f,
                .batches = batches,
                .batch_count = md_gl_mol_batches(
                    batches,
                    maxBatches,
                    part.molecule,
                    &part.representation
                )
            };
            md_gl_draw(&frame);
            positions.emplace_back(part.molecule, modelView);
        }

        for (int i = 0; i < NumUniformBuffers; i++) {
            glBindBufferBase(
                GL_UNIFORM_BUFFER,
                i,
                static_cast<GLuint>(uniformBuffers[i])
            );
        }

        const glm::mat4 viewMatrix = glm::mat4(originView);
        const md_gl_camera_t camera = {
            .view = glm::value_ptr(viewMatrix),
            .proj = glm::value_ptr(projectionMatrix),
            .prev_view = history ? previousModelView(origin->molecule) : nullptr,
            .prev_proj = previousProjection
        };

        // The brightness of the lights is that of mdlib, only their directions are not
        md_directional_light_t light = {};
        md_lighting_t lighting =
            md_gl_lighting(&light, MD_GL_SHADING_PHYSICAL, camera.view);
        light.direction = lightDirection;
        light.radius = settings.shadowSoftness;
        lighting.environment.up = toFloat3(
            glm::normalize(worldToOrigin * sceneLight.up)
        );

        // The anti-aliasing is done by the RenderEngine after the image was blended into
        // the scene
        md_gl_post_settings_t post = {};
        post.shading = {
            .mode = MD_GL_SHADING_PHYSICAL,
            .colors = MD_GL_COLORS_LINEAR,
            .lighting = lighting,
            .light = 1.f,
            .environment = 1.f
        };
        post.tonemap = {
            .enabled = true,
            .curve = MD_GL_CURVE_ACES,
            .exposure = settings.exposure,
            .gamma = 2.2f
        };
        post.occlusion.temporal = history != nullptr;
        post.occlusion.view_height = viewport[3];
        post.occlusion.shadow.enabled = settings.useShadows;
        post.occlusion.ao = {
            .enabled = settings.useAmbientOcclusion,
            .mode = MD_GL_AO_QUALITY,
            .intensity = settings.ambientOcclusionIntensity
        };
        post.keep = true;
        post.matte = true;

        md_gl_post_input_t input = {};
        input.gbuffer = &gBuffer;
        input.camera = camera;
        input.history = history ? history->accumulated : nullptr;
        input.region = {
            .x = region.begin.x,
            .y = region.begin.y,
            .width = region.end.x - region.begin.x,
            .height = region.end.y - region.begin.y
        };

        glBindFramebuffer(GL_DRAW_FRAMEBUFFER, _imageFramebuffer);
        glViewport(0, 0, size.x, size.y);
        md_gl_post_process(_postProcessing, &input, &post);

        if (history) {
            history->origin = origin->molecule;
            history->positions = std::move(positions);
            history->projection = projectionMatrix;
        }
    }

    // Blend the image into the scene
    glBindFramebuffer(GL_DRAW_FRAMEBUFFER, static_cast<GLuint>(sceneFramebuffer));
    glViewport(
        viewport[0] + visible.begin.x,
        viewport[1] + visible.begin.y,
        visible.end.x - visible.begin.x,
        visible.end.y - visible.begin.y
    );
    glEnable(GL_DEPTH_TEST);
    glDepthMask(opacity >= 1.f ? GL_TRUE : GL_FALSE);
    glEnablei(GL_BLEND, 0);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glDisable(GL_CULL_FACE);

    if (_program->isDirty()) [[unlikely]] {
        _program->rebuildFromFile();
        opengl::updateUniformLocations(*_program, _uniformCache);
    }
    _program->activate();
    opengl::TextureUnit imageUnit;
    imageUnit.bind(_image);
    _program->setUniform(_uniformCache.imageTexture, imageUnit);
    opengl::TextureUnit depthUnit;
    depthUnit.bind(_gBuffer.depth);
    _program->setUniform(_uniformCache.depthTexture, depthUnit);
    _program->setUniform(
        _uniformCache.imageOrigin,
        glm::vec2(viewport[0] - margin, viewport[1] - margin)
    );
    _program->setUniform(_uniformCache.imageSize, glm::vec2(size));
    _program->setUniform(_uniformCache.projection, projectionMatrix);
    _program->setUniform(
        _uniformCache.viewScale,
        static_cast<float>(scale * view.viewScale)
    );
    _program->setUniform(_uniformCache.opacity, opacity);

    glBindVertexArray(_vao);
    glDrawArrays(GL_TRIANGLES, 0, 3);
    glBindVertexArray(0);
    _program->deactivate();
    glViewport(viewport[0], viewport[1], viewport[2], viewport[3]);

    global::renderEngine->openglStateCache().resetCachedStates();
}

MoleculeRenderer::History& MoleculeRenderer::nextHistory() {
    const uint64_t frameNumber = global::renderEngine->frameNumber();
    if (_frameNumber != frameNumber) {
        _frameNumber = frameNumber;
        _nUsedHistories = 0;
    }
    if (_nUsedHistories == _histories.size()) {
        _histories.push_back({ .accumulated = md_gl_post_history_create() });
    }
    _nUsedHistories++;
    return _histories[_nUsedHistories - 1];
}

void MoleculeRenderer::reserveBuffers(glm::ivec2 size) {
    const glm::ivec2 current = glm::ivec2(_gBuffer.width, _gBuffer.height);
    if (glm::all(glm::lessThanEqual(size, current))) {
        return;
    }

    const glm::ivec2 newSize = glm::max(current, size);
    if (!md_gl_gbuffer_resize(&_gBuffer, newSize.x, newSize.y)) {
        deleteBuffers();
        throw RuntimeError(
            std::format(
                "Failed to create a framebuffer of size {}x{}", newSize.x, newSize.y
            ),
            "MoleculeRenderer"
        );
    }
    // This also clears the attachments that are not used
    md_gl_gbuffer_begin(&_gBuffer);

    glDeleteFramebuffers(1, &_imageFramebuffer);
    glDeleteTextures(1, &_image);
    glCreateTextures(GL_TEXTURE_2D, 1, &_image);
    glTextureStorage2D(_image, 1, GL_RGBA16F, newSize.x, newSize.y);
    glTextureParameteri(_image, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
    glTextureParameteri(_image, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
    glCreateFramebuffers(1, &_imageFramebuffer);
    glNamedFramebufferTexture(_imageFramebuffer, GL_COLOR_ATTACHMENT0, _image, 0);
}

void MoleculeRenderer::deleteBuffers() {
    md_gl_gbuffer_free(&_gBuffer);
    glDeleteFramebuffers(1, &_imageFramebuffer);
    glDeleteTextures(1, &_image);
    _imageFramebuffer = 0;
    _image = 0;
}

} // namespace molecule
