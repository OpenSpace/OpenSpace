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
#include <core/md_allocator.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <format>
#include <limits>
#include <utility>

namespace {
    using namespace openspace;

    // The ambient occlusion and the shadows only know about what is in the image. If a
    // molecule continues outside of the viewport, a margin around it is rendered as well,
    // which prevents seams between the faces of a dome. This is relative to the height of
    // the viewport and is the distance that the shadows of mdlib reach
    constexpr double Margin = 0.3;

    // The sampling patterns of mdlib repeat after this many pixels. Images that start at
    // a multiple of it look the same for every part of the viewport that they cover
    constexpr int PatternSize = 8;

    // The buffers grow in steps of this many pixels
    constexpr int BufferStep = 256;

    // The closest distance that is visible, relative to the size of the molecule. This
    // is only relevant if the camera is inside of the molecule
    constexpr double MinNearPlane = 1e-3;

    // The uniform buffer bindings that are used by mdlib
    constexpr int NumUniformBuffers = 2;

    // A part of the viewport along one of its axes, in pixels
    struct Range {
        int begin = 0;
        int end = 0;
    };

    // Returns the pixels that are covered by a sphere, including up to `margin` pixels on
    // both sides of the viewport. The range is empty if the sphere is outside of that.
    // `position` and `distance` are the center of the sphere along the axis of the
    // viewport and the viewing direction. `scale` and `offset` are the elements of the
    // projection matrix for that axis
    Range coveredPixels(double position, double distance, double radius, double scale,
                        double offset, int viewportSize, int margin)
    {
        const double lower = -margin;
        const double upper = viewportSize + margin;

        const double length = glm::length(glm::dvec2(position, distance));
        double begin = lower;
        double end = upper;
        if (length > radius) {
            // The pixel that is seen at the angle to the viewing direction
            const auto pixel = [&](double angle) {
                if (std::abs(angle) >= glm::half_pi<double>()) {
                    return angle < 0.0 ? lower : upper;
                }
                const double ndc = scale * std::tan(angle) - offset;
                return std::clamp((ndc * 0.5 + 0.5) * viewportSize, lower, upper);
            };
            const double center = std::atan2(position, distance);
            const double extent = std::asin(radius / length);
            begin = pixel(center - extent);
            end = pixel(center + extent);
        }

        return {
            .begin = static_cast<int>(std::floor(begin / PatternSize)) * PatternSize,
            .end = static_cast<int>(std::ceil(end / PatternSize)) * PatternSize
        };
    }

    md_float3_t toFloat3(const glm::dvec3& v) {
        return {
            static_cast<float>(v.x),
            static_cast<float>(v.y),
            static_cast<float>(v.z)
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
    md_gl_post_destroy(_postProcessing);
    md_gl_shutdown();
}

bool MoleculeRenderer::isVisible(const View& view) {
    const double scale = glm::length(glm::dvec3(view.modelView[0]));
    const glm::dvec4 center = view.modelView * glm::dvec4(view.center, 1.0);
    const double radius = view.radius * scale;
    if (center.z - radius >= 0.0) {
        return false;
    }

    // The left, right, bottom, and top planes of the view frustum
    const glm::dmat4 rows = glm::transpose(view.projection);
    const std::array<glm::dvec4, 4> planes = {
        rows[3] + rows[0],
        rows[3] - rows[0],
        rows[3] + rows[1],
        rows[3] - rows[1]
    };
    return std::all_of(
        planes.begin(),
        planes.end(),
        [&center, radius](const glm::dvec4& plane) {
            return glm::dot(plane, center) >= -radius * glm::length(glm::dvec3(plane));
        }
    );
}

void MoleculeRenderer::render(std::span<const Part> parts, const View& view,
                              float opacity, const RenderSettings& settings)
{
    ZoneScoped;
    TracyGpuZone("Molecule");

    // mdlib requires a view matrix without a scale, so the view space is measured in
    // ångström instead. As this scales all axes, it does not change the image
    const double scale = glm::length(glm::dvec3(view.modelView[0]));
    const glm::dmat4 modelView =
        glm::scale(glm::dmat4(1.0), glm::dvec3(1.0 / scale)) * view.modelView;

    // The near and far planes enclose the molecules tightly to get the highest precision
    // out of the depth buffer
    const glm::dvec3 center = glm::dvec3(modelView * glm::dvec4(view.center, 1.0));
    const double distance = -center.z;
    const double farPlane = distance + view.radius;
    const double nearPlane =
        std::max(distance - view.radius, view.radius * MinNearPlane);
    if (farPlane <= nearPlane) {
        return;
    }

    GLint sceneFramebuffer = 0;
    glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING, &sceneFramebuffer);
    std::array<GLint, 4> viewport;
    glGetIntegerv(GL_VIEWPORT, viewport.data());

    // Only the part of the viewport that contains the molecules is rendered
    const bool usesNeighbors = settings.useAmbientOcclusion || settings.useShadows;
    const int margin =
        usesNeighbors ? static_cast<int>(std::ceil(Margin * viewport[3])) : 0;
    const Range x = coveredPixels(
        center.x,
        distance,
        view.radius,
        view.projection[0][0],
        view.projection[2][0],
        viewport[2],
        margin
    );
    const Range y = coveredPixels(
        center.y,
        distance,
        view.radius,
        view.projection[1][1],
        view.projection[2][1],
        viewport[3],
        margin
    );
    const glm::ivec2 visibleBegin = glm::max(glm::ivec2(x.begin, y.begin), 0);
    const glm::ivec2 visibleEnd =
        glm::min(glm::ivec2(x.end, y.end), glm::ivec2(viewport[2], viewport[3]));
    if (glm::any(glm::lessThanEqual(visibleEnd, visibleBegin))) {
        return;
    }
    const glm::ivec2 origin = glm::ivec2(x.begin, y.begin);
    const glm::ivec2 size = reserveBuffers(glm::ivec2(x.end, y.end) - origin);

    const glm::dvec2 ratio = glm::dvec2(viewport[2], viewport[3]) / glm::dvec2(size);
    const glm::dvec2 offset = ratio - 1.0 - 2.0 * glm::dvec2(origin) / glm::dvec2(size);
    glm::dmat4 projection =
        glm::translate(glm::dmat4(1.0), glm::dvec3(offset, 0.0)) *
        glm::scale(glm::dmat4(1.0), glm::dvec3(ratio, 1.0)) *
        view.projection;
    projection[2][2] = -(farPlane + nearPlane) / (farPlane - nearPlane);
    projection[3][2] = -2.0 * farPlane * nearPlane / (farPlane - nearPlane);

    const glm::mat4 viewMatrix = glm::mat4(modelView);
    const glm::mat4 projectionMatrix = glm::mat4(projection);
    const md_gl_camera_t camera = {
        .view = glm::value_ptr(viewMatrix),
        .proj = glm::value_ptr(projectionMatrix),
        .prev_view = nullptr,
        .prev_proj = nullptr
    };

    const md_temp_scope_t memory = md_temp_begin();
    defer { md_temp_end(memory); };

    size_t maxBatches = 0;
    for (const Part& part : parts) {
        maxBatches += md_gl_mol_batch_count(part.molecule, &part.representation);
    }
    md_gl_batch_t* batches = md_temp_alloc_array(memory, md_gl_batch_t, maxBatches);
    size_t numBatches = 0;
    for (const Part& part : parts) {
        numBatches += md_gl_mol_batches(
            batches + numBatches,
            maxBatches - numBatches,
            part.molecule,
            &part.representation
        );
    }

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

        // The other attachments are only used where there is something in these two
        constexpr std::array<GLfloat, 4> Nothing = { 0.f, 0.f, 0.f, 0.f };
        constexpr GLfloat FarPlane = 1.f;
        md_gl_gbuffer_bind(&gBuffer);
        glEnable(GL_SCISSOR_TEST);
        glScissor(0, 0, size.x, size.y);
        glClearBufferfv(GL_COLOR, MD_GL_GBUFFER_COLOR, Nothing.data());
        glClearBufferfv(GL_DEPTH, 0, &FarPlane);
        glDisable(GL_SCISSOR_TEST);

        const md_gl_frame_t frame = {
            .camera = camera,
            .saturation = 1.f,
            .batches = batches,
            .batch_count = numBatches
        };
        md_gl_draw(&frame);

        for (int i = 0; i < NumUniformBuffers; i++) {
            glBindBufferBase(
                GL_UNIFORM_BUFFER,
                i,
                static_cast<GLuint>(uniformBuffers[i])
            );
        }

        // The brightness of the lights is that of mdlib, only their directions are not.
        // The space of the molecules is the world space of mdlib
        md_directional_light_t light = {};
        md_lighting_t lighting =
            md_gl_lighting(&light, MD_GL_SHADING_PHYSICAL, camera.view);
        light.direction = toFloat3(view.light.direction);
        light.radius = settings.shadowSoftness;
        lighting.environment.up = toFloat3(view.light.up);

        // Everything that depends on previous images is disabled, as consecutive calls
        // can be for different nodes, or for different parts of a dome. The anti-aliasing
        // is done by the RenderEngine after the image was blended into the scene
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
        post.occlusion.view_height = viewport[3];
        post.occlusion.shadow.enabled = settings.useShadows;
        post.occlusion.ao = {
            .enabled = settings.useAmbientOcclusion,
            .mode = MD_GL_AO_PERFORMANCE,
            .intensity = settings.ambientOcclusionIntensity
        };
        post.keep = true;
        post.matte = true;

        md_gl_post_input_t input = {};
        input.gbuffer = &gBuffer;
        input.camera = camera;

        glBindFramebuffer(GL_DRAW_FRAMEBUFFER, _imageFramebuffer);
        glViewport(0, 0, size.x, size.y);
        md_gl_post_process(_postProcessing, &input, &post);
    }

    // Blend the image into the scene
    glBindFramebuffer(GL_DRAW_FRAMEBUFFER, static_cast<GLuint>(sceneFramebuffer));
    glViewport(
        viewport[0] + visibleBegin.x,
        viewport[1] + visibleBegin.y,
        visibleEnd.x - visibleBegin.x,
        visibleEnd.y - visibleBegin.y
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
        glm::vec2(viewport[0] + origin.x, viewport[1] + origin.y)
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

glm::ivec2 MoleculeRenderer::reserveBuffers(glm::ivec2 size) {
    const glm::ivec2 current = glm::ivec2(_gBuffer.width, _gBuffer.height);
    if (glm::all(glm::lessThanEqual(size, current))) {
        return size;
    }

    const glm::ivec2 steps = (size + BufferStep - 1) / BufferStep;
    const glm::ivec2 newSize = glm::max(current, steps * BufferStep);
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

    // mdlib has buffers of its own that grow to the largest image. Using all of the new
    // size once lets them grow in the same steps
    return newSize;
}

void MoleculeRenderer::deleteBuffers() {
    md_gl_gbuffer_free(&_gBuffer);
    glDeleteFramebuffers(1, &_imageFramebuffer);
    glDeleteTextures(1, &_image);
    _imageFramebuffer = 0;
    _image = 0;
}

} // namespace molecule
