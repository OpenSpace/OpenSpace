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

#ifndef __OPENSPACE_MODULE_MOLECULE___MOLECULERENDERER___H__
#define __OPENSPACE_MODULE_MOLECULE___MOLECULERENDERER___H__

#include <modules/molecule/src/def.h>
#include <modules/molecule/src/lighting.h>
#include <openspace/glm.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/uniformcache.h>
#include <md_gl.h>
#include <md_gl_mol.h>
#include <md_gl_post.h>
#include <cstdint>
#include <memory>
#include <span>
#include <vector>

namespace openspace { struct RendererTasks; }
namespace openspace::opengl { class ProgramObject; }

namespace molecule {

/**
 * Renders molecules with mdlib. They are drawn into a separate buffer, the lighting is
 * applied to that, and then the finished image is blended into the scene. As the lighting
 * is the expensive part, all opaque molecules of a view share it. Transparent molecules
 * are rendered on their own, so that their opacity applies to each of them as a whole.
 */
class MoleculeRenderer {
public:
    /// How the scene is seen
    struct View {
        /// The transformation from world space into the view space
        glm::dmat4 view = glm::dmat4(1.0);
        /// The projection of the camera
        glm::dmat4 projection = glm::dmat4(1.0);
        /// The conversion factor from this view space into the one that is used by the
        /// rest of the scene
        double viewScale = 1.0;
    };

    /// Where molecules are and how they are lit
    struct Placement {
        ModelMatrix model;
        /// The sphere in the space of the molecules that contains everything
        glm::dvec3 center = glm::dvec3(0.0);
        double radius = 0.0;
        /// The light in world space
        Light light;
    };

    /// An instance of a representation: which molecule it shows, how, and where
    struct Instance {
        md_gl_mol_t* molecule = nullptr;
        md_gl_rep_t representation = {};
        Placement placement;
    };

    /**
     * Requires an active OpenGL context.
     *
     * \throw RuntimeError If the renderer of mdlib could not be initialized
     */
    MoleculeRenderer();
    ~MoleculeRenderer();

    /**
     * Returns whether something at the \p placement is visible. This includes a margin
     * around the view from which ambient occlusion and shadows can reach into it.
     */
    static bool isVisible(const View& view, const Placement& placement);

    /**
     * Moves all \p instances that can be rendered together with the first one to the
     * front. This requires that they have the same scale and light, and that a single
     * depth buffer is precise enough for all of them.
     *
     * \param instances The instances that are reordered
     * \param view How they are seen
     * \return The number of instances at the front that can be rendered together
     */
    static size_t gatherGroup(std::span<Instance> instances, const View& view);

    /**
     * Draws the \p instances into the current viewport of the bound framebuffer.
     *
     * \param instances What is drawn. All of it has to have the same scale and light
     * \param view How it is seen
     * \param opacity The opacity of the whole image
     * \param settings The settings for the lighting
     */
    void render(std::span<const Instance> instances, const View& view, float opacity,
        const RenderSettings& settings);

    /**
     * Draws the opaque \p instances together with those of all other scene graph nodes at
     * the end of the `Opaque` render bin.
     *
     * \param instances What is drawn. The molecules have to exist until the end of the
     *        bin
     * \param view How it is seen, which has to be the same for all nodes
     * \param settings The settings for the lighting
     * \param tasks The tasks of the current render bin
     */
    void renderShared(std::span<const Instance> instances, const View& view,
        const RenderSettings& settings, openspace::RendererTasks& tasks);

private:
    /**
     * What is kept of a view until it is rendered again in the next frame. This is not a
     * list of previous frames, but a single image of the ambient occlusion and the
     * shadows that is averaged over the frames, which reduces their noise. There is one
     * for each window, eye, and face of a dome, and more if the molecules of a view
     * cannot all be rendered together.
     */
    struct ViewHistory {
        md_gl_post_history_t* accumulated = nullptr;
        /// How the scene was seen in the previous frame
        glm::dmat4 view = glm::dmat4(1.0);
        glm::mat4 projection = glm::mat4(1.f);
    };

    /**
     * Returns the history for the next view of the current frame. The views are only
     * identified by their order, as they are usually the same in every frame. If they are
     * not, the history is that of another view, of which mdlib only uses what shows the
     * same surfaces.
     */
    ViewHistory& nextHistory();

    /**
     * Makes the buffers large enough for an image of the requested \p size.
     *
     * \param size The size in pixels that is needed
     *
     * \throw RuntimeError If the buffers could not be created
     */
    void reserveBuffers(glm::ivec2 size);
    void deleteBuffers();

    /// The opaque instances of the current view that are waiting for the end of the bin
    std::vector<Instance> _sharedInstances;

    /// What the molecules are drawn into, and the finished image of them
    md_gl_gbuffer_t _gBuffer = {};
    GLuint _image = 0;
    GLuint _imageFramebuffer = 0;
    md_gl_post_t* _postProcessing = nullptr;

    std::vector<ViewHistory> _histories;
    /// The number of histories that were already used in the current frame
    size_t _nUsedHistories = 0;
    uint64_t _frameNumber = 0;

    std::unique_ptr<openspace::opengl::ProgramObject> _program;
    UniformCache(imageTexture, depthTexture, imageOrigin, imageSize, projection,
        viewScale, opacity) _uniformCache;
    GLuint _vao = 0;
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___MOLECULERENDERER___H__
