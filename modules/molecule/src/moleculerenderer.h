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
#include <memory>
#include <span>

namespace openspace::opengl { class ProgramObject; }

namespace molecule {

/**
 * Renders molecules with mdlib. Each call to #render draws one scene graph node into a
 * separate buffer, applies the lighting to it, and then blends the finished image into
 * the scene. This way the opacity of a node applies to it as a whole.
 */
class MoleculeRenderer {
public:
    /// A molecule and how it is shown
    struct Part {
        md_gl_mol_t* molecule = nullptr;
        md_gl_rep_t representation = {};
    };

    /// Where and how the molecules are seen. All positions are in ångström
    struct View {
        /// The transformation from the space of the molecules into the view space. It can
        /// only contain a translation, a rotation, and the same scale for all axes
        glm::dmat4 modelView = glm::dmat4(1.0);
        /// The projection of the camera
        glm::dmat4 projection = glm::dmat4(1.0);
        /// The conversion factor from the view space of `modelView` into the one that is
        /// used by the rest of the scene
        double viewScale = 1.0;
        /// The sphere that contains everything that is drawn
        glm::dvec3 center = glm::dvec3(0.0);
        double radius = 0.0;
        /// The light in the space of the molecules
        Light light;
    };

    /**
     * Requires an active OpenGL context.
     *
     * \throw RuntimeError If the renderer of mdlib could not be initialized
     */
    MoleculeRenderer();
    ~MoleculeRenderer();

    /**
     * Returns whether the bounding sphere of the \p view is at least partially visible.
     */
    static bool isVisible(const View& view);

    /**
     * Draws the \p parts into the current viewport of the bound framebuffer.
     *
     * \param parts What is drawn
     * \param view Where and how it is seen
     * \param opacity The opacity of the whole image
     * \param settings The settings for the lighting
     */
    void render(std::span<const Part> parts, const View& view, float opacity,
        const RenderSettings& settings);

private:
    /**
     * Makes the buffers large enough for an image of the requested \p size.
     *
     * \param size The size in pixels that is needed
     * \return The size that has to be used, which can be larger than \p size
     *
     * \throw RuntimeError If the buffers could not be created
     */
    glm::ivec2 reserveBuffers(glm::ivec2 size);
    void deleteBuffers();

    /// What the molecules are drawn into, and the finished image of them
    md_gl_gbuffer_t _gBuffer = {};
    GLuint _image = 0;
    GLuint _imageFramebuffer = 0;
    md_gl_post_t* _postProcessing = nullptr;

    std::unique_ptr<openspace::opengl::ProgramObject> _program;
    UniformCache(imageTexture, depthTexture, imageOrigin, imageSize, projection,
        viewScale, opacity) _uniformCache;
    GLuint _vao = 0;
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___MOLECULERENDERER___H__
