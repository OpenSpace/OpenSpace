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

#ifndef __OPENSPACE_MODULE_MOLECULE___LIGHTING___H__
#define __OPENSPACE_MODULE_MOLECULE___LIGHTING___H__

#include <openspace/glm.h>
#include <string_view>

namespace openspace {
    class Camera;
    struct TransformData;
} // namespace openspace

namespace molecule {

struct Light {
    /// The direction towards the light source
    glm::dvec3 direction = glm::dvec3(0.0, 0.0, 1.0);
    /// The direction from which the light of the surroundings is the brightest
    glm::dvec3 up = glm::dvec3(0.0, 1.0, 0.0);
};

/**
 * Returns the light for a molecule in the space of that molecule. It does not depend on
 * the current viewport, so that both eyes of a stereoscopic image and all parts of a dome
 * show the same surface with the same illumination.
 *
 * \param camera The camera
 * \param transform The transformation of the molecule into world space
 * \param lightPosition The position of the light source in world space, or `nullptr` if
 *        the light should be attached to the camera
 */
Light lightInMoleculeSpace(const openspace::Camera& camera,
    const openspace::TransformData& transform, const glm::dvec3* lightPosition);

/**
 * \overload
 *
 * \param lightSource The identifier of the scene graph node that is the light source. If
 *        it is empty or does not exist, the light is attached to the camera
 */
Light lightInMoleculeSpace(const openspace::Camera& camera,
    const openspace::TransformData& transform, std::string_view lightSource);

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___LIGHTING___H__
