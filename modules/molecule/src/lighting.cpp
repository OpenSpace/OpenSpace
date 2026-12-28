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

#include <modules/molecule/src/lighting.h>

#include <openspace/camera/camera.h>
#include <openspace/query/query.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/util/updatestructures.h>

namespace {
    using namespace openspace;

    // The direction towards the light that is attached to the camera, which is to the
    // upper right of it. This models the shapes better than a light from the front
    constexpr glm::dvec3 CameraLightDirection = glm::dvec3(1.0, 1.0, 1.0);
} // namespace

namespace molecule {

Light lightInMoleculeSpace(const Camera& camera, const TransformData& transform,
                           const glm::dvec3* lightPosition)
{
    // This is the orientation of the camera itself. The offsets of the eyes and the
    // orientations of the viewports are only part of the `combinedViewMatrix`
    const glm::dmat3 cameraToWorld =
        glm::transpose(glm::dmat3(camera.viewRotationMatrix()));

    glm::dvec3 direction = cameraToWorld * CameraLightDirection;
    if (lightPosition && *lightPosition != transform.translation) {
        direction = *lightPosition - transform.translation;
    }

    const glm::dmat3 worldToMolecule = glm::transpose(transform.rotation);
    return {
        .direction = glm::normalize(worldToMolecule * glm::normalize(direction)),
        .up = glm::normalize(worldToMolecule * cameraToWorld * glm::dvec3(0.0, 1.0, 0.0))
    };
}

Light lightInMoleculeSpace(const Camera& camera, const TransformData& transform,
                           std::string_view lightSource)
{
    // The node is not stored as it can be removed from the scene at any time
    const SceneGraphNode* node =
        lightSource.empty() ? nullptr : sceneGraphNode(lightSource);
    if (!node) {
        return lightInMoleculeSpace(camera, transform, nullptr);
    }
    const glm::dvec3 lightPosition = node->worldPosition();
    return lightInMoleculeSpace(camera, transform, &lightPosition);
}

} // namespace molecule
