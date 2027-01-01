/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2027                                                               *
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

#ifndef __OPENSPACE_MODULE_MOLECULE___RENDERABLESIMULATIONBOX___H__
#define __OPENSPACE_MODULE_MOLECULE___RENDERABLESIMULATIONBOX___H__

#include <openspace/rendering/renderable.h>

#include <modules/molecule/src/animatedmolecule.h>
#include <modules/molecule/src/representation.h>
#include <openspace/opengl/uniformcache.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/vector/dvec3property.h>
#include <openspace/properties/vector/vec4property.h>
#include <filesystem>
#include <memory>
#include <optional>
#include <vector>

namespace openspace {

class RenderableSimulationBox : public Renderable {
public:
    explicit RenderableSimulationBox(const Dictionary& dictionary);
    ~RenderableSimulationBox() override = default;

    void initializeGL() override;
    void deinitializeGL() override;

    void update(const UpdateData& data) override;
    void render(const RenderData& data, RendererTasks& tasks) override;

    static openspace::Documentation Documentation();

private:
    struct Molecules {
        struct State {
            glm::dvec3 position = glm::dvec3(0.0);
            double angle = 0.0;
            /// The direction of the movement, whose length is the linear velocity
            glm::dvec3 direction = glm::dvec3(0.0);
            /// The rotation axis, whose length is the angular velocity
            glm::dvec3 rotationAxis = glm::dvec3(0.0);
        };

        /// The files of the molecule, which are loaded once there is an OpenGL context
        std::filesystem::path moleculeFile;
        std::optional<std::filesystem::path> trajectoryFile;
        std::vector<State> states;
        /// The transformations for the states of the current and of the previous frame
        std::vector<glm::mat4> transforms;
        std::vector<glm::mat4> previousTransforms;

        molecule::AnimatedMolecule molecule;
        molecule::Representation representation;
    };

    void updateSimulation(Molecules& mol, double dt);
    void renderCircle(const RenderData& data, const Camera& camera, double scale,
        double distance);

    /// Whether the molecules were visible in any viewport since the last update
    bool _renderableInView = true;
    molecule::ModelMatrix _model;

    struct {
        std::unique_ptr<opengl::ProgramObject> program;
        UniformCache(transform, strokeWidth, strokeFalloffExp, fragDepth,
            strokeColor, opacity) uniforms;
        GLuint vao = 0;
    } _billboard;

    std::vector<Molecules> _molecules;

    OptionProperty _representation;
    OptionProperty _coloring;
    FloatProperty _repScale;
    FloatProperty _animationSpeed;
    FloatProperty _simulationSpeed;
    FloatProperty _linearVelocity;
    FloatProperty _angularVelocity;
    DVec3Property _simulationBox;
    FloatProperty _collisionRadius;
    StringProperty _filter;

    StringProperty _lightSourceNode;
    BoolProperty _performShading;
    FloatProperty _ambientIntensity;
    FloatProperty _diffuseIntensity;
    Vec4Property _circleColor;
    FloatProperty _circleWidth;
    FloatProperty _circleFalloff;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_MOLECULE___RENDERABLESIMULATIONBOX___H__
