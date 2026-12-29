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

#include <modules/molecule/src/renderablesimulationbox.h>

#include <modules/molecule/moleculemodule.h>
#include <modules/molecule/src/animation.h>
#include <modules/molecule/src/lighting.h>
#include <modules/molecule/src/molecularsystem.h>
#include <modules/molecule/src/moleculerenderer.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/query/query.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/updatestructures.h>
#include <glm/gtc/random.hpp>
#include <core/md_allocator.h>
#include <algorithm>
#include <cmath>
#include <format>
#include <limits>
#include <optional>
#include <span>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableSimulationBox";

    // The simulation is not shown if it is further away than this
    constexpr double MaxDistance = 10000.0;

    // The size of an ångström is chosen such that the simulation has the same size on the
    // screen as if it was at this distance, regardless of how far away it is
    constexpr double ApparentDistance = 100.0;

    // The scale of the view space in which the molecules are rendered. This only has an
    // influence on the separation of the eyes in stereoscopic rendering
    constexpr float ViewScale = 0.1f;

    constexpr OptionPropertyInfo RepresentationInfo = {
        .identifier = "Representation",
        .name = "Representation type",
        .description = "The visual representation type to use for the molecule."
    };

    constexpr OptionPropertyInfo ColoringInfo = {
        .identifier = "Coloring",
        .name = "Coloring",
        .description = "The color mapping for the atoms."
    };

    constexpr FloatPropertyInfo RepScaleInfo = {
        .identifier = "RepScale",
        .name = "Representation scale",
        .description = "Thickness of the atoms when using the Space Fill or Licorice "
            "representations.",
        .defaults = {
            .value = 1.f,
            .minMax = { 0.1f, 10.f }
        }
    };

    constexpr FloatPropertyInfo AnimationSpeedInfo = {
        .identifier = "AnimationSpeed",
        .name = "Animation speed",
        .description = "Playback speed of the animation (in frames per second).",
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 100.f }
        }
    };

    constexpr FloatPropertyInfo SimulationSpeedInfo = {
        .identifier = "SimulationSpeed",
        .name = "Simulation speed",
        .description = "Adjust the speed of the simulation (seconds per second).",
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1000.f }
        }
    };

    constexpr FloatPropertyInfo LinearVelocityInfo = {
        .identifier = "LinearVelocity",
        .name = "Linear velocity",
        .description = "Average linear velocity at the start of the simulation (m/s)."
    };

    constexpr FloatPropertyInfo AngularVelocityInfo = {
        .identifier = "AngularVelocity",
        .name = "Angular velocity",
        .description = "Average angular velocity at the start of the simulation "
            "(radians/s)."
    };

    constexpr DVec3PropertyInfo SimulationBoxInfo = {
        .identifier = "SimulationBox",
        .name = "Simulation box",
        .description = "Size of the periodic simulation box."
    };

    constexpr FloatPropertyInfo CollisionRadiusInfo = {
        .identifier = "CollisionRadius",
        .name = "Collision radius",
        .description = "Radius of the collision sphere around molecules."
    };

    constexpr StringPropertyInfo FilterInfo = {
        .identifier = "Filter",
        .name = "Filter",
        .description = "The filter used to remove parts of the dataset."
    };

    constexpr StringPropertyInfo LightSourceNodeInfo = {
        .identifier = "LightSourceNode",
        .name = "Light source",
        .description = "The identifier of the scene graph node, for example the Sun, "
            "that illuminates the molecules. If not specified, the light is attached to "
            "the camera and comes from its upper right.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr BoolPropertyInfo PerformShadingInfo = {
        .identifier = "PerformShading",
        .name = "Perform shading",
        .description = "Determines whether the light is applied to the molecules. If "
            "this is disabled, only the ambient occlusion and the shadows are applied "
            "to the colors. This is meant for the inside of an atmosphere, which "
            "applies its own light. In that case, the light source should be the Sun.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr FloatPropertyInfo AmbientIntensityInfo = {
        .identifier = "AmbientIntensity",
        .name = "Ambient intensity",
        .description = "A multiplier for the light from the surroundings, which is "
            "reduced by the ambient occlusion.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 5.f }
        }
    };

    constexpr FloatPropertyInfo DiffuseIntensityInfo = {
        .identifier = "DiffuseIntensity",
        .name = "Diffuse intensity",
        .description = "A multiplier for the light from the light source, which is "
            "reduced by the shadows.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 5.f }
        }
    };

    constexpr Vec4PropertyInfo CircleColorInfo = {
        .identifier = "CircleColor",
        .name = "Circle color",
        .description = "Color of the circle outlining the simulation.",
        .defaults = {
            .value = glm::vec4(1.f, 1.f, 1.f, 0.25f),
            .minMax = { glm::vec4(0.f), glm::vec4(1.f) }
        }
    };

    constexpr FloatPropertyInfo CircleWidthInfo = {
        .identifier = "CircleWidth",
        .name = "Circle width",
        .description = "Width of the circle outlining the simulation.",
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 10.f }
        }
    };

    constexpr FloatPropertyInfo CircleFalloffInfo = {
        .identifier = "CircleFalloff",
        .name = "Circle falloff",
        .description = "Falloff exponent of the circle outlining the simulation.",
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 1.f }
        }
    };

    // Renders a molecular dynamics simulation with multiple molecule types in a periodic
    // boundary box. This can for example be used to show the distribution of different
    // molecules or atoms in a specific spatial region, such as a planet's atmosphere.
    //
    // Multiple molecules can be provided and for each the path containing the structural
    // data and the count of molecules has to be provided. Specifying the trajectory file
    // that describes the movement of each individual molecule in its own relative frame,
    // is optional.
    struct [[codegen::Dictionary(RenderableSimulationBox)]] Parameters {
        struct MoleculeData {
            // The path to a molecule file that contains the structural information for
            // the molecule.
            std::string moleculeFile;

            // If provided, this trajectory file is used to move the individual atoms of
            // the molecule. In addition, each molecule as a whole will be moving through
            // the simulation box on a straight path, even if no trajectory file is
            // provided.
            std::optional<std::string> trajectoryFile;

            // How many of this type of molecule should be rendered in the simulation box.
            int count [[codegen::greaterequal(0)]];
        };

        // The list of files that are used to initiate this simulation box.
        std::vector<MoleculeData> molecules;

        enum class [[codegen::map(molecule::rep::Type)]] Representation {
            SpaceFill,
            Licorice,
            BallAndStick,
            Ribbons,
            Cartoon
        };

        std::optional<Representation> representation
            [[codegen::Info(RepresentationInfo)]];

        enum class [[codegen::map(molecule::rep::Color)]] Coloring {
            ParticleType,
            ParticleIndex,
            ResType,
            ResName,
            ResSeqId,
            ResIndex,
            ChainId,
            ChainIndex,
            PartIndex,
            SecondaryStructure,
            // The former names of `ParticleType`, `ParticleIndex`, and `ResName`
            Cpk,
            AtomIndex,
            ResId
        };

        std::optional<Coloring> coloring [[codegen::Info(ColoringInfo)]];

        std::optional<float> repScale [[codegen::Info(RepScaleInfo)]];

        std::optional<float> animationSpeed [[codegen::Info(AnimationSpeedInfo)]];

        std::optional<float> simulationSpeed [[codegen::Info(SimulationSpeedInfo)]];

        float linearVelocity [[codegen::Info(LinearVelocityInfo)]];

        float angularVelocity [[codegen::Info(AngularVelocityInfo)]];

        glm::dvec3 simulationBox [[codegen::Info(SimulationBoxInfo)]];

        float collisionRadius [[codegen::Info(CollisionRadiusInfo)]];

        std::optional<std::string> filter [[codegen::Info(FilterInfo)]];

        std::optional<std::string> lightSourceNode [[codegen::Info(LightSourceNodeInfo)]];

        std::optional<bool> performShading [[codegen::Info(PerformShadingInfo)]];

        std::optional<float> ambientIntensity [[codegen::Info(AmbientIntensityInfo)]];

        std::optional<float> diffuseIntensity [[codegen::Info(DiffuseIntensityInfo)]];

        std::optional<glm::vec4> circleColor [[codegen::Info(CircleColorInfo)]];

        std::optional<float> circleWidth [[codegen::Info(CircleWidthInfo)]];

        std::optional<float> circleFalloff [[codegen::Info(CircleFalloffInfo)]];
    };
} // namespace
#include "renderablesimulationbox_codegen.cpp"

namespace openspace {

Documentation RenderableSimulationBox::Documentation() {
    return codegen::doc<Parameters>(
        "molecule_renderable_simulationbox",
        Renderable::Documentation()
    );
}

RenderableSimulationBox::RenderableSimulationBox(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _representation(RepresentationInfo)
    , _coloring(ColoringInfo)
    , _repScale(RepScaleInfo)
    , _animationSpeed(AnimationSpeedInfo)
    , _simulationSpeed(SimulationSpeedInfo)
    , _linearVelocity(LinearVelocityInfo)
    , _angularVelocity(AngularVelocityInfo)
    , _simulationBox(SimulationBoxInfo)
    , _collisionRadius(CollisionRadiusInfo)
    , _filter(FilterInfo)
    , _lightSourceNode(LightSourceNodeInfo)
    , _performShading(PerformShadingInfo)
    , _ambientIntensity(AmbientIntensityInfo)
    , _diffuseIntensity(DiffuseIntensityInfo)
    , _circleColor(CircleColorInfo)
    , _circleWidth(CircleWidthInfo)
    , _circleFalloff(CircleFalloffInfo)
{
    addProperty(Fadeable::_opacity);

    auto onUpdateRep = [this]() {
        for (Molecules& mol : _molecules) {
            mol.representation.setType(
                static_cast<molecule::rep::Type>(_representation.value()),
                _repScale
            );
        }
    };

    auto onUpdateCol = [this]() {
        for (Molecules& mol : _molecules) {
            mol.representation.setColor(
                static_cast<molecule::rep::Color>(_coloring.value())
            );
        }
    };

    auto onUpdateFilter = [this]() {
        for (Molecules& mol : _molecules) {
            mol.representation.setFilter(_filter);
        }
    };

    const Parameters p = codegen::bake<Parameters>(dictionary);

    molecule::addTypeOptions(_representation);
    _representation = static_cast<int>(codegen::map<molecule::rep::Type>(
        p.representation.value_or(Parameters::Representation::SpaceFill)
    ));
    _representation.onChange(onUpdateRep);
    addProperty(_representation);

    molecule::addColorOptions(_coloring);
    _coloring = static_cast<int>(codegen::map<molecule::rep::Color>(
        p.coloring.value_or(Parameters::Coloring::ParticleType)
    ));
    _coloring.onChange(onUpdateCol);
    addProperty(_coloring);

    _repScale = p.repScale.value_or(_repScale);
    _repScale.onChange(onUpdateRep);
    addProperty(_repScale);

    _animationSpeed = p.animationSpeed.value_or(_animationSpeed);
    addProperty(_animationSpeed);

    _simulationSpeed = p.simulationSpeed.value_or(_simulationSpeed);
    addProperty(_simulationSpeed);

    _linearVelocity = p.linearVelocity;
    _angularVelocity = p.angularVelocity;

    _simulationBox = p.simulationBox;
    addProperty(_simulationBox);

    _collisionRadius = p.collisionRadius;

    _filter = p.filter.value_or(_filter);
    _filter.onChange(onUpdateFilter);
    addProperty(_filter);

    _lightSourceNode.onChange([this]() {
        const std::string& node = _lightSourceNode;
        if (!node.empty() && !sceneGraphNode(node)) {
            LWARNING(std::format(
                "Could not find node '{}' as illumination for '{}'", node, identifier()
            ));
        }
    });
    _lightSourceNode = p.lightSourceNode.value_or(_lightSourceNode);
    addProperty(_lightSourceNode);

    _performShading = p.performShading.value_or(_performShading);
    addProperty(_performShading);

    _ambientIntensity = p.ambientIntensity.value_or(_ambientIntensity);
    addProperty(_ambientIntensity);

    _diffuseIntensity = p.diffuseIntensity.value_or(_diffuseIntensity);
    addProperty(_diffuseIntensity);

    _circleColor = p.circleColor.value_or(_circleColor);
    _circleColor.setViewOption(Property::ViewOptions::Color);
    addProperty(_circleColor);

    _circleWidth = p.circleWidth.value_or(_circleWidth);
    addProperty(_circleWidth);

    _circleFalloff = p.circleFalloff.value_or(_circleFalloff);
    addProperty(_circleFalloff);

    for (const Parameters::MoleculeData& mod : p.molecules) {
        Molecules mol;
        mol.moleculeFile = mod.moleculeFile;
        mol.trajectoryFile = mod.trajectoryFile;
        for (int i = 0; i < mod.count; i++) {
            mol.states.push_back({
                .position = i == 0 ?
                    _simulationBox.value() / 2.0 :
                    glm::linearRand(glm::dvec3(0.0), _simulationBox.value()),
                .angle = glm::linearRand(0.0, glm::two_pi<double>()),
                .direction = glm::sphericalRand<double>(_linearVelocity),
                .rotationAxis = glm::sphericalRand<double>(_angularVelocity)
            });
        }
        _molecules.push_back(std::move(mol));
    }
    onUpdateRep();
    onUpdateCol();
    onUpdateFilter();

    setBoundingSphere(glm::compMax(_simulationBox.value()) / 2.0);

    // The circle is transparent. Rendering after the deferred casters prevents the
    // atmosphere of a planet from being drawn on top of the molecules
    setRenderBin(RenderBin::PostDeferredTransparent);
}

void RenderableSimulationBox::initializeGL() {
    ZoneScoped;

    // mdlib loads its OpenGL functions when the renderer is created, which has to happen
    // before the molecule creates any buffers
    global::moduleEngine->module<MoleculeModule>()->renderer();

    _billboard.program = opengl::ProgramObject::Build(
        "Simulationbox Billboard",
        absPath("${MODULE_MOLECULE}/shaders/billboard_vs.glsl"),
        absPath("${MODULE_MOLECULE}/shaders/billboard_fs.glsl")
    );
    opengl::updateUniformLocations(*_billboard.program, _billboard.uniforms);

    glCreateVertexArrays(1, &_billboard.vao);

    for (Molecules& mol : _molecules) {
        mol.molecule.initialize(
            molecule::MolecularSystem::load(mol.moleculeFile, mol.trajectoryFile)
        );
    }
}

void RenderableSimulationBox::deinitializeGL() {
    for (Molecules& mol : _molecules) {
        mol.representation.deinitialize();
        mol.molecule.deinitialize();
    }

    glDeleteVertexArrays(1, &_billboard.vao);
    _billboard.vao = 0;
    _billboard.program = nullptr;
}

void RenderableSimulationBox::update(const UpdateData& data) {
    ZoneScoped;

    _model.previous = _model.current;

    // Avoid updating if not in view, as it can be quite expensive
    if (!_renderableInView) {
        return;
    }
    _renderableInView = false;

    const double time = data.time.j2000Seconds();
    const double dt = time - data.previousFrameTime.j2000Seconds();

    ThreadPool& pool = global::moduleEngine->module<MoleculeModule>()->threadPool();
    for (Molecules& mol : _molecules) {
        const int64_t numFrames = mol.molecule.system().numFrames();
        if (numFrames > 0) {
            constexpr molecule::AnimationRepeatMode Mode =
                molecule::AnimationRepeatMode::PingPong;
            const double t = time * _animationSpeed;
            const double nextT = molecule::upcomingTime(t, dt * _animationSpeed);
            mol.molecule.setFrame(
                molecule::timeToFrame(t, numFrames, Mode),
                molecule::ApplyPbc::No,
                pool
            );
            mol.molecule.prefetch(molecule::timeToFrame(nextT, numFrames, Mode), pool);
        }
        mol.representation.update(mol.molecule, molecule::HasMoved(numFrames > 0));

        updateSimulation(mol, dt * _simulationSpeed);
    }
}

void RenderableSimulationBox::render(const RenderData& data, RendererTasks&) {
    ZoneScoped;

    const double distance = glm::distance(
        data.modelTransform.translation,
        data.camera.position()
    );
    if (distance == 0.0 || distance > MaxDistance) {
        return;
    }

    Camera camera = data.camera;
    camera.setScaling(ViewScale);

    // The parts of the molecules that reach out of the simulation box
    double extent = 0.0;
    for (const Molecules& mol : _molecules) {
        extent = std::max(
            extent,
            glm::length(mol.molecule.center()) + mol.molecule.radius() +
                mol.representation.extent(mol.molecule)
        );
    }

    // The scale of the simulation has to be the same along all axes
    const double scale =
        glm::compMax(data.modelTransform.scale) * ApparentDistance / distance;
    const molecule::MoleculeRenderer::View view = {
        .view = camera.combinedViewMatrix(),
        .projection = glm::dmat4(camera.sgctInternal.projectionMatrix())
    };
    _model.current =
        glm::translate(glm::dmat4(1.0), data.modelTransform.translation) *
        glm::scale(glm::dmat4(1.0), glm::dvec3(scale)) *
        glm::dmat4(data.modelTransform.rotation) *
        glm::translate(glm::dmat4(1.0), -_simulationBox.value() / 2.0);
    molecule::Light light = molecule::lightInWorldSpace(
        camera,
        data.modelTransform.translation,
        _lightSourceNode.value()
    );
    light.ambientIntensity = _ambientIntensity;
    light.diffuseIntensity = _diffuseIntensity;
    light.performShading = _performShading;
    const molecule::MoleculeRenderer::Placement placement = {
        .model = _model,
        .center = _simulationBox.value() / 2.0,
        .radius = glm::length(_simulationBox.value()) / 2.0 + extent,
        .light = light
    };
    if (!molecule::MoleculeRenderer::isVisible(view, placement)) {
        return;
    }
    _renderableInView = true;

    const md_temp_scope_t memory = md_temp_begin();
    defer { md_temp_end(memory); };

    using Instance = molecule::MoleculeRenderer::Instance;
    Instance* instances = md_temp_alloc_array(memory, Instance, _molecules.size());
    size_t numInstances = 0;
    for (Molecules& mol : _molecules) {
        if (mol.transforms.empty()) {
            // mdlib draws a single molecule if there are no copies
            continue;
        }

        const md_gl_copies_t copies = {
            .transforms = glm::value_ptr(mol.transforms.front()),
            .prev_transforms = mol.previousTransforms.empty() ?
                nullptr :
                glm::value_ptr(mol.previousTransforms.front()),
            .count = static_cast<uint32_t>(mol.transforms.size())
        };
        const std::optional<md_gl_rep_t> representation =
            mol.representation.glRep(mol.molecule, copies);
        if (representation) {
            instances[numInstances] = {
                &mol.molecule.glMolecule(),
                *representation,
                placement
            };
            numInstances++;
        }
    }

    MoleculeModule* mod = global::moduleEngine->module<MoleculeModule>();
    mod->renderer().render(
        std::span(instances, numInstances),
        view,
        opacity(),
        mod->renderSettings()
    );

    renderCircle(data, camera, scale, distance);
}

void RenderableSimulationBox::renderCircle(const RenderData& data, const Camera& camera,
                                           double scale, double distance)
{
    const glm::dmat4 model =
        camera.combinedViewMatrix() *
        glm::translate(glm::dmat4(1.0), data.modelTransform.translation) *
        glm::scale(glm::dmat4(1.0), _simulationBox.value() * scale);
    const glm::dmat4 faceCamera = glm::inverse(camera.viewRotationMatrix());
    const glm::dmat4 projection = glm::dmat4(camera.sgctInternal.projectionMatrix());
    const double width =
        distance / glm::compMax(_simulationBox.value() * data.modelTransform.scale) *
        0.01 * _circleWidth;
    // The distance along the view axis in the view space of the scene
    const double depth =
        -(model * glm::dvec4(0.0, 0.0, 0.0, 1.0)).z * data.camera.scaling() / ViewScale;

    if (_billboard.program->isDirty()) [[unlikely]] {
        _billboard.program->rebuildFromFile();
        opengl::updateUniformLocations(*_billboard.program, _billboard.uniforms);
    }
    _billboard.program->activate();
    _billboard.program->setUniform(
        _billboard.uniforms.transform,
        glm::mat4(projection * model * faceCamera)
    );
    _billboard.program->setUniform(
        _billboard.uniforms.strokeWidth,
        static_cast<float>(width)
    );
    _billboard.program->setUniform(
        _billboard.uniforms.strokeFalloffExp,
        _circleFalloff == 0.f ? std::numeric_limits<float>::max() : 1.f / _circleFalloff
    );
    _billboard.program->setUniform(
        _billboard.uniforms.fragDepth,
        static_cast<float>(depth)
    );
    _billboard.program->setUniform(_billboard.uniforms.strokeColor, _circleColor);
    _billboard.program->setUniform(_billboard.uniforms.opacity, opacity());

    // The inside of the circle is transparent and must not hide what is behind it
    glDepthMask(GL_FALSE);
    glEnable(GL_BLEND);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glDisable(GL_CULL_FACE);

    glBindVertexArray(_billboard.vao);
    glDrawArrays(GL_TRIANGLES, 0, 6);
    glBindVertexArray(0);
    _billboard.program->deactivate();

    global::renderEngine->openglStateCache().resetCachedStates();
}

void RenderableSimulationBox::updateSimulation(Molecules& mol, double dt) {
    // Update positions / rotations
    for (Molecules::State& molecule : mol.states) {
        molecule.position += molecule.direction * dt;
        molecule.position = glm::mod(molecule.position, _simulationBox.value());
        molecule.angle += glm::length(molecule.rotationAxis) * dt;
    }

    const double collRadiusSquared = _collisionRadius * _collisionRadius;

    // Compute collisions
    // Those collisions are really simplistic, they assume spherical boundaries, equal
    // mass, and are order-dependent
    for (auto it1 = mol.states.begin(); it1 != mol.states.end(); it1++) {
        for (auto it2 = std::next(it1); it2 != mol.states.end(); it2++) {
            Molecules::State& m1 = *it1;
            Molecules::State& m2 = *it2;

            glm::dvec3 distVec = m2.position - m1.position;
            double distSquared = glm::dot(distVec, distVec);

            if (distSquared >= collRadiusSquared ||
                glm::dot(m1.direction, m2.direction) >= 0.f)
            {
                continue;
            }

            // Collision detected
            double dist = std::sqrt(distSquared);
            double intersection = 2.0 * _collisionRadius - dist;
            // Swap the direction components normal to the collision plane from the 2
            // molecules. (simplistic elastic collision of 2 spheres with same mass)
            glm::dvec3 dir = distVec / dist;
            glm::dvec3 compM1 = dir * glm::dot(m1.direction, dir);
            glm::dvec3 compM2 = -dir * glm::dot(m2.direction, -dir);
            m1.direction = m1.direction - compM1 + compM2;
            m2.direction = m2.direction - compM2 + compM1;

            // Move the spheres away from each other (not intersecting)
            m1.position += -dir * intersection;
            m2.position += dir * intersection;
        }
    }

    std::swap(mol.transforms, mol.previousTransforms);
    mol.transforms.clear();
    for (const Molecules::State& state : mol.states) {
        glm::dmat4 transform = glm::translate(glm::dmat4(1.0), state.position);
        if (state.rotationAxis != glm::dvec3(0.0)) {
            transform = glm::rotate(transform, state.angle, state.rotationAxis);
        }
        mol.transforms.emplace_back(transform);
    }
}

} // namespace openspace
