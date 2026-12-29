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

#include <modules/molecule/src/renderablemolecule.h>

#include <modules/molecule/moleculemodule.h>
#include <modules/molecule/src/animation.h>
#include <modules/molecule/src/lighting.h>
#include <modules/molecule/src/molecularsystem.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/glm.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/profiling.h>
#include <openspace/query/query.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/util/timemanager.h>
#include <openspace/util/updatestructures.h>
#include <core/md_allocator.h>
#include <algorithm>
#include <format>
#include <optional>
#include <ranges>
#include <span>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableMolecule";

    using molecule::AnimationRepeatMode;

    // The molecules are not shown if they are further away than this
    constexpr double MaxDistance = 10000.0;

    // The scale of the view space in which the molecules are rendered. This only has an
    // influence on the separation of the eyes in stereoscopic rendering
    constexpr float ViewScale = 0.1f;

    constexpr StringPropertyInfo MoleculeFileInfo = {
        .identifier = "MoleculeFile",
        .name = "Molecule file",
        .description = "The path to the file from which the molecular structure is read.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr StringPropertyInfo TrajectoryFileInfo = {
        .identifier = "TrajectoryFile",
        .name = "Trajectory file",
        .description = "The path to the file from which the trajectory information is "
            "read.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes
    };

    constexpr StringPropertyInfo LightSourceNodeInfo = {
        .identifier = "LightSourceNode",
        .name = "Light source",
        .description = "The identifier of the scene graph node, for example the Sun, "
            "that illuminates the molecule. If not specified, the light is attached to "
            "the camera and comes from its upper right.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr BoolPropertyInfo PerformShadingInfo = {
        .identifier = "PerformShading",
        .name = "Perform shading",
        .description = "Determines whether the light is applied to the molecule. If this "
            "is disabled, only the ambient occlusion and the shadows are applied to the "
            "colors. This is meant for the inside of an atmosphere, which applies its "
            "own light. In that case, the light source should be the Sun.",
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

    constexpr BoolPropertyInfo ApplyPbcInfo = {
        .identifier = "ApplyPbc",
        .name = "Apply periodic boundary",
        .description = "Applies the periodic boundary conditions to the interpolated "
            "frames of the trajectory, which makes molecules whole that are split by the "
            "boundary and keeps all of them inside of the periodic cell.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo EnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Enables the representation.",
        .visibility = Visibility::User,
    };

    constexpr OptionPropertyInfo TypeInfo = {
        .identifier = "Type",
        .name = "Type",
        .description = "The visual representation type to use for the molecule.",
        .visibility = Visibility::User
    };

    constexpr OptionPropertyInfo ColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "The color mapping for the atoms.",
        .visibility = Visibility::User
    };

    constexpr Vec4PropertyInfo UniformColorInfo = {
        .identifier = "UniformColor",
        .name = "Uniform color",
        .description = "The uniform color to apply for the representation if that color "
            "mode is selected. The alpha value is the opacity of the representation as a "
            "whole.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec4(0.f),
            .minMax = { glm::vec4(0.f), glm::vec4(1.f) }
        }
    };

    constexpr StringPropertyInfo FilterInfo = {
        .identifier = "Filter",
        .name = "Filter",
        .description = "The filter used to remove parts of the dataset.",
        .visibility = Visibility::User
    };

    constexpr FloatPropertyInfo ScaleInfo = {
        .identifier = "Scale",
        .name = "Scale",
        .description = "Scale for the geometric representation of atoms.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 10.f }
        }
    };

    constexpr DoublePropertyInfo AnimationBaseScaleInfo = {
        .identifier = "AnimationBaseScale",
        .name = "Animation base scale",
        .description = "Base scale for the animation. Tune this to sync up its animation "
            "with other trajectories.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = 1.0,
            .minMax = { 0.0, 1e20 }
        }
    };

    constexpr DoublePropertyInfo AnimationSpeedInfo = {
        .identifier = "AnimationSpeed",
        .name = "Animation speed",
        .description = "Playback speed of the animation (in frames per second).",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 1.0,
            .minMax = { -100.0, 100.0 }
        }
    };

    constexpr OptionPropertyInfo AnimationRepeatModeInfo = {
        .identifier = "AnimationRepeatMode",
        .name = "Animation repeat mode",
        .description = "Controls how the animation should be repeated when the end of "
            "the animation is reached.",
        .visibility = Visibility::AdvancedUser
    };

    // Used to render a single molecular system, which can be either static or dynamic.
    // The rendering is done using the rendering engine of the
    // [ViaMD](https://github.com/scanberg/viamd) framework. Many of the parameters are
    // described in greater detail on their [Wiki](https://github.com/scanberg/viamd/wiki)
    // page. It is possible to assign multiple representations to a molecular structure
    // and specify individual settings per representation, including the ability to filter
    // using ViaMD's powerful filtering scripting language.
    //
    // The current implementation supports the loading of "PDB", "mmCIF", "Gromacs",
    // "XYZ", "XMOL", "ARC", and "LAMMPS" files for the molecular structure and "PDB",
    // "XTC", "TRR", "DCD", "XYZ", "XMOL", "ARC", and "LAMMPS" files for the optional
    // trajectories. Coarse grained structures are detected automatically.
    //
    // If no trajectory file is provided only the structural information is shown.
    struct [[codegen::Dictionary(RenderableMolecule)]] Parameters {
        std::filesystem::path moleculeFile [[codegen::Info(MoleculeFileInfo)]];

        std::optional<std::filesystem::path> trajectoryFile
            [[codegen::Info(TrajectoryFileInfo)]];

        // This is a representation of a molecular dataset. Each representation is
        // rendered independently and can contain different rendering and filtering
        // parameters.
        struct Representation {
            enum class [[codegen::map(molecule::rep::Type)]] Type {
                SpaceFill,
                Licorice,
                BallAndStick,
                Ribbons,
                Cartoon
            };

            enum class [[codegen::map(molecule::rep::Color)]] Color {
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
                Uniform,
                Cpk,
                AtomIndex,
                ResId
            };

            // Determines whether this `Representation` is enabled or not. If it is
            // enabled, it will be rendered, if it is not enabled, it will be hidden.
            std::optional<bool> enabled;

            // The type of representation that should be used. `Ribbons` only show
            // proteins, `Cartoon` shows proteins, lipids, and nucleic acids.
            std::optional<Type> type;

            // The method by which the selected representation should be colored. The
            // particles are the atoms, or the beads of a coarse grained structure. The
            // parts of `PartIndex` are the strands of polymers, ligands, and the
            // individual water molecules. `Cpk`, `AtomIndex`, and `ResId` are the former
            // names of `ParticleType`, `ParticleIndex`, and `ResName`.
            std::optional<Color> color;

            // The ViaMD filter that can be used to filter atoms, residues, chains, and
            // other primary or secondary structures.
            std::optional<std::string> filter;

            // A scaling factor that causes a different scaling effect depending on the
            // selected representation type. In general, a larger value will cause the
            // representation to be rendered larger and more prominently.
            std::optional<float> scale;

            // The color of all atoms if the `Color` is `Uniform`. The alpha value is the
            // opacity of the representation as a whole.
            std::optional<glm::vec4> uniformColor;
        };

        // The list of representations that are used to render this molecular dataset.
        // Each representation can consist of a representation type, a coloring method,
        // and an optional filter and scaling that can be applied to each representation
        // individually.
        std::optional<std::vector<Representation>> representations;

        std::optional<std::string> lightSourceNode [[codegen::Info(LightSourceNodeInfo)]];

        std::optional<bool> performShading [[codegen::Info(PerformShadingInfo)]];

        std::optional<float> ambientIntensity [[codegen::Info(AmbientIntensityInfo)]];

        std::optional<float> diffuseIntensity [[codegen::Info(DiffuseIntensityInfo)]];

        std::optional<bool> applyPbc [[codegen::Info(ApplyPbcInfo)]];

        std::optional<double> animationBaseScale
            [[codegen::Info(AnimationBaseScaleInfo)]];

        std::optional<double> animationSpeed [[codegen::Info(AnimationSpeedInfo)]];

        enum class [[codegen::map(AnimationRepeatMode)]] AnimationRepeatMode {
            PingPong,
            Wrap,
            Clamp
        };

        std::optional<AnimationRepeatMode> animationRepeatMode
            [[codegen::Info(AnimationRepeatModeInfo)]];
    };
} // namespace
#include "renderablemolecule_codegen.cpp"

namespace openspace {

Documentation RenderableMolecule::Documentation() {
    return codegen::doc<Parameters>(
        "molecule_renderable_molecule",
        Renderable::Documentation()
    );
}

RenderableMolecule::RenderableMolecule(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _localEpoch(global::timeManager->time().j2000Seconds())
    , _repProps({ "Representations" })
    , _moleculeFile(MoleculeFileInfo)
    , _trajectoryFile(TrajectoryFileInfo)
    , _lightSourceNode(LightSourceNodeInfo)
    , _performShading(PerformShadingInfo)
    , _ambientIntensity(AmbientIntensityInfo)
    , _diffuseIntensity(DiffuseIntensityInfo)
    , _applyPbc(ApplyPbcInfo)
    , _animationBaseScale(AnimationBaseScaleInfo)
    , _animationSpeed(AnimationSpeedInfo)
    , _animationRepeatMode(AnimationRepeatModeInfo)
{
    addProperty(Fadeable::_opacity);

    Parameters p = codegen::bake<Parameters>(dictionary);

    _moleculeFile = p.moleculeFile.string();
    addProperty(_moleculeFile);

    if (p.trajectoryFile.has_value()) {
        _trajectoryFile = p.trajectoryFile->string();
    }
    addProperty(_trajectoryFile);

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

    if (!p.representations.has_value()) {
        // Add a default representation if none were supplied
        Parameters::Representation rep = {
            .enabled = true,
            .type = Parameters::Representation::Type::SpaceFill,
            .color = Parameters::Representation::Color::ParticleType,
            .filter = "",
            .scale = 1.f,
            .uniformColor = glm::vec4(1.f)
        };
        p.representations = { rep };
    }

    for (Parameters::Representation& rep : *p.representations) {
        rep.type = rep.type.value_or(Parameters::Representation::Type::SpaceFill);
        rep.color = rep.color.value_or(Parameters::Representation::Color::ParticleType);

        auto r = std::make_unique<Representation>(
            _repProps.propertySubOwners().size(),
            rep.enabled.value_or(true),
            codegen::map<molecule::rep::Type>(*rep.type),
            codegen::map<molecule::rep::Color>(rep.color.value()),
            rep.filter.value_or(""),
            rep.scale.value_or(1.f),
            rep.uniformColor.value_or(glm::vec4(1.f))
        );
        _repProps.addPropertySubOwner(r.get());
        _repData.push_back(std::move(r));
    }

    _animationBaseScale = p.animationBaseScale.value_or(_animationBaseScale);
    addProperty(_animationBaseScale);

    addPropertySubOwner(_repProps);

    _applyPbc = p.applyPbc.value_or(_applyPbc);
    // The current frame has to be set again, also if the time is paused
    _applyPbc.onChange([this]() { _frame = -1.0; });
    addProperty(_applyPbc);

    _animationSpeed = p.animationSpeed.value_or(_animationSpeed);
    _animationSpeed.setReadOnly(!p.trajectoryFile.has_value());
    addProperty(_animationSpeed);

    _animationRepeatMode.addOptions({
        { std::to_underlying(AnimationRepeatMode::PingPong), "PingPong" },
        { std::to_underlying(AnimationRepeatMode::Wrap), "Wrap" },
        { std::to_underlying(AnimationRepeatMode::Clamp), "Clamp" }
    });
    _animationRepeatMode = static_cast<int>(
        codegen::map<AnimationRepeatMode>(
            p.animationRepeatMode.value_or(Parameters::AnimationRepeatMode::PingPong)
        )
    );
    _animationRepeatMode.setReadOnly(!p.trajectoryFile.has_value());
    addProperty(_animationRepeatMode);
}

void RenderableMolecule::initializeGL() {
    ZoneScoped;

    // mdlib loads its OpenGL functions when the renderer is created, which has to happen
    // before the molecule creates any buffers
    global::moduleEngine->module<MoleculeModule>()->renderer();

    const std::string trajectoryFile = _trajectoryFile;
    _molecule.initialize(
        molecule::MolecularSystem::load(
            _moleculeFile.value(),
            trajectoryFile.empty() ?
                std::nullopt :
                std::optional<std::filesystem::path>(trajectoryFile)
        )
    );

    setBoundingSphere(_molecule.radius() * 2.0);
    _isInitialized = true;
}

void RenderableMolecule::deinitializeGL() {
    _isInitialized = false;
    for (const std::unique_ptr<Representation>& rep : _repData) {
        rep->data.deinitialize();
    }
    _molecule.deinitialize();
}

void RenderableMolecule::update(const UpdateData& data) {
    _model.previous = _model.current;

    // Transparent representations are blended after all opaque molecules are rendered. If
    // the molecule is in any other bin than `Opaque`, all of it is rendered in that bin
    const bool hasTransparency = std::any_of(
        _repData.begin(),
        _repData.end(),
        [](const std::unique_ptr<Representation>& rep) {
            return rep->enabled && rep->data.opacity() < 1.f;
        }
    );
    if (hasTransparency && renderBin() == RenderBin::Opaque) {
        _secondaryRenderBin = RenderBin::PreDeferredTransparent;
    }
    else {
        _secondaryRenderBin = std::nullopt;
    }

    // Avoid updating if not in view, as it can be quite expensive
    if (!_renderableInView) {
        return;
    }
    _renderableInView = false;

    const bool hasMoved = updateTrajectoryFrame(data);
    for (const std::unique_ptr<Representation>& rep : _repData) {
        if (rep->enabled) {
            rep->data.update(_molecule, molecule::HasMoved(hasMoved));
        }
    }
}

void RenderableMolecule::render(const RenderData& data, RendererTasks&) {
    Camera camera = data.camera;
    camera.setScaling(ViewScale);
    const molecule::MoleculeRenderer::View view = {
        .view = camera.combinedViewMatrix(),
        .projection = glm::dmat4(camera.sgctInternal.projectionMatrix())
    };
    renderMolecule(data, view);

    // Lighting all molecules together is a lot faster, but nothing is called between the
    // `Opaque` render bin and the following ones, in which other objects are blended on
    // top. This is why the last molecule starts it, even if it is not in view itself
    const bool isOpaqueBin =
        data.renderBinMask == static_cast<int8_t>(RenderBin::Opaque);
    if (isOpaqueBin && isLastLitTogether()) {
        MoleculeModule* mod = global::moduleEngine->module<MoleculeModule>();
        mod->renderer().renderShared(view, mod->renderSettings());
    }
}

void RenderableMolecule::renderMolecule(const RenderData& data,
                                        const molecule::MoleculeRenderer::View& view)
{
    ZoneScoped;

    const double distance = glm::distance(
        data.modelTransform.translation,
        data.camera.position()
    );
    if (distance > MaxDistance) {
        return;
    }

    double extent = 0.0;
    for (const std::unique_ptr<Representation>& rep : _repData) {
        if (rep->enabled) {
            extent = std::max(extent, rep->data.extent(_molecule));
        }
    }

    // The scale of a molecule has to be the same along all axes
    const double scale = glm::compMax(data.modelTransform.scale);
    _model.current =
        glm::translate(glm::dmat4(1.0), data.modelTransform.translation) *
        glm::scale(glm::dmat4(1.0), glm::dvec3(scale)) *
        glm::dmat4(data.modelTransform.rotation) *
        glm::translate(glm::dmat4(1.0), -_molecule.cellCenter());
    molecule::Light light = molecule::lightInWorldSpace(
        data.camera,
        data.modelTransform.translation,
        _lightSourceNode.value()
    );
    light.ambientIntensity = _ambientIntensity;
    light.diffuseIntensity = _diffuseIntensity;
    light.performShading = _performShading;
    const molecule::MoleculeRenderer::Placement placement = {
        .model = _model,
        .center = _molecule.center(),
        .radius = _molecule.radius() + extent,
        .light = light
    };
    if (!molecule::MoleculeRenderer::isVisible(view, placement)) {
        return;
    }
    _renderableInView = true;

    const md_temp_scope_t memory = md_temp_begin();
    defer { md_temp_end(memory); };

    using Instance = molecule::MoleculeRenderer::Instance;
    Instance* opaqueInstances = md_temp_alloc_array(memory, Instance, _repData.size());
    Instance* transparentInstances =
        md_temp_alloc_array(memory, Instance, _repData.size());
    float* opacities = md_temp_alloc_array(memory, float, _repData.size());
    size_t numOpaque = 0;
    size_t numTransparent = 0;
    for (const std::unique_ptr<Representation>& rep : _repData) {
        if (!rep->enabled) {
            continue;
        }
        const std::optional<md_gl_rep_t> representation =
            rep->data.glRep(_molecule, {});
        if (!representation) {
            continue;
        }

        const Instance instance = { &_molecule.glMolecule(), *representation, placement };
        const float repOpacity = rep->data.opacity();
        if (repOpacity >= 1.f) {
            opaqueInstances[numOpaque] = instance;
            numOpaque++;
        }
        else if (repOpacity > 0.f) {
            transparentInstances[numTransparent] = instance;
            opacities[numTransparent] = opacity() * repOpacity;
            numTransparent++;
        }
    }

    MoleculeModule* mod = global::moduleEngine->module<MoleculeModule>();
    const molecule::RenderSettings settings = mod->renderSettings();
    // Both can be true, as a screen space renderable requests all render bins at once
    const bool isPrimary = matchesRenderBinMask(data.renderBinMask);
    const bool isSecondary = matchesSecondaryRenderBin(data.renderBinMask);
    if (isPrimary) {
        const std::span<Instance> instances = std::span(opaqueInstances, numOpaque);
        const bool isOpaqueBin =
            data.renderBinMask == static_cast<int8_t>(RenderBin::Opaque);
        if (isOpaqueBin && isLitTogether()) {
            mod->renderer().addShared(instances);
        }
        else {
            mod->renderer().render(instances, view, opacity(), settings);
        }
    }
    if (isSecondary || !_secondaryRenderBin.has_value()) {
        // Each representation is blended as a whole, just like a molecule that is fading
        for (size_t i = 0; i < numTransparent; i++) {
            mod->renderer().render(
                std::span(&transparentInstances[i], 1),
                view,
                opacities[i],
                settings
            );
        }
    }
}

void RenderableMolecule::renderSecondary(const RenderData& data, RendererTasks& tasks) {
    render(data, tasks);
}

bool RenderableMolecule::isLitTogether() const {
    // These are the conditions under which the scene graph node calls `render`. The owner
    // is not a node if this is part of another renderable, such as a RenderableSwitch
    const SceneGraphNode* node = dynamic_cast<const SceneGraphNode*>(owner());
    return node && node->isTimeFrameActive() && _isInitialized && isEnabled() &&
        opacity() >= 1.f && renderBin() == RenderBin::Opaque;
}

bool RenderableMolecule::isLastLitTogether() const {
    // The nodes are rendered in the order of this list
    const std::vector<SceneGraphNode*>& nodes =
        global::renderEngine->scene()->allSceneGraphNodes();
    for (const SceneGraphNode* node : std::views::reverse(nodes)) {
        const RenderableMolecule* molecule =
            dynamic_cast<const RenderableMolecule*>(node->renderable());
        if (molecule && molecule->isLitTogether()) {
            return molecule == this;
        }
    }
    return false;
}

bool RenderableMolecule::updateTrajectoryFrame(const UpdateData& data) {
    const int64_t numFrames = _molecule.system().numFrames();
    if (numFrames == 0) {
        return false;
    }

    const double speed = _animationBaseScale * _animationSpeed;
    const double time = (data.time.j2000Seconds() - _localEpoch) * speed;
    const double timeStep =
        (data.time.j2000Seconds() - data.previousFrameTime.j2000Seconds()) * speed;
    const AnimationRepeatMode mode =
        static_cast<AnimationRepeatMode>(_animationRepeatMode.value());

    const double frame = molecule::timeToFrame(time, numFrames, mode);
    const bool hasMoved = frame != _frame;
    // The same frame is set again after the last movement, as the atoms are only then
    // rendered as not moving
    if (hasMoved || _isMoving) {
        _frame = frame;
        _isMoving = hasMoved;
        ThreadPool& pool = global::moduleEngine->module<MoleculeModule>()->threadPool();
        _molecule.setFrame(frame, molecule::ApplyPbc(_applyPbc), pool);
        const double upcoming = molecule::upcomingTime(time, timeStep);
        _molecule.prefetch(molecule::timeToFrame(upcoming, numFrames, mode), pool);
    }
    return hasMoved;
}

RenderableMolecule::Representation::Representation(size_t number, bool enabled_,
                                                   molecule::rep::Type type_,
                                                   molecule::rep::Color color_,
                                                   std::string filter_, float scale_,
                                                   glm::vec4 uniformColor_)
    : PropertyOwner({
        .identifier = std::format("rep{}", number),
        .name = std::format("Representation {}", number),
        .description = std::format("Visual representation of molecule {}", number),
    })
    , enabled(EnabledInfo)
    , type(TypeInfo)
    , color(ColorInfo)
    , filter(FilterInfo)
    , scale(ScaleInfo)
    , uniformColor(UniformColorInfo)
{
    auto updateType = [this]() {
        data.setType(static_cast<molecule::rep::Type>(type.value()), scale);
    };
    auto updateColor = [this]() {
        data.setColor(static_cast<molecule::rep::Color>(color.value()), uniformColor);
    };

    enabled = enabled_;
    addProperty(enabled);

    molecule::addTypeOptions(type);
    type = static_cast<int>(type_);
    type.onChange(updateType);
    addProperty(type);

    molecule::addColorOptions(color);
    color.addOption(std::to_underlying(molecule::rep::Color::Uniform), "Uniform");
    color = static_cast<int>(color_);
    color.onChange(updateColor);
    addProperty(color);

    filter = std::move(filter_);
    filter.onChange([this]() { data.setFilter(filter); });
    addProperty(filter);

    scale = scale_;
    scale.onChange(updateType);
    addProperty(scale);

    uniformColor = uniformColor_;
    uniformColor.setViewOption(Property::ViewOptions::Color);
    uniformColor.onChange(updateColor);
    addProperty(uniformColor);

    updateType();
    updateColor();
    data.setFilter(filter);
}

} // namespace openspace
