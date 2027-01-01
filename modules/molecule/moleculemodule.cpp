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

#include <modules/molecule/moleculemodule.h>

#include <modules/molecule/src/moleculerenderer.h>
#include <modules/molecule/src/renderablemolecule.h>
#include <modules/molecule/src/renderablesimulationbox.h>
#include <openspace/documentation/documentation.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/templatefactory.h>
#include <openspace/rendering/renderable.h>
#include <openspace/scripting/lualibrary.h>
#include <openspace/util/factorymanager.h>
#include <core/md_log.h>
#include <algorithm>
#include <thread>

namespace {
    using namespace openspace;

    constexpr BoolPropertyInfo AmbientOcclusionEnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Determines whether the parts of the molecules that receive less "
            "light from their surroundings are darkened.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr FloatPropertyInfo AmbientOcclusionIntensityInfo = {
        .identifier = "Intensity",
        .name = "Intensity",
        .description = "Controls the strength of the ambient occlusion effect. Higher "
            "values darken occluded areas more strongly.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 5.f,
            .minMax = { 0.f, 20.f }
        }
    };

    constexpr BoolPropertyInfo ShadowsEnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Determines whether the molecules cast shadows onto themselves.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr FloatPropertyInfo ShadowsSoftnessInfo = {
        .identifier = "Softness",
        .name = "Softness",
        .description = "The angular radius of the light source in degrees. Shadows get "
            "softer with the distance to the object that casts them, which is more "
            "pronounced with larger values.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 10.f,
            .minMax = { 0.f, 45.f }
        }
    };

    constexpr FloatPropertyInfo ExposureInfo = {
        .identifier = "Exposure",
        .name = "Exposure",
        .description = "Controls the brightness with which all molecules are rendered.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.1f, 10.f }
        }
    };

    void logMessage(md_logger_o*, md_log_type_t type, const char* message) {
        constexpr std::string_view Category = "mdlib";
        switch (type) {
            case MD_LOG_TYPE_INFO:
                LINFOC(Category, message);
                break;
            case MD_LOG_TYPE_DEBUG:
                LDEBUGC(Category, message);
                break;
            case MD_LOG_TYPE_ERROR:
                LERRORC(Category, message);
                break;
            default:
                throw MissingCaseException();
        }
    }

    // Forwards the messages of mdlib to our log. This has to stay valid while it is
    // registered
    constexpr md_logger_i Logger = {
        .inst = nullptr,
        .log = logMessage
    };
} // namespace

namespace openspace {

MoleculeModule::AmbientOcclusion::AmbientOcclusion()
    : PropertyOwner({
        "AmbientOcclusion",
        "Ambient occlusion",
        "Settings for the ambient occlusion of all molecules."
    })
    , enabled(AmbientOcclusionEnabledInfo)
    , intensity(AmbientOcclusionIntensityInfo)
{
    addProperty(enabled);
    addProperty(intensity);
}

MoleculeModule::Shadows::Shadows()
    : PropertyOwner({
        "Shadows",
        "Shadows",
        "Settings for the shadows of all molecules."
    })
    , enabled(ShadowsEnabledInfo)
    , softness(ShadowsSoftnessInfo)
{
    addProperty(enabled);
    addProperty(softness);
}

MoleculeModule::MoleculeModule()
    : OpenSpaceModule(Name)
    , _exposure(ExposureInfo)
    , _threadPool(std::max(std::thread::hardware_concurrency() / 2, 2u))
{
    // @TODO (2026-02-11, abock) These settings should be made configurable from the cfg
    // file at some point
    addPropertySubOwner(_ambientOcclusion);
    addPropertySubOwner(_shadows);
    addProperty(_exposure);
}

MoleculeModule::~MoleculeModule() {}

void MoleculeModule::internalInitialize(const Dictionary&) {
    TemplateFactory<Renderable>* fRenderable =
        FactoryManager::ref().factory<Renderable>();
    assert_msg(fRenderable, "No renderable factory existed");
    fRenderable->registerClass<RenderableMolecule>("RenderableMolecule");
    fRenderable->registerClass<RenderableSimulationBox>("RenderableSimulationBox");

    md_log_unregister(md_default_logger);
    md_log_register(&Logger);
}

void MoleculeModule::internalDeinitialize() {
    md_log_unregister(&Logger);
    md_log_register(md_default_logger);
}

void MoleculeModule::internalDeinitializeGL() {
    _renderer = nullptr;
}

molecule::MoleculeRenderer& MoleculeModule::renderer() {
    if (!_renderer) {
        _renderer = std::make_unique<molecule::MoleculeRenderer>();
    }
    return *_renderer;
}

molecule::RenderSettings MoleculeModule::renderSettings() const {
    return {
        .exposure = _exposure,
        .useAmbientOcclusion = _ambientOcclusion.enabled,
        .ambientOcclusionIntensity = _ambientOcclusion.intensity,
        .useShadows = _shadows.enabled,
        .shadowSoftness = _shadows.softness
    };
}

ThreadPool& MoleculeModule::threadPool() {
    return _threadPool;
}

std::vector<Documentation> MoleculeModule::documentations() const {
    return {
        RenderableMolecule::Documentation(),
        RenderableSimulationBox::Documentation()
    };
}

LuaLibrary MoleculeModule::luaLibrary() const {
    return {
        .name = "molecule",
        .scripts = {
            absPath("${MODULE_MOLECULE}/scripts/pdb.lua")
        }
    };
}

} // namespace openspace
