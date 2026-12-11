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

#include <modules/telemetry/telemetrymodule.h>

#include <modules/telemetry/include/general/anglemodetelemetry.h>
#include <modules/telemetry/include/general/cameratelemetry.h>
#include <modules/telemetry/include/general/focustelemetry.h>
#include <modules/telemetry/include/general/nodestelemetry.h>
#include <modules/telemetry/include/general/timetelemetry.h>
#include <modules/telemetry/include/specific/planetscomparesonification.h>
#include <modules/telemetry/include/specific/planetsoverviewsonification.h>
#include <modules/telemetry/include/specific/planetssonification.h>
#include <modules/telemetry/include/telemetrybase.h>
#include <openspace/camera/camera.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/globalscallbacks.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/misc/dictionary.h>
#include <openspace/scene/scene.h>
#include <openspace/scripting/lualibrary.h>
#include <chrono>
#include <limits>
#include <optional>
#include <type_traits>
#include <utility>

namespace {
    using namespace openspace;

    constexpr BoolPropertyInfo EnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "Enable or disable all gathering of telemetry information.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr StringPropertyInfo IpAddressInfo = {
        .identifier = "IpAddress",
        .name = "IP address",
        .description = "The network IP address that the telemetry Open Sound Control "
            "messages is sent to.",
        .visibility = Visibility::User,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = "127.0.0.1"
        }
    };

    constexpr IntPropertyInfo PortInfo = {
        .identifier = "Port",
        .name = "Port",
        .description = "The network port that the telemetry Open Sound Control messages "
            "are sent to.",
        .visibility = Visibility::User,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = 57120,
            .minMax = { 1025, 65536 }
        }
    };

    constexpr OptionPropertyInfo AngleCalculationModeInfo = {
        .identifier = "AngleCalculationMode",
        .name = "Angle calculation mode",
        .description = "This setting changes the method used to calculate any angles in "
            "the telemetries. The Horizontal mode, generally works well for flat "
            "displays or forward facing immersive environments. The Circular mode, "
            "generally works well for centered fisheye displays or omnidirectional "
            "immersive environments. For more information, see the pages \"Angle "
            "Calculations\" and \"Surround Sound Configurations\"on the OpenSpace "
            "documentation page.",
        .visibility = Visibility::User
    };

    constexpr BoolPropertyInfo IncludeElevationAngleInfo = {
        .identifier = "IncludeElevationAngle",
        .name = "Include elevation angle",
        .description = "This setting determines if an additional elevation angle should "
            "be calculated for the telemetries that calculate angles. This angle "
            "determines where the object is placed within a vertical plane of reference "
            "in relation to the camera, i.e the height in relation to the horizontal "
            "plane of reference. The method used for this calculation also depends on "
            "the angle calculation mode. For more information, see the page \"Angle "
            "Calculations\" on the OpenSpace documentation page.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    struct [[codegen::Dictionary(TelemetryModule)]] Parameters {
        std::optional<std::string> ipAddress [[codegen::Info(IpAddressInfo)]];

        std::optional<int> port [[codegen::Info(PortInfo), codegen::inrange(1, 65535)]];

        enum class
        [[codegen::map(openspace::TelemetryModule::AngleCalculationMode)]]
        AngleCalculationMode {
            Horizontal,
            Circular
        };

        std::optional<AngleCalculationMode> angleCalculationMode
            [[codegen::Info(AngleCalculationModeInfo)]];

        std::optional<bool> includeElevationAngle
            [[codegen::Info(IncludeElevationAngleInfo)]];
    };
} // namespace
#include "telemetrymodule_codegen.cpp"

namespace openspace {

TelemetryModule::TelemetryModule()
    : OpenSpaceModule("Telemetry")
    , _enabled(EnabledInfo)
    , _ipAddress(IpAddressInfo)
    , _port(PortInfo)
    , _modeOptions(AngleCalculationModeInfo)
    , _includeElevationAngle(IncludeElevationAngleInfo)
{
    addProperty(_enabled);
    addProperty(_ipAddress);
    addProperty(_port);

    // Add options to the drop down menu
    _modeOptions.addOptions({
        { std::to_underlying(AngleCalculationMode::Horizontal), "Horizontal" },
        { std::to_underlying(AngleCalculationMode::Circular), "Circular" }
    });
    _modeOptions.onChange([this]() { guiOnChangeAngleCalculationMode(); });

    // Select Horizontal angle calculation mode as the default
    _modeOptions.setValue(std::to_underlying(AngleCalculationMode::Horizontal));
    addProperty(_modeOptions);

    addProperty(_includeElevationAngle);
}

TelemetryModule::~TelemetryModule() {}

void TelemetryModule::guiOnChangeAngleCalculationMode() {
    _angleCalculationMode = static_cast<AngleCalculationMode>(_modeOptions.value());
}

void TelemetryModule::internalInitialize(const Dictionary& dictionary) {
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _ipAddress = p.ipAddress.value_or(_ipAddress);
    _port = p.port.value_or(_port);

    if (p.angleCalculationMode.has_value()) {
        Parameters::AngleCalculationMode mode =
            Parameters::AngleCalculationMode(*p.angleCalculationMode);
        _angleCalculationMode = codegen::map<AngleCalculationMode>(mode);
    }

    // Fill telemetry list
    {
        auto telemetry = std::make_unique<AngleModeTelemetry>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<CameraTelemetry>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<FocusTelemetry>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<TimeTelemetry>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<NodesTelemetry>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<PlanetsCompareSonification>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<PlanetsOverviewSonification>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    {
        auto telemetry = std::make_unique<PlanetsSonification>(_ipAddress, _port);
        addPropertySubOwner(telemetry.get());
        _telemetries.push_back(std::move(telemetry));
    }

    // Only the master runs the TelemetryModule update thread
    if (global::windowDelegate->isMaster()) {
        _updateThread = std::jthread([this](std::stop_token stopToken) {
            update(std::move(stopToken));
        });

        // Make sure the telemetry thread is synced with the main thread
        global::callback::postSyncPreDraw->emplace_back([this]() {
            // Tell the telemetry thread that a new frame is starting
            {
                const std::scoped_lock lock(mutexLock);
                _hasNewFrame = true;
            }
            syncToMain.notify_one();
        });

        // When the program shuts down, make sure this module turns itself off. If the
        // module is turned on while the scene is being destroyed, then it will crash
        global::callback::deinitialize->emplace_back([this]() {
            _enabled = false;
        });
    }
}

void TelemetryModule::internalDeinitialize() {
    // The thread only exists on the master node
    if (_updateThread.joinable()) {
        _updateThread.request_stop();
        _updateThread.join();
    }
}

std::vector<TelemetryBase*> TelemetryModule::telemetries() const {
    std::vector<TelemetryBase*> res;
    res.reserve(_telemetries.size());
    for (const std::unique_ptr<TelemetryBase>& telemetry : _telemetries) {
        res.push_back(telemetry.get());
    }
    return res;
}

const TelemetryBase* TelemetryModule::telemetry(const std::string_view& id) const {
    for (const std::unique_ptr<TelemetryBase>& telemetry : _telemetries) {
        if (telemetry->identifier() == id) {
            return telemetry.get();
        }
    }
    return nullptr;
}

TelemetryBase* TelemetryModule::telemetry(const std::string_view& id) {
    for (const std::unique_ptr<TelemetryBase>& telemetry : _telemetries) {
        if (telemetry->identifier() == id) {
            return telemetry.get();
        }
    }
    return nullptr;
}

TelemetryModule::AngleCalculationMode TelemetryModule::angleCalculationMode() const {
    return _angleCalculationMode;
}

bool TelemetryModule::includeElevationAngle() const {
    return _includeElevationAngle;
}

void TelemetryModule::update(std::stop_token stopToken) {
    Scene* scene = nullptr;
    Camera* camera = nullptr;
    bool isInitialized = false;

    while (true) {
        // Wait for the main thread to start a new frame
        {
            std::unique_lock lock(mutexLock);
            syncToMain.wait(lock, stopToken, [this]() { return _hasNewFrame; });
            if (stopToken.stop_requested()) {
                return;
            }
            _hasNewFrame = false;
        }

        // No need to update if the module isn't currently enabled
        if (!_enabled) {
            std::this_thread::sleep_for(std::chrono::seconds(1));
            continue;
        }

        // Initialize the scena and camera information if that has not already been done
        if (!isInitialized) {
            // Find the scene
            if (!scene) {
                scene = global::renderEngine->scene();
            }

            // Find the camera in the scene
            if (!camera) {
                camera = scene ? scene->camera() : nullptr;
            }

            // Check status
            isInitialized = scene && !scene->isInitializing() &&
                !scene->root()->children().empty() && camera &&
                glm::length(camera->position()) > std::numeric_limits<double>::epsilon();
        }

        // Process the telemetries
        if (isInitialized) {
            for (const std::unique_ptr<TelemetryBase>& telemetry : _telemetries) {
                if (telemetry) {
                    telemetry->update(camera);
                }
            }
        }
    }
}

std::vector<LuaLibrary> TelemetryModule::luaLibraries() const {
    return {
        NodesTelemetry::luaLibrary(),
        PlanetsSonification::luaLibrary()
    };
}

} // namespace openspace
