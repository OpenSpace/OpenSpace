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

#include <modules/webgui/webguimodule.h>

#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/profiling.h>
#include <openspace/topic/server.h>
#include <openspace/util/json_helper.h>
#include <algorithm>
#include <filesystem>
#include <optional>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "WebGuiModule";

    constexpr BoolPropertyInfo ServerProcessEnabledInfo = {
        .identifier = "ServerProcessEnabled",
        .name = "Enable server process",
        .description = "Enable the node js based process used to serve the Web GUI.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr StringPropertyInfo AddressInfo = {
        .identifier = "Address",
        .name = "Address",
        .description = "The network address to use when connecting to OpenSpace from the "
            "Web GUI.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = "localhost"
        }
    };

    constexpr IntPropertyInfo PortInfo = {
        .identifier = "Port",
        .name = "Port",
        .description = "The network port to use when serving the Web GUI over HTTP.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 4680
        }
    };

    constexpr StringPropertyInfo WebSocketInterfaceInfo = {
        .identifier = "WebSocketInterface",
        .name = "WebSocket interface",
        .description = "The identifier of the websocket interface to use when "
            "communicating.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo ServerProcessEntryPointInfo = {
        .identifier = "ServerProcessEntryPoint",
        .name = "Server process entry point",
        .description = "The Node.js command to invoke.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringListPropertyInfo DirectoriesInfo = {
        .identifier = "Directories",
        .name = "Directories",
        .description = "Directories from which to to serve static content, as a string "
            "list with entries expressed as pairs, where every odd is the endpoint name "
            "and every even is the directory.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo DefaultEndpointInfo = {
        .identifier = "DefaultEndpoint",
        .name = "Default endpoint",
        .description = "The 'default' endpoint. The server will redirect http requests "
            "from / to /<DefaultEndpoint>.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringListPropertyInfo ServedDirectoriesInfo = {
        .identifier = "ServedDirectories",
        .name = "Served directories",
        .description = "Directories that are currently served. This value is set by the "
            "server process, as a verification of the actually served directories. For "
            "example, an onChange callback can be registered to this, to reload browsers "
            "when the server is ready. Manual changes to this property have no effect.",
        .visibility = Visibility::AdvancedUser
    };

    struct [[codegen::Dictionary(WebGuiModule)]] Parameters {
        std::optional<int> port [[codegen::Info(PortInfo),
            codegen::key("HttpPort"), codegen::inrange(1, 65535)]];

        std::string address [[codegen::Info(AddressInfo)]];

        std::optional<std::string> webSocketInterface
            [[codegen::Info(WebSocketInterfaceInfo)]];

        std::optional<std::vector<std::string>> directories
            [[codegen::Info(DirectoriesInfo)]];
    };
} // namespace
#include "webguimodule_codegen.cpp"

namespace openspace {

Documentation WebGuiModule::Documentation() {
    return codegen::doc<Parameters>("module_webgui");
}

WebGuiModule::WebGuiModule()
    : OpenSpaceModule(WebGuiModule::Name)
    , _enabled(ServerProcessEnabledInfo)
    , _entryPoint(ServerProcessEntryPointInfo)
    , _directories(DirectoriesInfo)
    , _servedDirectories(ServedDirectoriesInfo)
    , _defaultEndpoint(DefaultEndpointInfo)
    , _port(PortInfo)
    , _address(AddressInfo)
    , _webSocketInterface(WebSocketInterfaceInfo)
{
    addProperty(_enabled);
    addProperty(_entryPoint);
    addProperty(_directories);
    addProperty(_servedDirectories);
    addProperty(_defaultEndpoint);
    addProperty(_address);
    addProperty(_port);
}

int WebGuiModule::port() const {
    return _port;
}

std::string  WebGuiModule::address() const {
    return _address;
}

WebGuiModule::CallbackHandle WebGuiModule::addEndpointChangeCallback(EndpointCallback cb)
{
    const CallbackHandle handle = _nextCallbackHandle++;
    _endpointChangeCallbacks.emplace_back(handle, std::move(cb));
    return handle;
}

void WebGuiModule::removeEndpointChangeCallback(CallbackHandle handle) {
    const auto it = std::ranges::find_if(
        _endpointChangeCallbacks,
        [handle](const std::pair<CallbackHandle, EndpointCallback>& cb) {
            return cb.first == handle;
        }
    );

    assert_msg(it != _endpointChangeCallbacks.cend(), "Must be valid callback handle");
    _endpointChangeCallbacks.erase(it);
}

void WebGuiModule::internalInitialize(const Dictionary& configuration) {
    const Parameters p = codegen::bake<Parameters>(configuration);

    _port = p.port.value_or(_port);
    _address = p.address;
    _webSocketInterface = p.webSocketInterface.value_or(_webSocketInterface);
    // Endpoint/directory pairs from the configuration file. Assets that add their own
    // endpoints later (e.g. util/webgui.asset) read and append to this property, so
    // entries seeded here survive
    _directories = p.directories.value_or(_directories);

    auto startOrStop = [this]() {
        if (_enabled && !_entryPoint.value().empty()) {
            startProcess();
        }
        else {
            stopProcess();
        }
    };

    auto restartIfEnabled = [this]() {
        stopProcess();
        if (_enabled) {
            startProcess();
        }
    };

    _enabled.onChange(startOrStop);
    _entryPoint.onChange(restartIfEnabled);
    _directories.onChange(restartIfEnabled);
    _defaultEndpoint.onChange(restartIfEnabled);
    _servedDirectories.onChange([this]() {
        std::unordered_map<std::string, std::string> newEndpoints;
        std::vector<std::string> list = _servedDirectories;
        if (!list.empty()) {
            for (size_t i = 0; i < list.size() - 1; i += 2) {
                newEndpoints[list[i]] = newEndpoints[list[i + 1]];
            }
        }
        for (const std::pair<const std::string, std::string>& e : _endpoints) {
            if (newEndpoints.find(e.first) == newEndpoints.end()) {
                // This endpoint existed before but does not exist anymore
                notifyEndpointListeners(e.first, false);
            }
        }
        for (const std::pair<const std::string, std::string>& e : newEndpoints) {
            if (_endpoints.find(e.first) == _endpoints.end() ||
                newEndpoints[e.first] != e.second)
            {
                // This endpoint exists now but did not exist before, or the directory has
                // changed
                notifyEndpointListeners(e.first, true);
            }
        }
        _endpoints = newEndpoints;
    });
    _port.onChange(restartIfEnabled);
    startOrStop();
}

void WebGuiModule::notifyEndpointListeners(const std::string& endpoint, bool exists) {
    using K = CallbackHandle;
    using V = EndpointCallback;
    for (const std::pair<K, V>& it : _endpointChangeCallbacks) {
        it.second(endpoint, exists);
    }
}

void WebGuiModule::startProcess() {
    ZoneScoped;

    _endpoints.clear();

    const ServerInterface* serverInterface =
        global::server->serverInterfaceByIdentifier(_webSocketInterface);
    if (!serverInterface) {
        LERROR("Missing server interface. Server process could not start");
        return;
    }
    const int webSocketPort = serverInterface->port();

#ifdef _MSC_VER
    const std::filesystem::path node = absPath("${MODULE_WEBGUI}/ext/nodejs/node.exe");
#else  // ^^^^ _MSC_VER // !_MSC_VER vvvv
    const std::filesystem::path node = absPath("${MODULE_WEBGUI}/ext/nodejs/node");
#endif // _MSC_VER

    std::string formattedDirectories = "[";

    std::vector<std::string> directories = _directories;
    for (size_t i = 0; i < directories.size(); i++) {
        std::string arg = directories[i];
        if (i % 2 == 1) {
            arg = absPath(arg).string();
        }
        formattedDirectories += "\\\"" + escapedJson(escapedJson(arg)) + "\\\"";
        if (i != directories.size() - 1) {
            formattedDirectories += ",";
        }
    }
    formattedDirectories += "]";

    std::string defaultEndpoint;
    if (!_defaultEndpoint.value().empty()) {
        defaultEndpoint = std::format("--redirect \"{}\"", _defaultEndpoint.value());
    }

    const std::string command = std::format(
        "\"{}\" \"{}\" --directories \"{}\" {} --http-port \"{}\" --ws-address \"{}\" "
        "--ws-port {} --auto-close --local",
        node.string(), absPath(_entryPoint.value()), formattedDirectories,
        defaultEndpoint, _port.value(), _address.value(), webSocketPort
    );

    _process = std::make_unique<Process>(
        command,
        absPath("${BIN}"),
        [](const char* data, size_t n) {
            const std::string_view str = std::string_view(data, n);
            LDEBUG(std::format("Web GUI server output: {}", str));
        },
        [](const char* data, size_t n) {
            const std::string_view str = std::string_view(data, n);
            LERROR(std::format("Web GUI server error: {}", str));
        }
    );
}

void WebGuiModule::stopProcess() {
    for (const std::pair<const std::string, std::string>& e : _endpoints) {
        notifyEndpointListeners(e.first, false);
    }
    _endpoints.clear();

    if (_process) {
        _process->kill();
    }
    _process = nullptr;
}

} // namespace openspace
