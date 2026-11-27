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

#include <openspace/topic/serverinterface.h>

#include <openspace/documentation/documentation.h>
#include <openspace/misc/dictionary.h>
#include <openspace/io/socket/tcpsocketserver.h>
#include <openspace/io/socket/websocketserver.h>
#include <type_traits>

namespace {
    using namespace openspace;

    constexpr BoolPropertyInfo EnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "This setting determines whether this server interface is enabled "
            "or not.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr OptionPropertyInfo TypeInfo = {
        .identifier = "Type",
        .name = "Type",
        .description = "Whether the interface is using a Socket or a WebSocket.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr IntPropertyInfo PortInfo = {
        .identifier = "Port",
        .name = "Port",
        .description = "The network port to use for this server interface.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0
        }
    };

    constexpr OptionPropertyInfo DefaultAccessInfo = {
        .identifier = "DefaultAccess",
        .name = "Default access",
        .description = "Sets the default access policy.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringListPropertyInfo AllowAddressesInfo = {
        .identifier = "AllowAddresses",
        .name = "Allow addresses",
        .description = "IP addresses or domains that should always be allowed access to "
            "this interface.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringListPropertyInfo RequirePasswordAddressesInfo = {
        .identifier = "RequirePasswordAddresses",
        .name = "Require password addresses",
        .description = "IP addresses or domains that should be allowed access if they "
            "provide a password.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringListPropertyInfo DenyAddressesInfo = {
        .identifier = "DenyAddresses",
        .name = "Deny addresses",
        .description = "IP addresses or domains that should never be allowed access to "
            "this interface.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo PasswordInfo = {
        .identifier = "Password",
        .name = "Password",
        .description = "Password for connecting to this interface.",
        .visibility = Visibility::AdvancedUser
    };

    struct [[codegen::Dictionary(ServerInterface)]] Parameters {
        enum class [[codegen::stringify()]] Access {
            Allow,
            Deny,
            RequirePassword
        };

        std::optional<Access> defaultAccess [[codegen::Info(DefaultAccessInfo)]];

        // The identifier for this interface.
        std::string identifier;

        std::optional<std::vector<std::string>> allowAddresses
            [[codegen::Info(AllowAddressesInfo)]];

        std::optional<std::vector<std::string>> denyAddresses
            [[codegen::Info(DenyAddressesInfo)]];

        std::optional<std::vector<std::string>> requirePasswordAddresses
            [[codegen::Info(RequirePasswordAddressesInfo)]];

        enum class [[codegen::stringify()]] Type {
            TcpSocket,
            WebSocket
        };
        Type type [[codegen::Info(TypeInfo)]];

        std::optional<std::string> password [[codegen::Info(PasswordInfo)]];

        int port [[codegen::Info(PortInfo)]];

        bool enabled [[codegen::Info(EnabledInfo)]];
    };
} // namespace
#include "serverinterface_codegen.cpp"

namespace openspace {

Documentation ServerInterface::Documentation() {
    return codegen::doc<Parameters>("core_serverinterface");
}

std::unique_ptr<ServerInterface> ServerInterface::createFromDictionary(
                                                             const Dictionary& dictionary)
{
    // The dictionary is verified against the documentation in the constructor
    return std::make_unique<ServerInterface>(dictionary);
}

ServerInterface::ServerInterface(const Dictionary& dictionary)
    : PropertyOwner({ "", "", "" })
    , _socketType(TypeInfo)
    , _port(PortInfo)
    , _enabled(EnabledInfo)
    , _allowAddresses(AllowAddressesInfo)
    , _requirePasswordAddresses(RequirePasswordAddressesInfo)
    , _denyAddresses(DenyAddressesInfo)
    , _defaultAccess(DefaultAccessInfo)
    , _password(PasswordInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _socketType.addOption(std::to_underlying(InterfaceType::TcpSocket), "TcpSocket");
    _socketType.addOption(std::to_underlying(InterfaceType::WebSocket), "WebSocket");

    _defaultAccess.addOption(std::to_underlying(Access::Deny), "Deny");
    _defaultAccess.addOption(
        std::to_underlying(Access::RequirePassword),
        "RequirePassword"
    );
    _defaultAccess.addOption(std::to_underlying(Access::Allow), "Allow");

    if (p.defaultAccess.has_value()) {
        switch (*p.defaultAccess) {
            case Parameters::Access::Allow:
                _defaultAccess.setValue(std::to_underlying(Access::Allow));
                break;
            case Parameters::Access::Deny:
                _defaultAccess.setValue(std::to_underlying(Access::Deny));
                break;
            case Parameters::Access::RequirePassword:
                _defaultAccess.setValue(std::to_underlying(Access::RequirePassword));
                break;
        }
    }

    _allowAddresses = p.allowAddresses.value_or(_allowAddresses);
    _denyAddresses = p.denyAddresses.value_or(_denyAddresses);
    _requirePasswordAddresses =
        p.requirePasswordAddresses.value_or(_requirePasswordAddresses);

    setIdentifier(p.identifier);
    setGuiName(p.identifier);
    setDescription("Settings for server interface " + p.identifier);

    switch (p.type) {
        case Parameters::Type::TcpSocket:
            _socketType = std::to_underlying(InterfaceType::TcpSocket);
            break;
        case Parameters::Type::WebSocket:
            _socketType = std::to_underlying(InterfaceType::WebSocket);
            break;
    }

    _password = p.password.value_or(_password);
    _port = p.port;
    _enabled = p.enabled;

    auto reinitialize = [this]() {
        deinitialize();
        initialize();
    };

    _socketType.onChange(reinitialize);
    addProperty(_socketType);
    _port.onChange(reinitialize);
    addProperty(_port);
    _enabled.onChange(reinitialize);
    addProperty(_enabled);
    _defaultAccess.onChange(reinitialize);
    addProperty(_defaultAccess);
    _allowAddresses.onChange(reinitialize);
    addProperty(_allowAddresses);
    _requirePasswordAddresses.onChange(reinitialize);
    addProperty(_requirePasswordAddresses);
    _denyAddresses.onChange(reinitialize);
    addProperty(_denyAddresses);
    addProperty(_password);
}

void ServerInterface::initialize() {
    if (!_enabled) {
        return;
    }

    switch (static_cast<InterfaceType>(_socketType.value())) {
        case InterfaceType::TcpSocket:
            _socketServer = std::make_unique<io::TcpSocketServer>();
            break;
        case InterfaceType::WebSocket:
            _socketServer = std::make_unique<io::WebSocketServer>();
            break;
    }
    _socketServer->listen(_port);
}

void ServerInterface::deinitialize() {
    if (!_socketServer) {
        return;
    }

    _socketServer->close();
    _socketServer = nullptr;
}

bool ServerInterface::isEnabled() const {
    return _enabled.value();
}

bool ServerInterface::isActive() const {
    return _socketServer && _socketServer->isListening();
}

int ServerInterface::port() const {
    return _port;
}

std::string ServerInterface::password() const {
    return _password;
}

bool ServerInterface::clientHasAccessWithoutPassword(
                                                   const std::string& clientAddress) const
{
    for (const std::string& address : _allowAddresses.value()) {
        if (clientAddress == address) {
            return true;
        }
    }
    const Access access = static_cast<Access>(_defaultAccess.value());
    if (access == Access::Allow) {
        for (const std::string& address : _denyAddresses.value()) {
            if (clientAddress == address) {
                return false;
            }
        }
        // Addresses that are explicitly listed as requiring a password have to provide
        // it even if all other addresses are allowed by default
        for (const std::string& address : _requirePasswordAddresses.value()) {
            if (clientAddress == address) {
                return false;
            }
        }
        return true;
    }
    return false;
}

bool ServerInterface::clientIsBlocked(const std::string& clientAddress) const {
    for (const std::string& address : _denyAddresses.value()) {
        if (clientAddress == address) {
            return true;
        }
    }
    const Access access = static_cast<Access>(_defaultAccess.value());
    if (access == Access::Deny) {
        for (const std::string& address : _allowAddresses.value()) {
            if (clientAddress == address) {
                return false;
            }
        }
        for (const std::string& address : _requirePasswordAddresses.value()) {
            if (clientAddress == address) {
                return false;
            }
        }
        return true;
    }
    return false;
}

io::SocketServer* ServerInterface::server() {
    return _socketServer.get();
}

} // namespace openspace
