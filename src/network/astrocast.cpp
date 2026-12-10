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

#include <openspace/network/astrocast.h>

#include <openspace/camera/camera.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/events/event.h>
#include <openspace/events/eventengine.h>
#include <openspace/format.h>
#include <openspace/io/socket/tcpsocket.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/profiling.h>
#include <openspace/navigation/keyframenavigator.h>
#include <openspace/navigation/navigationhandler.h>
#include <openspace/navigation/orbitalnavigator/orbitalnavigator.h>
#include <openspace/network/messagestructures.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/scripting/lualibrary.h>
#include <openspace/scripting/scriptengine.h>
#include <openspace/util/time.h>
#include <openspace/util/timeline.h>
#include <charconv>
#include <cmath>
#include <cstdint>
#include <limits>
#include <string_view>
#include <utility>

#include "astrocast_lua.inl"

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "Astrocast";
    constexpr size_t MaxLatencyDiffs = 64;

    // Gonna do some UTF-like magic once we reach 255 to introduce a second byte or so
    static constexpr uint8_t ProtocolVersion = 7;

    BooleanType(ShouldLogError);

    class ConnectionLostError final : public RuntimeError {
    public:
        explicit ConnectionLostError(ShouldLogError shouldLogError_ = ShouldLogError::Yes)
            : RuntimeError("Astrocast connection lost", "Astrocast")
            , shouldLogError(shouldLogError_)
        {}

        bool shouldLogError;
    };

    Astrocast::DataMessage createCameraKeyframe() {
        NavigationHandler& navHandler = *global::navigationHandler;
        const SceneGraphNode* focusNode = navHandler.orbitalNavigator().anchorNode();

        // Create a keyframe with current position and orientation of camera
        datamessagestructures::CameraKeyframe kf;
        kf._position = navHandler.orbitalNavigator().anchorNodeToCameraVector();

        kf._followNodeRotation = navHandler.orbitalNavigator().followingAnchorRotation();
        if (kf._followNodeRotation) {
            kf._position = glm::inverse(focusNode->worldRotationMatrix()) * kf._position;
            kf._rotation = navHandler.orbitalNavigator().anchorNodeToCameraRotation();
        }
        else {
            kf._rotation = navHandler.camera()->rotationQuaternion();
        }

        kf._focusNode = focusNode->identifier();
        kf._scale = navHandler.camera()->scaling();
        kf._timestamp = global::windowDelegate->applicationTime();

        std::vector<char> buffer;
        kf.serialize(buffer);

        const double timestamp = global::windowDelegate->applicationTime();
        return Astrocast::DataMessage(
            datamessagestructures::Type::CameraData,
            timestamp,
            buffer
        );
    }

    Astrocast::DataMessage createTimeKeyframe(bool timeJumped) {
        // Create a keyframe with current position and orientation of camera
        const Timeline<TimeManager::TimeKeyframeData>& timeline =
            global::timeManager->timeline();
        std::deque<Keyframe<TimeManager::TimeKeyframeData>> keyframes =
            timeline.keyframes();

        datamessagestructures::TimeTimeline timelineMessage;
        timelineMessage._clear = true;
        timelineMessage._keyframes.reserve(timeline.nKeyframes());

        // Case 1: Copy all keyframes from the native timeline
        for (size_t i = 0; i < timeline.nKeyframes(); i++) {
            const Keyframe<TimeManager::TimeKeyframeData>& kf = keyframes.at(i);

            datamessagestructures::TimeKeyframe kfMessage;
            kfMessage._time = kf.data.time.j2000Seconds();
            kfMessage._dt = kf.data.delta;
            kfMessage._paused = kf.data.pause;
            kfMessage._requiresTimeJump = kf.data.jump;
            kfMessage._timestamp = kf.timestamp;
            timelineMessage._keyframes.push_back(kfMessage);
        }

        // Case 2: Send one keyframe to represent the current time. If time jumped this
        // frame, this is represented in the keyframe
        if (timeline.nKeyframes() == 0) {
            datamessagestructures::TimeKeyframe kfMessage;
            kfMessage._time = global::timeManager->time().j2000Seconds();
            kfMessage._dt = global::timeManager->targetDeltaTime();
            kfMessage._paused = global::timeManager->isPaused();
            kfMessage._timestamp = global::windowDelegate->applicationTime();
            kfMessage._requiresTimeJump = timeJumped;
            timelineMessage._keyframes.push_back(kfMessage);
        }

        std::vector<char> buffer;
        timelineMessage.serialize(buffer);

        const double timestamp = global::windowDelegate->applicationTime();
        return Astrocast::DataMessage(
            datamessagestructures::Type::TimelineData,
            timestamp,
            buffer
        );
    }

    bool sendMessage(const Astrocast::Message& message, io::TcpSocket& socket) {
        const uint8_t messageTypeOut = static_cast<uint8_t>(message.type);
        const uint32_t messageSizeOut = static_cast<uint32_t>(message.content.size());
        std::vector<char> payload;
        payload.reserve(2 + 2 * sizeof(uint8_t) + sizeof(uint32_t) + messageSizeOut);

        // Insert header into buffer
        payload.push_back('O');
        payload.push_back('S');

        payload.insert(
            payload.end(),
            reinterpret_cast<const char*>(&ProtocolVersion),
            reinterpret_cast<const char*>(&ProtocolVersion) + sizeof(uint8_t)
        );

        payload.insert(
            payload.end(),
            reinterpret_cast<const char*>(&messageTypeOut),
            reinterpret_cast<const char*>(&messageTypeOut) + sizeof(uint8_t)
        );

        payload.insert(
            payload.end(),
            reinterpret_cast<const char*>(&messageSizeOut),
            reinterpret_cast<const char*>(&messageSizeOut) + sizeof(uint32_t)
        );

        payload.insert(payload.end(), message.content.begin(), message.content.end());

        const bool res = socket.put<char>(payload.data(), payload.size());
        return res;
    }

    void sendDataMessage(const Astrocast::DataMessage& dataMessage, io::TcpSocket& socket)
    {
        const uint8_t dataMessageTypeOut = static_cast<uint8_t>(dataMessage.type);
        const double dataMessageTimestamp = dataMessage.timestamp;

        std::vector<char> messageContent;
        messageContent.insert(
            messageContent.end(),
            reinterpret_cast<const char*>(&dataMessageTypeOut),
            reinterpret_cast<const char*>(&dataMessageTypeOut) + sizeof(uint8_t)
        );

        messageContent.insert(
            messageContent.end(),
            reinterpret_cast<const char*>(&dataMessageTimestamp),
            reinterpret_cast<const char*>(&dataMessageTimestamp) + sizeof(double)
        );

        messageContent.insert(
            messageContent.end(),
            dataMessage.content.begin(),
            dataMessage.content.end()
        );

        sendMessage(
            Astrocast::Message(Astrocast::MessageType::Data, messageContent), socket
        );
    }

    constexpr StringPropertyInfo PasswordInfo = {
        .identifier = "Password",
        .name = "Password",
        .description = "The general password that allows this OpenSpace instance access "
            "to the Wormhole server.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo HostPasswordInfo = {
        .identifier = "HostPassword",
        .name = "Host password",
        .description = "The password that is required to take control of the joint "
            "session and thus send all commands to connected clients.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo PortInfo = {
        .identifier = "Port",
        .name = "Port",
        .description = "The port on which the Wormhole server is listening to "
            "connections from OpenSpace.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo AddressInfo = {
        .identifier = "Address",
        .name = "Address",
        .description = "The address of the Wormhole server either as a DNS name or an IP "
            "address.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo NameInfo = {
        .identifier = "Name",
        .name = "Connection name",
        .description = "The name of this OpenSpace instance that will be potentially "
            "broadcast to other connected instances.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo ServerNameInfo = {
        .identifier = "ServerName",
        .name = "Server name",
        .description = "The name of the server instance to join.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr FloatPropertyInfo BufferTimeInfo = {
        .identifier = "BufferTime",
        .name = "Buffer time",
        .description = "This is the number of seconds that received keyframes are "
            "buffered before they get applied to the rendering. A higher value leads to "
            "smoother rendering, particularly when the internet connection is unstable, "
            "but also leads to higher delay.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.2f,
            .minMax = { 0.01f, 5.0f }
        }
    };

    constexpr FloatPropertyInfo TimeKeyFrameInfo = {
        .identifier = "TimeKeyframeInterval",
        .name = "Time keyframe interval",
        .description = "Determines how often the information about the simulation time "
            "is sent (in seconds). Lower values mean more accurate representation of the "
            "time, but also require higher internet bandwidth.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.1f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr FloatPropertyInfo CameraKeyFrameInfo = {
        .identifier = "CameraKeyframeInterval",
        .name = "Camera keyframe interval",
        .description = "Determines how often the information about the camera position "
            "and orientation is sent (in seconds). Lower values mean more accurate "
            "representation of the time, but also more internet traffic.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.1f,
            .minMax = { 0.f, 1.f }
        }
    };
} // namespace

namespace openspace {

Astrocast::Astrocast()
    : PropertyOwner({ "Astrocast", "Astrocast" })
    , _password(PasswordInfo)
    , _hostPassword(HostPasswordInfo)
    , _serverName(ServerNameInfo)
    , _port(PortInfo)
    , _address(AddressInfo)
    , _name(NameInfo)
    , _bufferTime(BufferTimeInfo)
    , _timeKeyframeInterval(TimeKeyFrameInfo)
    , _cameraKeyframeInterval(CameraKeyFrameInfo)
    , _connectionEvent(std::make_shared<SynchronousEvent<>>())
{
    addProperty(_name);
    addProperty(_serverName);
    addProperty(_port);
    addProperty(_address);
    addProperty(_bufferTime);

    addProperty(_password);
    addProperty(_hostPassword);

    addProperty(_timeKeyframeInterval);
    addProperty(_cameraKeyframeInterval);
}

Astrocast::~Astrocast() {
    disconnect();
    if (_timeJumpCallback != -1) {
        global::timeManager->removeTimeJumpCallback(_timeJumpCallback);
    }
}

void Astrocast::connect() {
    disconnect();

    setStatus(Status::Connecting);

    const std::string p = _port.value();
    int port = 0;
    const auto [ptr, ec] = std::from_chars(p.data(), p.data() + p.size(), port);
    if (ec != std::errc() || ptr != p.data() + p.size() || port <= 0 || port > 65535) {
        LERROR(std::format("Invalid port '{}'", p));
        setStatus(Status::Disconnected);
        return;
    }
    _socket = std::make_unique<io::TcpSocket>(_address, port);

    _socket->connect();

    sendAuthentication();

    _receiveThread = std::make_unique<std::jthread>([this]() { handleCommunication(); });
}

void Astrocast::disconnect() {
    _shouldDisconnect = true;
    if (_socket) {
        _socket->disconnect();
    }
    if (_receiveThread && _receiveThread->joinable()) {
        _receiveThread->join();
        _receiveThread = nullptr;
    }
    _shouldDisconnect = false;
    setStatus(Status::Disconnected);
}

void Astrocast::sendAuthentication() {
    std::string password = _password;
    if (password.size() > std::numeric_limits<uint16_t>::max()) {
        password.resize(std::numeric_limits<uint16_t>::max());
    }
    const uint16_t passwordSize = static_cast<uint16_t>(password.size());

    std::string hostPassword = _hostPassword;
    if (hostPassword.size() > std::numeric_limits<uint16_t>::max()) {
        hostPassword.resize(std::numeric_limits<uint16_t>::max());
    }
    const uint16_t hostPasswordSize = static_cast<uint16_t>(hostPassword.size());

    std::string serverName = _serverName;
    if (serverName.size() > std::numeric_limits<uint8_t>::max()) {
        serverName.resize(std::numeric_limits<uint8_t>::max());
    }
    const uint8_t serverNameSize = static_cast<uint8_t>(serverName.size());

    std::string name = _name;
    if (name.size() > std::numeric_limits<uint8_t>::max()) {
        name.resize(std::numeric_limits<uint8_t>::max());
    }
    const uint8_t nameLength = static_cast<uint8_t>(name.length());


    // Total size of the buffer
    const size_t size =
        sizeof(uint16_t) + // password length
        passwordSize     + // password
        sizeof(uint16_t) + // host password length
        hostPasswordSize + // host password
        sizeof(uint8_t)  + // server name length
        serverNameSize   + // server name
        sizeof(uint8_t)  + // name length
        nameLength;        // name

    // Create and reserve buffer
    std::vector<char> buffer;
    buffer.reserve(size);

    // Write the password to buffer
    buffer.insert(
        buffer.end(),
        reinterpret_cast<const char*>(&passwordSize),
        reinterpret_cast<const char*>(&passwordSize) + sizeof(uint16_t)
    );
    buffer.insert(buffer.end(), password.begin(), password.end());

    // Write the host password to buffer
    buffer.insert(
        buffer.end(),
        reinterpret_cast<const char*>(&hostPasswordSize),
        reinterpret_cast<const char*>(&hostPasswordSize) + sizeof(uint16_t)
    );
    buffer.insert(buffer.end(), hostPassword.begin(), hostPassword.end());

    // Write the server name to the buffer
    buffer.insert(
        buffer.end(),
        reinterpret_cast<const char*>(&serverNameSize),
        reinterpret_cast<const char*>(&serverNameSize) + sizeof(uint8_t)
    );
    buffer.insert(buffer.end(), serverName.begin(), serverName.end());

    // Write the length of the nodes name to buffer
    buffer.insert(
        buffer.end(),
        reinterpret_cast<const char*>(&nameLength),
        reinterpret_cast<const char*>(&nameLength) + sizeof(uint8_t)
    );

    // Write this node's name to buffer
    buffer.insert(buffer.end(), name.begin(), name.end());

    // Send message
    sendMessage(Message(MessageType::Authentication, buffer), *_socket);
}

double Astrocast::convertTimestamp(double messageTimestamp) {
    const std::scoped_lock lock(_latencyMutex);

    return messageTimestamp + _initialTimeDiff + _bufferTime;
}

double Astrocast::latencyStandardDeviation() const {
    double accumulatedLatencyDiffSquared = 0;
    double accumulatedLatencyDiff = 0;
    for (const double diff : _latencyDiffs) {
        accumulatedLatencyDiff += diff;
        accumulatedLatencyDiffSquared += diff*diff;
    }
    const double expectedLatencyDiffSquared =
        accumulatedLatencyDiffSquared / _latencyDiffs.size();

    const double expectedLatencyDiff = accumulatedLatencyDiff / _latencyDiffs.size();

    // V(X) = E(x^2) - E(x)^2
    const double latencyVariance = expectedLatencyDiffSquared -
        expectedLatencyDiff * expectedLatencyDiff;

    return std::sqrt(latencyVariance);
}

void Astrocast::dataMessageReceived(const std::vector<char>& message) {
    size_t offset = 0;

    // The type of data message received
    const uint8_t type = *(reinterpret_cast<const uint8_t*>(message.data() + offset));
    offset += sizeof(uint8_t);

    const double timestamp = *(reinterpret_cast<const double*>(message.data() + offset));
    offset += sizeof(double);

    {
        // Analyze time difference
        const std::scoped_lock lock(_latencyMutex);

        const double timeDiff = global::windowDelegate->applicationTime() - timestamp;
        if (_latencyDiffs.empty()) {
            _initialTimeDiff = timeDiff;
        }
        const double latencyDiff = timeDiff - _initialTimeDiff;
        if (_latencyDiffs.size() >= MaxLatencyDiffs) {
            _latencyDiffs.pop_front();
        }
        _latencyDiffs.push_back(latencyDiff);
    }

    const std::vector<char> buffer(message.begin() + offset, message.end());
    switch (static_cast<datamessagestructures::Type>(type)) {
        case datamessagestructures::Type::CameraData: {
            const datamessagestructures::CameraKeyframe kf(buffer);
            const double convertedTimestamp = convertTimestamp(kf._timestamp);

            global::navigationHandler->keyframeNavigator().removeKeyframesAfter(
                convertedTimestamp
            );

            KeyframeNavigator::CameraPose pose = {
                .position = kf._position,
                .rotation = kf._rotation,
                .focusNode = kf._focusNode,
                .scale = kf._scale,
                .followFocusNodeRotation = kf._followNodeRotation
            };
            global::navigationHandler->keyframeNavigator().addKeyframe(
                convertedTimestamp,
                std::move(pose)
            );
            break;
        }
        case datamessagestructures::Type::TimelineData: {
            const double now = global::windowDelegate->applicationTime();
            const datamessagestructures::TimeTimeline timelineMessage(buffer);

            if (timelineMessage._clear) {
                global::timeManager->removeKeyframesAfter(
                    convertTimestamp(timestamp),
                    true
                );
            }

            const std::vector<datamessagestructures::TimeKeyframe>& keyframesMessage =
                timelineMessage._keyframes;

            // If there are new keyframes incoming, make sure to erase all keyframes that
            // already exist after the first new keyframe
            if (!keyframesMessage.empty()) {
                const double convertedTimestamp =
                    convertTimestamp(keyframesMessage[0]._timestamp);

                global::timeManager->removeKeyframesAfter(convertedTimestamp, true);
            }

            for (const datamessagestructures::TimeKeyframe& kfMessage : keyframesMessage)
            {
                TimeManager::TimeKeyframeData timeKeyframeData;
                timeKeyframeData.delta = kfMessage._dt;
                timeKeyframeData.pause = kfMessage._paused;
                timeKeyframeData.time = Time(kfMessage._time);
                timeKeyframeData.jump = kfMessage._requiresTimeJump;

                const double kfTimestamp = convertTimestamp(kfMessage._timestamp);

                // We only need at least one keyframe before the current timestamp, so we
                // can remove any other previous ones
                if (kfTimestamp < now) {
                    global::timeManager->removeKeyframesBefore(kfTimestamp, true);
                }
                global::timeManager->addKeyframe(
                    kfTimestamp,
                    timeKeyframeData
                );
            }
            break;
        }
        case datamessagestructures::Type::ScriptData: {
            datamessagestructures::ScriptMessage sm;
            sm.deserialize(buffer);

            // No send because this has already been received by a peer, don't send it
            // back again
            global::scriptEngine->queueScript({
                .code = sm._script,
                .synchronized = ScriptEngine::Script::ShouldBeSynchronized::Yes,
                .sendToRemote = ScriptEngine::Script::ShouldSendToRemote::No
            });
            break;
        }
        default:
            LERROR(std::format(
                "Unidentified message with identifier '{}' received in astrocast "
                "connection", type
            ));
            break;
    }
}

void Astrocast::connectionStatusMessageReceived(const std::vector<char>& message) {
    if (message.size() < 2 * sizeof(uint8_t)) {
        LERROR("Malformed connection status message");
        return;
    }
    size_t pointer = 0;
    const uint8_t statusIn = *(reinterpret_cast<const uint8_t*>(&message[pointer]));
    const Status status = static_cast<Status>(statusIn);
    pointer += sizeof(uint8_t);

    const uint8_t hostNameSize = *(reinterpret_cast<const uint8_t*>(&message[pointer]));
    pointer += sizeof(uint8_t);

    if (hostNameSize > message.size() - pointer) {
        LERROR("Malformed connection status message");
        return;
    }

    std::string hostName;
    if (hostNameSize > 0) {
        hostName = std::string(&message[pointer], hostNameSize);
    }

    if (status > Status::Host) {
        LERROR("Invalid status");
        return;
    }

    {
        const std::scoped_lock lk(_latencyMutex);
        _latencyDiffs.clear();
    }
    setHostName(hostName);

    if (status == _status) {
        // Status remains unchanged
        return;
    }

    setStatus(status);

    global::navigationHandler->keyframeNavigator().clearKeyframes();
    global::timeManager->clearKeyframes();
}

void Astrocast::nConnectionsMessageReceived(const std::vector<char>& message) {
    if (message.size() < sizeof(uint32_t)) {
        LERROR("Malformed host info message");
        return;
    }
    const uint32_t nConnections = *(reinterpret_cast<const uint32_t*>(message.data()));
    setNConnections(nConnections);
}

void Astrocast::handleCommunication() {
    while (!_shouldDisconnect && isConnectedOrConnecting()) {
        try {
            Message message = receiveMessage();
            const std::scoped_lock lock(_receiveBufferMutex);
            _receiveBuffer.push_back(std::move(message));
        }
        catch (const ConnectionLostError& e) {
            if (e.shouldLogError) {
                LERROR("Astrocast connection lost");
            }
        }
    }
    setStatus(Status::Disconnected);
}

void Astrocast::setPort(std::string port) {
    _port = std::move(port);
}

void Astrocast::setAddress(std::string address) {
    _address = std::move(address);
}

void Astrocast::setServerName(std::string name) {
    _serverName = std::move(name);
}

void Astrocast::setName(std::string name) {
    _name = std::move(name);
}

void Astrocast::requestHostship(std::optional<std::string> hostPassword) {
    std::vector<char> buffer;
    std::string hostPw = hostPassword.value_or(_hostPassword);
    uint16_t hostPwSize = static_cast<uint16_t>(hostPw.size());
    buffer.insert(
        buffer.end(),
        reinterpret_cast<const char*>(&hostPwSize),
        reinterpret_cast<const char*>(&hostPwSize) + sizeof(uint16_t)
    );
    buffer.insert(buffer.end(), hostPw.begin(), hostPw.end());

    sendMessage(Message(MessageType::HostshipRequest, buffer), *_socket);
}

void Astrocast::resignHostship() {
    sendMessage(Message(MessageType::HostshipResignation, std::vector<char>()), *_socket);
}

void Astrocast::setPassword(std::string password) {
    _password = std::move(password);
}

void Astrocast::setHostPassword(std::string hostPassword) {
    _hostPassword = std::move(hostPassword);
}

void Astrocast::sendScript(std::string script) {
    if (!isHost()) {
        return;
    }

    // @TODO (anden88 2026-08-11): This is a temporary solution to avoid sending scripts
    // that are related to astrocast. Probably what we want is to have the JavaScript
    // API functions take additional parameters that sets the sync flags
    if (script.find(".astrocast.") != std::string::npos) {
        // Do not send scripts that are related to astrocast since the host could for
        // example disconnect any client that sends such a script
        return;
    }

    datamessagestructures::ScriptMessage sm = {
        ._script = std::move(script)
    };

    std::vector<char> buffer;
    sm.serialize(buffer);

    const DataMessage message = DataMessage(
        datamessagestructures::Type::ScriptData,
        global::windowDelegate->applicationTime(),
        buffer
    );
    sendDataMessage(message, *_socket);
}

void Astrocast::resetTimeOffset() {
    global::navigationHandler->keyframeNavigator().clearKeyframes();
    global::timeManager->clearKeyframes();
    const std::scoped_lock lock(_latencyMutex);
    _latencyDiffs.clear();
}

void Astrocast::preSynchronization() {
    ZoneScoped;

    const std::scoped_lock lock(_receiveBufferMutex);
    while (!_receiveBuffer.empty()) {
        const Message& message = _receiveBuffer.front();

        switch (message.type) {
            case MessageType::Data:
                dataMessageReceived(message.content);
                break;
            case MessageType::ConnectionStatus:
                connectionStatusMessageReceived(message.content);
                break;
            case MessageType::NConnections:
                nConnectionsMessageReceived(message.content);
                break;
            default:
                // Unknown message type
                break;
        }

        _receiveBuffer.pop_front();
    }

    if (isHost()) {
        const double now = global::windowDelegate->applicationTime();

        if (_lastCameraKeyframeTimestamp + _cameraKeyframeInterval < now) {
            DataMessage message = createCameraKeyframe();
            sendDataMessage(message, *_socket);

            _lastCameraKeyframeTimestamp = now;
        }
        if (_timeTimelineChanged ||
            _lastTimeKeyframeTimestamp + _timeKeyframeInterval < now)
        {
            DataMessage message = createTimeKeyframe(_timeJumped);
            sendDataMessage(message, *_socket);

            _lastTimeKeyframeTimestamp = now;
            _timeJumped = false;
            _timeTimelineChanged = false;
        }
    }
    if (_shouldDisconnect) {
        disconnect();
    }
}

void Astrocast::setStatus(Status status) {
    if (_status != status) {
        const Status prevStatus = _status;
        _status = status;
        _timeJumped = true;
        _connectionEvent->publish("statusChanged");


        EventEngine* ee = global::eventEngine;
        const bool isConnected =
            status == Status::ClientWithoutHost || status == Status::ClientWithHost ||
            status == Status::Host;
        const bool wasConnected =
            prevStatus == Status::ClientWithoutHost ||
            prevStatus == Status::ClientWithHost || prevStatus == Status::Host;
        const bool isDisconnected = status == Status::Disconnected;
        const bool wasDisconnected =
            prevStatus == Status::Disconnected;
        const bool isHost = status == Status::Host;
        const bool wasHost = prevStatus == Status::Host;
        const bool isClient =
            status == Status::ClientWithoutHost || status == Status::ClientWithHost;
        const bool wasClient =
            prevStatus == Status::ClientWithoutHost ||
            prevStatus == Status::ClientWithHost;


        if (isDisconnected && wasConnected) {
            ee->publishEvent<EventAstrocastConnection>(
                EventAstrocastConnection::State::Lost
            );
        }
        if (isConnected && wasDisconnected) {
            ee->publishEvent<EventAstrocastConnection>(
                EventAstrocastConnection::State::Established
            );
        }
        if (isHost && (wasClient || wasDisconnected)) {
            ee->publishEvent<EventAstrocastConnection>(
                EventAstrocastConnection::State::HostshipGained
            );
        }
        if ((isClient || isDisconnected) && wasHost) {
            ee->publishEvent<EventAstrocastConnection>(
                EventAstrocastConnection::State::HostshipLost
            );
        }
    }
    if (isHost()) {
        global::timeManager->addTimeJumpCallback([this]() { _timeJumped = true; });
        global::timeManager->addTimelineChangeCallback([this]() {
            _timeTimelineChanged = true;
        });
    }
    else {
        if (_timeJumpCallback != -1) {
            global::timeManager->removeTimeJumpCallback(_timeJumpCallback);
        }
        if (_timeTimelineChangeCallback != -1) {
            global::timeManager->removeTimelineChangeCallback(
                _timeTimelineChangeCallback
            );
        }
    }
}

Astrocast::Status Astrocast::status() {
    return _status;
}

void Astrocast::setNConnections(size_t nConnections) {
    if (_nConnections != nConnections) {
        _nConnections = nConnections;
        _connectionEvent->publish("nConnectionsChanged");
    }
}

int Astrocast::nConnections() {
    return static_cast<int>(_nConnections);
}

bool Astrocast::isHost() {
    return _status == Status::Host;
}

void Astrocast::setHostName(const std::string& hostName) {
    if (_hostName != hostName) {
        _hostName = hostName;
        _connectionEvent->publish("hostNameChanged");
    }
}

const std::string& Astrocast::hostName() {
    return _hostName;
}

SynchronousEvent<>& Astrocast::connectionEvent() {
    return *_connectionEvent;
}

bool Astrocast::isConnectedOrConnecting() const {
    return _socket != nullptr && (_socket->isConnected() || _socket->isConnecting());
}

Astrocast::Message Astrocast::receiveMessage() {
    // (anden88 2026-08-12): Must match the header protocol in the Wormhole server
    // https://github.com/OpenSpace/Wormhole/blob/6de7100157755111d938a6cbfacfe3be9cefbe85
    // /src/wormhole.ts#L220-L224
    constexpr size_t HeaderSize =
        2 * sizeof(char) + // OS
        sizeof(uint8_t) +  // Protocol version
        sizeof(uint8_t) +  // Message type
        sizeof(uint32_t);  // message size

    std::vector<char> headerBuffer(HeaderSize);
    std::vector<char> messageBuffer;

    // Receive the header data
    if (!_socket->get(headerBuffer.data(), HeaderSize)) {
        // The `get` call is blocking until something happens, so we might end up here if
        // the socket properly closed or if the loading legitimately failed
        if (_shouldDisconnect) {
            throw ConnectionLostError(ShouldLogError::No);
        }
        else {
            LERROR("Failed to read header from socket. Disconnecting");
            throw ConnectionLostError();
        }
    }

    // Make sure that header matches this version of OpenSpace
    if (headerBuffer[0] != 'O' || headerBuffer[1] != 'S') {
        LERROR("Expected to read message header 'OS' from socket");
        throw ConnectionLostError();
    }

    size_t offset = 2;
    const uint8_t protocolVersionIn =
        *reinterpret_cast<uint8_t*>(headerBuffer.data() + offset);
    offset += sizeof(uint8_t);

    if (protocolVersionIn != ProtocolVersion) {
        LERROR(std::format(
            "Protocol versions do not match. Remote version: {}, Local version: {}",
            protocolVersionIn, ProtocolVersion
        ));
        throw ConnectionLostError();
    }

    const uint8_t messageTypeIn =
        *reinterpret_cast<uint8_t*>(headerBuffer.data() + offset);
    offset += sizeof(uint8_t);

    const uint32_t messageSizeIn =
        *reinterpret_cast<uint32_t*>(headerBuffer.data() + offset);

    const size_t messageSize = messageSizeIn;

    // Receive the payload
    messageBuffer.resize(messageSize);
    if (!_socket->get(messageBuffer.data(), messageSize)) {
        LERROR("Failed to read message from socket. Disconnecting");
        throw ConnectionLostError();
    }

    // And delegate decoding depending on type
    return Message(static_cast<MessageType>(messageTypeIn), messageBuffer);
}

LuaLibrary Astrocast::luaLibrary() {
    return {
        "astrocast",
        {
            codegen::lua::Connect,
            codegen::lua::Disconnect,
            codegen::lua::RequestHostship,
            codegen::lua::ResignHostship,
            codegen::lua::JoinServer
        }
    };
}

} // namespace openspace
