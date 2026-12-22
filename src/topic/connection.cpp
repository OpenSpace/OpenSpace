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

#include <openspace/topic/connection.h>

#include <openspace/io/socket/socket.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/profiling.h>
#include <openspace/misc/templatefactory.h>
#include <openspace/topic/topics/topic.h>
#include <openspace/util/factorymanager.h>
#include <algorithm>
#include <string_view>

namespace {
    constexpr std::string_view _loggerCat = "ServerModule: Connection";

    // The number of failed authorization attempts after which a client is disconnected
    constexpr int MaxFailedAuthorizations = 5;

    // The number of topics that a single connection can keep alive at the same time
    constexpr size_t MaxTopics = 1024;

    // Returns the beginning of the message. Messages are provided by the client and can
    // be arbitrarily large, so only this part of them is written to the log
    std::string_view shortened(std::string_view message) {
        constexpr size_t MaxLoggedCharacters = 256;
        return message.substr(0, MaxLoggedCharacters);
    }
} // namespace

namespace openspace {

Connection::Connection(std::unique_ptr<io::Socket> s, std::string address,
                       bool authorized, const std::string& password)
    : _socket(std::move(s))
    , _address(std::move(address))
    , _isAuthorized(authorized)
    , _password(password)
{
    assert_msg(_socket, "Socket must not be nullptr");
}

void Connection::handleMessage(const std::string& message) {
    ZoneScoped;

    try {
        const nlohmann::json j = nlohmann::json::parse(message.c_str());
        handleJson(j);
    }
    catch (const nlohmann::json::parse_error&) {
        if (!isAuthorized()) {
            _socket->disconnect();
            LERROR(std::format(
                "Could not parse JSON '{}'. Connection is unauthorized. Disconnecting",
                shortened(message)
            ));
            return;
        }

        // Constructing the locale is expensive, so it is only done once per message
        // instead of once for every character
        const std::locale locale = std::locale("");
        std::string sanitizedString = std::string(shortened(message));
        std::ranges::transform(
            sanitizedString,
            sanitizedString.begin(),
            [&locale](wchar_t c) {
                return std::isprint(c, locale) ? char(c) : ' ';
            }
        );
        LERROR(std::format("Could not parse JSON '{}'", sanitizedString));
    }
    catch (const std::domain_error& e) {
        LERROR(std::format(
            "JSON handling error from: {}. {}", shortened(message), e.what()
        ));
    }
    catch (const std::out_of_range& e) {
        LERROR(std::format(
            "JSON handling error from: {}. {}", shortened(message), e.what()
        ));
    }
    catch (const std::exception& e) {
        LERROR(std::format(
            "Unexpected error {}, from: {}", e.what(), shortened(message)
        ));
    }
    catch (...) {
        LERROR(std::format("Unexpected error from: {}", shortened(message)));
    }
}

void Connection::handleJson(const nlohmann::json& json) {
    ZoneScoped;

    auto topicJson = json.find("topic");
    auto payloadJson = json.find("payload");

    if (!_connectedApiVersion.has_value()) {
        auto type = json.find("type");
        if (type != json.end() && *type == "apiHandshake") {
            auto apiVersion = json.find("apiVersion");
            if (apiVersion == json.end() || !apiVersion->is_object()) {
                _socket->disconnect();
                throw RuntimeError("Handshake did not contain an API version");
            }
            const nlohmann::json& version = *apiVersion;

            _connectedApiVersion = ApiVersion{
                .major = version.at("major").get<int>(),
                .minor = version.at("minor").get<int>(),
                .patch = version.at("patch").get<int>()
            };

            return;
        }
        else {
            // Older API version which did not have versioning
            _socket->disconnect();
            throw RuntimeError("Unsupported API version");
        }
    }

    if (topicJson == json.end() || !topicJson->is_number_integer()) {
        LERROR("Topic must be an integer");
        return;
    }

    if (payloadJson == json.end() || !payloadJson->is_object()) {
        LERROR("Payload must be an object");
        return;
    }

    // The topic id may be an already discussed topic, or a new one
    const TopicId topicId = topicJson->get<TopicId>();
    auto topicIt = _topics.find(topicId);

    if (topicIt == _topics.end()) {
        ZoneScopedN("New Topic");

        // The topic id is not registered: Initialize a new topic
        auto typeJson = json.find("type");
        if (typeJson == json.end() || !typeJson->is_string()) {
            LERROR("Type must be specified as a string when a new topic is initialized");
            return;
        }
        const std::string type = typeJson->get<std::string>();
        ZoneText(type.c_str(), type.size());

        if (!isAuthorized() && (type != "authorize")) {
            LERROR("Connection is not authorized");
            return;
        }

        if (_topics.size() >= MaxTopics) {
            // A topic that finishes after its first message, such as a script that
            // sends its return value later, is not removed anywhere else
            std::erase_if(
                _topics,
                [](const std::pair<const TopicId, std::unique_ptr<Topic>>& t) {
                    return t.second->isDone();
                }
            );
        }

        if (_topics.size() >= MaxTopics) {
            LERROR("Connection has too many active topics");
            return;
        }

        TemplateFactory<Topic>* fTopic = FactoryManager::ref().factory<Topic>();

        std::unique_ptr<Topic> topic = std::unique_ptr<Topic>(fTopic->create(type));
        topic->initialize(shared_from_this(), topicId);
        topic->handleJson(*payloadJson);
        if (!topic->isDone()) {
            _topics.emplace(topicId, std::move(topic));
        }
    }
    else {
        ZoneScopedN("Existing Topic");

        if (!isAuthorized()) {
            LERROR("Connection is not authorized");
            return;
        }

        // Dispatch the message to the existing topic
        Topic& topic = *topicIt->second;
        topic.handleJson(*payloadJson);
        if (topic.isDone()) {
            _topics.erase(topicIt);
        }
    }
}

void Connection::sendMessage(const std::string& message) {
    ZoneScoped;

    const std::scoped_lock lock(_mutex);
    _socket->putMessage(message);
}

void Connection::sendJson(const nlohmann::json& json) {
    ZoneScoped;

    sendMessage(json.dump());
}

bool Connection::isAuthorized() const {
    return _isAuthorized;
}

void Connection::setThread(std::jthread&& thread) {
    _thread = std::move(thread);
}

std::jthread& Connection::thread() {
    return _thread;
}

io::Socket* Connection::socket() {
    return _socket.get();
}

void Connection::setAuthorized(bool status) {
    _isAuthorized = status;
}

void Connection::reportFailedAuthorization() {
    _nFailedAuthorizations++;
    if (_nFailedAuthorizations >= MaxFailedAuthorizations) {
        LERROR(std::format(
            "Disconnecting '{}' after {} failed authorization attempts",
            _address, _nFailedAuthorizations
        ));
        _socket->disconnect();
    }
}

const std::string& Connection::password() const {
    return _password;
}

Topic* Connection::findTopicByType(const std::string& type) {
    const auto it = std::ranges::find_if(
        _topics,
        [&type](const auto& pair) { return pair.second->type() == type; }
    );

    if (it == _topics.end()) {
        return nullptr;
    }

    return it->second.get();
}

Connection::ApiVersion Connection::apiVersion() const {
    assert_msg(
        _connectedApiVersion.has_value(),
        "No API version received via 'apiHandshake' message"
    );
    return *_connectedApiVersion;
}

} // namespace openspace
