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

 #include <openspace/topic/topics/subscribabletopic.h>

#include <openspace/documentation/schema.h>
#include <openspace/engine/globals.h>
#include <openspace/subscribing/subscribablemanager.h>
#include <openspace/subscribing/subscribable.h>
#include <algorithm>

namespace openspace {

SubscribableTopic::~SubscribableTopic() {
    for (const auto& [uri, subscription] : _subscriptions) {
        Subscribable* s = global::subscribableManager->find(uri);
        if (s) {
            s->removeOnUpdate(subscription->handle);
        }
    }
}

void SubscribableTopic::handleJson(const nlohmann::json& json) {
    const std::string event = json.at("event").get<std::string>();
    if (event == "start_subscription") {
        startSubscription(json);
    }
    else if (event == "stop_subscription") {
        stopSubscription(json);
    }
}

bool SubscribableTopic::isDone() const {
    return _subscriptions.empty();
}

void SubscribableTopic::startSubscription(const nlohmann::json& payload) {
    std::string uri = payload.at("uri").get<std::string>();
    const size_t intervalMs = payload.value("interval", 0);

    Subscribable* sub = global::subscribableManager->find(uri);
    if (!sub) {
        throw RuntimeError(std::format("No subscribable found for URI: '{}'", uri));
    }

    auto it = _subscriptions.find(uri);
    if (it != _subscriptions.end()) {
        throw RuntimeError(std::format(
            "Cannot subscribe, found duplicate Subscribable URI: '{}'", uri
        ));
    }

    auto subscription = std::make_unique<Subscription>();
    subscription->uri = std::move(uri);
    subscription->intervalMs = intervalMs;

    Subscription* ptr = subscription.get();
    subscription->handle = sub->registerOnUpdate(
        [this, ptr, sub](const nlohmann::json& value, uint64_t version) {
            if (version <= ptr->lastSentVersion) {
                return;
            }

            if (sub->mode() == SubscribableMode::Throttle) {
                const auto now = std::chrono::steady_clock::now();
                const bool shouldSend = ptr->intervalMs == 0 ||
                    now - ptr->lastSendMs >= std::chrono::milliseconds(ptr->intervalMs);
                if (!shouldSend) {
                    return;
                }
                ptr->lastSendMs = now;
            }
            // else SubscribableMode::Immediate -> We always send updates
            nlohmann::json data;
            data["uri"] = ptr->uri;
            data["value"] = value;
            sendData(data);
            ptr->lastSentVersion = version;
        }
    );
    _subscriptions[subscription->uri] = std::move(subscription);

    // @TODO I don't think subscribableMode is needed, we basically decide via the throttle
    // the kind it is, however, it could be that we instead specify whether it should send
    // on subscription start or not. e.g., most current topics will want to send something
    // @UPDATE 2026-12-21: Actually I think the difference between an Immediate mode and
    // Throttle mode is that Immediate sends regardless of interval (i.e., setting it does
    // nothing). For example, EventTopic will need to always send its events, regardless
    // of any set interval, otherwise the user would be missing out on data. Question is
    // if we can hint the TypeScript types which subscribables are Immediate/Throtteled,
    // and thus enforce the interval? parameter when starting the subscription.
    // @UPDATE 2026-12-22 I think we may even have to introduce a queue (batching?) when
    // we start moving topics over, for example, if we keep immediate for things like
    // the eventtopic or downloadeventtopic we may still risk missing out on data if
    // multiple threads are pushing in the same frame before we have time to drain inbetween

    // Send a snapshot of the current value so the subscriber doesn't have to wait for
    // the next change. If nothing has been published yet, there is no data to send
    ptr->lastSentVersion = sub->version();
    if (ptr->lastSentVersion != Subscribable::Uninitialized) {
        ptr->lastSendMs = std::chrono::steady_clock::now();
        nlohmann::json data;
        data["uri"] = ptr->uri;
        data["value"] = sub->toJson();
        sendData(data);
    }
}

void SubscribableTopic::stopSubscription(const nlohmann::json& payload) {
    std::string uri = payload.at("uri").get<std::string>();
    if (uri.empty()) {
        throw RuntimeError(std::format(
            "Could not find URI in payload: {}", payload.dump()
        ));
    }

    auto it = _subscriptions.find(uri);

    if (it == _subscriptions.end()) {
        throw RuntimeError(std::format("No active subscription for URI: '{}'", uri));
    }

    Subscribable* subscribable = global::subscribableManager->find(uri);
    if (!subscribable) {
        throw RuntimeError(std::format("No available SubscribableData for URI: '{}'", uri));
    }
    subscribable->removeOnUpdate((*it).second->handle);
    _subscriptions.erase(it);
}

Schema SubscribableTopic::Schema() {
    nlohmann::json schema = nlohmann::json::parse(R"(
        {
          "title": "SubscribableTopic",
          "type": "object",
          "properties": {
            "topicId": { "const": "subscribable" },
            "topicPayload": {
              "type": "object",
              "anyOf": [
                {
                  "type": "object",
                  "properties": {
                    "event": { "const": "start_subscription" },
                    "uri": { "$ref": "subscribables.json#/$defs/SubscribableUri" },
                    "interval": { "type": "number" }
                  },
                  "additionalProperties": false,
                  "required": ["event", "uri"]
                },
                {
                  "type": "object",
                  "properties": {
                    "event": { "const": "stop_subscription" },
                    "uri": { "$ref": "subscribables.json#/$defs/SubscribableUri" }
                  },
                  "additionalProperties": false,
                  "required": ["event", "uri"]
                }
              ]
            },
            "data": { "$ref": "subscribables.json#/$defs/AnySubscribableData" }
          },
          "additionalProperties": false,
          "required": ["topicId", "topicPayload", "data"]
        }
    )");

    return { "subscribabletopic", schema };
}

} // namespace openspace
