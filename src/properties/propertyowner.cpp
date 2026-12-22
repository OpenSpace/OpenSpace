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

#include <openspace/properties/propertyowner.h>

#include <openspace/engine/globals.h>
#include <openspace/engine/openspaceengine.h>
#include <openspace/events/event.h>
#include <openspace/events/eventengine.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/invariants.h>
#include <openspace/misc/profiling.h>
#include <openspace/properties/property.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/scene.h>
#include <algorithm>
#include <memory>
#include <set>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "PropertyOwner";

    // The URIs have to be validated because it is not known in what order things are
    // constructed. For example, a SceneGraphNode can be created before its Renderable,
    // and vice versa. Invalid URIs are empty. The reason this works even though we don't
    // know what is created first is because if the child is created first, it has not
    // been added to the property tree so URI will be invalid and not sent. But the parent
    // will be added later, which will include the child in its subowners
    void publishPropertyTreeUpdatedEvent(std::string_view uri) {
        if (!uri.empty()) {
            global::eventEngine->publishEvent<EventPropertyTreeUpdated>(uri);
        }
    }

    void publishPropertyTreePrunedEvent(std::string_view uri) {
        if (!uri.empty()) {
            global::eventEngine->publishEvent<EventPropertyTreePruned>(uri);
        }
    }

    // Writes where a property that was found through its old identifier is now. Each
    // move is reported once, as a show can set the same property on dozens of objects
    void logPropertyAliasUse(const std::string& ownerUri,
                             const std::string& oldIdentifier, const Property& property)
    {
        static std::set<std::string> reported;

        const std::string newUri = std::string(property.uri());
        std::string newName = newUri;
        if (newName.starts_with(ownerUri) && newName.size() > ownerUri.size()) {
            newName = newName.substr(ownerUri.size() + 1);
        }
        if (reported.insert(std::format("{}>{}", oldIdentifier, newName)).second) {
            LINFO(std::format(
                "The property '{0}.{1}' is now '{2}'. The old name still works in this "
                "build; scripts should use '{3}' instead of '{1}'",
                ownerUri, oldIdentifier, newUri, newName
            ));
        }
    }
} // namespace

namespace openspace {

PropertyOwner::PropertyOwner(PropertyOwnerInfo info)
    : _identifier(std::string(info.identifier))
    , _name(std::string(info.name))
    , _description(std::string(info.description))
{
    precondition(
        _identifier.find_first_of("\t\n ") == std::string::npos,
        "Identifier must contain any whitespaces"
    );
    precondition(
        _identifier.find_first_of('.') == std::string::npos,
        "Identifier must contain any dots"
    );
}

const std::vector<Property*>& PropertyOwner::properties() const {
    return _properties;
}

std::vector<Property*> PropertyOwner::propertiesRecursive() const {
    std::vector<Property*> props = properties();

    for (const PropertyOwner* owner : _subOwners) {
        std::vector<Property*> p = owner->propertiesRecursive();
        props.insert(props.end(), p.begin(), p.end());
    }

    return props;
}

std::vector<PropertyOwner*> PropertyOwner::subownersRecursive() const {
    std::vector<PropertyOwner*> subowners = _subOwners;

    for (const PropertyOwner* owner : _subOwners) {
        std::vector<PropertyOwner*> p = owner->subownersRecursive();
        subowners.insert(subowners.end(), p.begin(), p.end());
    }

    return subowners;
}

Property* PropertyOwner::property(std::string_view uri) const {
    auto it = std::ranges::find_if(
        _properties,
        [&uri](Property* prop) { return prop->identifier() == uri; }
    );

    if (it != _properties.end() && (*it)->identifier() == uri) {
        return *it;
    }

    // A property that was moved into a subowner can still be found under its old name
    for (const std::pair<std::string, Property*>& alias : _propertyAliases) {
        if (alias.first == uri) {
            logPropertyAliasUse(this->uri(), alias.first, *alias.second);
            return alias.second;
        }
    }

    // If we do not own the searched property, it must consist of a concatenated name and
    // we can delegate it to a subowner
    const size_t ownerSeparator = uri.find(URISeparator);
    if (ownerSeparator == std::string::npos) {
        // If we do not own the property and there is no separator, it does not exist
        return nullptr;
    }

    const std::string_view ownerName = uri.substr(0, ownerSeparator);
    const std::string_view propertyName = uri.substr(ownerSeparator + 1);

    PropertyOwner* owner = propertySubOwner(ownerName);
    return owner ? owner->property(propertyName) : nullptr;
}

PropertyOwner* PropertyOwner::propertyOwner(std::string_view uri) const {
    PropertyOwner* directChild = propertySubOwner(uri);
    if (directChild) {
        return directChild;
    }

    // If we do not own the searched PropertyOwner, it must consist of a concatenated name
    // and we can delegate it to a subowner
    const size_t ownerSeparator = uri.find(URISeparator);
    if (ownerSeparator == std::string::npos) {
        // If we do not own the PropertyOwner and there is no separator, it does not exist
        return nullptr;
    }

    const std::string_view parentName = uri.substr(0, ownerSeparator);
    const std::string_view ownerName = uri.substr(ownerSeparator + 1);

    PropertyOwner* owner = propertySubOwner(parentName);
    return owner ? owner->propertyOwner(ownerName) : nullptr;
}

std::string PropertyOwner::uri() const {
    std::string identifier = _identifier;
    PropertyOwner* currentOwner = owner();
    while (currentOwner) {
        // We have reached the top of the property tree and the URI is finished
        if (currentOwner == global::rootPropertyOwner) {
            return identifier;
        }
        const std::string& ownerId = currentOwner->identifier();
        if (!ownerId.empty()) {
            identifier = std::format("{}.{}", ownerId, identifier);
        }
        currentOwner = currentOwner->owner();
    }
    // If the URI hasn't been sent at this point it is not valid, so send an empty string
    return "";
}

bool PropertyOwner::hasProperty(const std::string& uri) const {
    return property(uri) != nullptr;
}

void PropertyOwner::setPropertyOwner(PropertyOwner* owner) {
    _owner = owner;
}

PropertyOwner* PropertyOwner::owner() const {
    return _owner;
}

bool PropertyOwner::hasProperty(const Property* prop) const {
    precondition(prop != nullptr, "prop must not be nullptr");

    std::vector<Property*>::const_iterator it = std::ranges::find(_properties, prop);
    return it != _properties.end();
}

const std::vector<PropertyOwner*>& PropertyOwner::propertySubOwners() const {
    return _subOwners;
}

PropertyOwner* PropertyOwner::propertySubOwner(std::string_view identifier) const {
    const auto it = _subOwnerIndex.find(identifier);
    return it != _subOwnerIndex.end() ? it->second : nullptr;
}

bool PropertyOwner::hasPropertySubOwner(std::string_view identifier) const {
    return propertySubOwner(identifier) != nullptr;
}

void PropertyOwner::setPropertyGroupName(std::string groupID, std::string identifier) {
    _groupNames[std::move(groupID)] = std::move(identifier);
}

std::string PropertyOwner::propertyGroupName(const std::string& groupID) const {
    auto it = _groupNames.find(groupID);
    return it == _groupNames.end() ? groupID : it->second;
}

void PropertyOwner::addProperty(Property* prop) {
    ZoneScoped;

    precondition(prop != nullptr, "prop must not be nullptr");

    if (prop->identifier().empty()) {
        LERROR("No property identifier specified");
        return;
    }
    // See if we can find the identifier of the property to add in the properties list
    std::vector<Property*>::const_iterator it = std::ranges::find_if(
        _properties,
        [id = prop->identifier()](Property* p) { return p->identifier() == id; }
    );

    // If we found the property identifier, we need to bail out
    if (it != _properties.end() && (*it)->identifier() == prop->identifier()) {
        LERROR(std::format(
            "Property identifier '{}' already present in PropertyOwner '{}'",
            prop->identifier(),
            identifier()
        ));
        return;
    }
    else {
        // Otherwise we still have to look if there is a PropertyOwner with the same name
        const bool hasOwner = hasPropertySubOwner(prop->identifier());
        if (hasOwner) {
            LERROR(std::format(
                "Property identifier '{}' already names a registered PropertyOwner",
                prop->identifier()
            ));
            return;
        }

        _properties.push_back(prop);
        prop->setPropertyOwner(this);
        if (global::openSpaceEngine) {
            global::openSpaceEngine->invalidatePropertyCache();
        }

        // Notify change so we can update the UI
        publishPropertyTreeUpdatedEvent(prop->uri());
    }
}

void PropertyOwner::addProperty(Property& prop) {
    addProperty(&prop);
}

void PropertyOwner::addPropertyAlias(std::string oldIdentifier, Property* prop) {
    precondition(!oldIdentifier.empty(), "oldIdentifier must not be empty");
    precondition(prop != nullptr, "prop must not be nullptr");

    _propertyAliases.emplace_back(std::move(oldIdentifier), prop);
}

void PropertyOwner::addPropertySubOwner(PropertyOwner* owner) {
    ZoneScoped;

    precondition(owner != nullptr, "owner must not be nullptr");
    precondition(
        !owner->identifier().empty(),
        "PropertyOwner must have an identifier"
    );

    // See if a propertyowner with this name is already registered
    if (_subOwnerIndex.contains(owner->identifier())) {
        LERROR(std::format(
            "PropertyOwner '{}' already present in PropertyOwner '{}'",
            owner->identifier(),
            identifier()
        ));
        return;
    }
    else {
        // We still need to check if the PropertyOwners name is used in a Property
        const bool hasProp = hasProperty(owner->identifier());
        if (hasProp) {
            LERROR(std::format(
                "PropertyOwner '{}'s identifier is already in use for a Property",
                owner->identifier()
            ));
            return;
        }

        _subOwners.push_back(owner);
        _subOwnerIndex.emplace(owner->identifier(), owner);
        owner->setPropertyOwner(this);
        // Only the added owner's subtree gets new URIs; the rest of the tree is
        // unaffected by this registration
        owner->updateUriCaches();
        if (global::openSpaceEngine) {
            global::openSpaceEngine->invalidatePropertyCache();
            global::openSpaceEngine->invalidatePropertyOwnerCache();
        }

        // Notify change so UI gets updated
        publishPropertyTreeUpdatedEvent(owner->uri());
    }
}

void PropertyOwner::addPropertySubOwner(PropertyOwner& owner) {
    addPropertySubOwner(&owner);
}

void PropertyOwner::removeProperty(Property* prop) {
    precondition(prop != nullptr, "prop must not be nullptr");

    // See if we can find the identifier of the property to add in the properties list
    std::vector<Property*>::const_iterator it = std::ranges::find_if(
        _properties,
        [id = prop->identifier()](Property* p) { return p->identifier() == id; }
    );

    // If we found the property identifier, we can delete it
    if (it == _properties.end() || (*it)->identifier() != prop->identifier()) {
        LERROR(std::format(
            "Property with identifier '{}' not found for removal", prop->identifier()
        ));
        return;
    }

    // Notify change so we can update the UI
    publishPropertyTreePrunedEvent(prop->uri());

    (*it)->setPropertyOwner(nullptr);
    if (global::openSpaceEngine) {
        global::openSpaceEngine->invalidatePropertyCache();
    }
    _properties.erase(it);
}

void PropertyOwner::removeProperty(Property& prop) {
    removeProperty(&prop);
}

void PropertyOwner::removePropertySubOwner(PropertyOwner* owner) {
    precondition(owner != nullptr, "owner must not be nullptr");

    const auto indexIt = _subOwnerIndex.find(owner->identifier());
    std::vector<PropertyOwner*>::const_iterator it = _subOwners.end();
    if (indexIt != _subOwnerIndex.end()) {
        it = std::ranges::find(_subOwners, indexIt->second);
    }

    // If we found the PropertyOwner, we can delete it
    if (it == _subOwners.end()) {
        LERROR(std::format(
            "PropertyOwner with name '{}' not found for removal", owner->identifier()
        ));
        return;
    }

    // The render engine might not have an active scene (e.g. during shutdown, in tests,
    // or in the middle of switching the global scene), in which case there are no
    // interpolations to remove
    if (Scene* scene = global::renderEngine->scene()) {
        for (Property* prop : (*it)->propertiesRecursive()) {
            scene->removePropertyInterpolation(prop);
        }
    }

    // Notify the change so the UI can update
    publishPropertyTreePrunedEvent(owner->uri());

    owner->setPropertyOwner(nullptr);

    // When a PropertyOwner is removed as a subowner, it means that it will probably be
    // deleted soon and we wouldn't need to invalidate the cache, but we can't be 100%
    // sure of that, so we are invalidating the cache anyway
    owner->updateUriCaches();
    if (global::openSpaceEngine) {
        global::openSpaceEngine->invalidatePropertyCache();
    }
    _subOwners.erase(it);
    _subOwnerIndex.erase(indexIt);

    if (global::openSpaceEngine) {
        global::openSpaceEngine->invalidatePropertyOwnerCache();
    }
}

void PropertyOwner::removePropertySubOwner(PropertyOwner& owner) {
    removePropertySubOwner(&owner);
}

void PropertyOwner::setIdentifier(std::string identifier) {
    if (identifier.find_first_of(". \t\n") != std::string::npos) {
        throw RuntimeError("Identifier must not contain any dots or whitespaces");
    }

    // If registered with an owner, re-key its sub-owner index
    if (_owner) {
        const auto it = _owner->_subOwnerIndex.find(_identifier);
        if (it != _owner->_subOwnerIndex.end() && it->second == this) {
            _owner->_subOwnerIndex.erase(it);
            _owner->_subOwnerIndex.emplace(identifier, this);
        }
    }

    _identifier = std::move(identifier);
}

const std::string& PropertyOwner::identifier() const {
    return _identifier;
}

const std::string& PropertyOwner::type() const {
    return _type;
}

void PropertyOwner::setGuiName(std::string name) {
    _name = std::move(name);
}

const std::string& PropertyOwner::guiName() const {
    return _name.empty() ? _identifier : _name;
}

void PropertyOwner::setDescription(std::string description) {
    _description = std::move(description);
}

const std::string& PropertyOwner::description() const {
    return _description;
}

const std::vector<std::string>& PropertyOwner::tags() const {
    return _tags;
}

void PropertyOwner::addTag(std::string tag) {
    _tags.push_back(std::move(tag));
}

void PropertyOwner::removeTag(std::string_view tag) {
    std::erase(_tags, tag);
}

void PropertyOwner::updateUriCaches() {
    for (Property* property : _properties) {
        property->updateUriCache();
    }
    for (PropertyOwner* owner : _subOwners) {
        owner->updateUriCaches();
    }
}

} // namespace openspace
