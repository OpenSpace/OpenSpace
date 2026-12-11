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

#include <modules/base/rendering/renderabledistancelabel.h>

#include <modules/base/rendering/renderablenodeline.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/scene.h>
#include <openspace/util/distanceconversion.h>
#include <type_traits>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableDistanceLabel";

    constexpr StringPropertyInfo NodeLineInfo = {
        .identifier = "NodeLine",
        .name = "Node line",
        .description = "The identifier of a scene graph node with a RenderableNodeLine "
            "that this label should track. The label text will be updating based on the "
            "distance from the node line's start and end.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr OptionPropertyInfo DistanceUnitInfo = {
        .identifier = "DistanceUnit",
        .name = "Display distance unit",
        .description = "The unit in which the distance value should be displayed. "
            "Defaults to 'km' if not specified.",
        .visibility = Visibility::User
    };

    constexpr StringPropertyInfo CustomUnitDescriptorInfo = {
        .identifier = "CustomUnitDescriptor",
        .name = "Custom unit descriptor",
        .description = "Property to define a custom unit descriptor to use to describe "
            "the distance value. Defaults to the selected unit's SI descriptor if not "
            "specified.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr IntPropertyInfo PrecisionInfo = {
        .identifier = "Precision",
        .name = "Precision",
        .description = "The precision in which to to show the distance number, i.e. the "
            "number of digits after the decimal point.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0,
            .minMax = { 0, 10 }
        }
    };

    // Creates a label that shows the distance between two nodes, based on an existing
    // [RenderableNodeLine](#base_renderable_nodeline). The label will be placed halfway
    // between the two scene graph nodes that the line connects.
    //
    // The unit in which the distance is displayed can be customized, as well as the
    // precision of the number.
    struct [[codegen::Dictionary(RenderableDistanceLabel)]] Parameters {
        // The identifier of a scene graph node with a
        // [RenderableNodeLine](#base_renderable_nodeline) that this label should track.
        // The label text will be updating based on the distance from the node line's
        // start and end.
        std::string nodeLine [[codegen::identifier()]];

        std::optional<std::string> distanceUnit [[codegen::Info(DistanceUnitInfo),
            codegen::inlist(openspace::distanceUnitList())]];

        std::optional<std::string> customUnitDescriptor
            [[codegen::Info(CustomUnitDescriptorInfo)]];

        std::optional<int> precision
            [[codegen::Info(PrecisionInfo), codegen::greaterequal(0)]];
    };
} // namespace
#include "renderabledistancelabel_codegen.cpp"

namespace openspace {

Documentation RenderableDistanceLabel::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_distancelabel",
        RenderableLabel::Documentation()
    );
}

RenderableDistanceLabel::RenderableDistanceLabel(const Dictionary& dictionary)
    : RenderableLabel(dictionary)
    , _nodelineId(NodeLineInfo)
    , _distanceUnit(DistanceUnitInfo)
    , _customUnitDescriptor(CustomUnitDescriptorInfo)
    , _precision(PrecisionInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _nodelineId = p.nodeLine;
    addProperty(_nodelineId);

    for (const DistanceUnit u : DistanceUnits) {
        _distanceUnit.addOption(
            static_cast<int>(u),
            std::string(nameForDistanceUnit(u))
        );
    }
    _distanceUnit = std::to_underlying(DistanceUnit::Kilometer);
    if (p.distanceUnit.has_value()) {
        const DistanceUnit unit = distanceUnitFromString(*p.distanceUnit);
        _distanceUnit = static_cast<int>(unit);
    }
    addProperty(_distanceUnit);

    _customUnitDescriptor = p.customUnitDescriptor.value_or(_customUnitDescriptor);
    addProperty(_customUnitDescriptor);

    _precision = p.precision.value_or(_precision);
    addProperty(_precision);

    // The text will be updated automatically, so set the property to readonly
    _text.setReadOnly(true);
}

void RenderableDistanceLabel::update(const UpdateData&) {
    if (_errorThrown) [[unlikely]] {
        return;
    }

    if (_precision < 0) [[unlikely]] {
        _precision = 0;
        LERROR(
            "Precision value was negative, but only 0 or positive values are allowed. "
            "Setting value to 0"
        );
    }

    Scene* scene = global::renderEngine->scene();
    SceneGraphNode* nodelineNode = scene->sceneGraphNode(_nodelineId);
    if (!nodelineNode) {
        LERROR(std::format(
            "There is no scenegraph node with id {}", _nodelineId.value()
        ));
        _errorThrown = true;
        return;
    }

    RenderableNodeLine* nodeline = dynamic_cast<RenderableNodeLine*>(
        nodelineNode->renderable()
    );
    if (!nodeline) {
        LERROR("Expected renderable to be of type 'RenderableNodeLine'");
        _errorThrown = true;
        return;
    }

    const DistanceUnit unit = static_cast<DistanceUnit>(_distanceUnit.value());

    // Get unit descriptor text
    std::string_view unitDescriptor = abbreviationForDistanceUnit(unit);
    if (!_customUnitDescriptor.value().empty()) {
        unitDescriptor = _customUnitDescriptor;
    }

    // Get distance as string
    const double convertedDistance = convertMeters(nodeline->distance(), unit);

    std::string distanceText = std::format(
        "{:.{}f}", convertedDistance, _precision.value()
    );

    // Create final label text and set it
    const std::string finalText = std::format("{} {}", distanceText, unitDescriptor);
    setLabelText(finalText);

    // Update placement of label with transformation matrix
    SceneGraphNode* startNode = scene->sceneGraphNode(nodeline->start());
    SceneGraphNode* endNode = scene->sceneGraphNode(nodeline->end());
    if (startNode && endNode) [[likely]] {
        const glm::dvec3 start = startNode->worldPosition();
        const glm::dvec3 end = endNode->worldPosition();
        const glm::dvec3 goalPos = start + (end - start) / 2.0;
        _transformationMatrix = glm::translate(glm::dmat4(1.0), goalPos);
    }
    else {
        LERROR(std::format(
            "Could not find scene graph node '{}' or '{}'",
            nodeline->start(), nodeline->end()
        ));
    }

}

} // namespace openspace
