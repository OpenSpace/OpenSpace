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

#include <modules/globebrowsing/src/layeradjustment.h>

#include <openspace/documentation/documentation.h>
#include <openspace/misc/dictionary.h>
#include <optional>
#include <type_traits>
#include <utility>

namespace {
    using namespace openspace;

    constexpr Vec3PropertyInfo ChromaKeyColorInfo = {
        .identifier = "ChromaKeyColor",
        .name = "Chroma key color",
        .description = "This color is used as the chroma key for the layer that is "
            "adjusted.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec3(0.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo ChromaKeyToleranceInfo = {
        .identifier = "ChromaKeyTolerance",
        .name = "Chroma key tolerance",
        .description = "This value determines the tolerance that is used to determine "
            "whether a color is matching the selected Chroma key.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr OptionPropertyInfo TypeInfo = {
        .identifier = "Type",
        .name = "Type",
        .description = "The type of layer adjustment that is applied to the underlying "
            "layer.",
        .visibility = Visibility::AdvancedUser
    };

    struct [[codegen::Dictionary(LayerAdjustment)]] Parameters {
        enum class Type {
            None,
            ChromaKey,
            TransferFunction
        };
        // Specifies the type of the adjustment that is applied.
        std::optional<Type> type;

        // Specifies the chroma key used when selecting 'ChromaKey' for the 'Type'.
        std::optional<glm::vec3> chromaKeyColor [[codegen::color()]];

        // Specifies the tolerance to match the color to the chroma key when the
        // 'ChromaKey' type is selected for the 'Type'.
        std::optional<float> chromaKeyTolerance [[codegen::inrange(0.f, 1.f)]];
    };
} // namespace
#include "layeradjustment_codegen.cpp"

namespace openspace {

Documentation LayerAdjustment::Documentation() {
    return codegen::doc<Parameters>("globebrowsing_layeradjustment");
}

LayerAdjustment::LayerAdjustment()
    : PropertyOwner({ "Adjustment" })
    , _chromaKeyColor(ChromaKeyColorInfo)
    , _chromaKeyTolerance(ChromaKeyToleranceInfo)
    , _typeOption(TypeInfo)
    , _typeId(static_cast<layers::Adjustment::ID>(_typeOption.value()))
{
    for (const layers::Adjustment& ai : layers::Adjustments) {
        _typeOption.addOption(static_cast<int>(ai.id), std::string(ai.identifier));
    }
    _typeOption.setValue(std::to_underlying(layers::Adjustment::ID::None));

    _typeOption.onChange([this]() {
        switch (type()) {
            case layers::Adjustment::ID::None:
                break;
            case layers::Adjustment::ID::ChromaKey:
                removeProperty(_chromaKeyColor);
                removeProperty(_chromaKeyTolerance);
                break;
            case layers::Adjustment::ID::TransferFunction:
                break;
        }
        _typeId = static_cast<layers::Adjustment::ID>(_typeOption.value());
        addVisibleProperties();
        if (_onChangeCallback) {
            _onChangeCallback();
        }
    });
    _chromaKeyColor.setViewOption(Property::ViewOptions::Color);

    addProperty(_typeOption);
    addVisibleProperties();
}

void LayerAdjustment::setValuesFromDictionary(const Dictionary& adjustmentDict) {
    const Parameters p = codegen::bake<Parameters>(adjustmentDict);

    if (p.type.has_value()) {
        switch (*p.type) {
            case Parameters::Type::None:
                _typeOption = std::to_underlying(layers::Adjustment::ID::None);
                break;
            case Parameters::Type::ChromaKey:
                _typeOption = std::to_underlying(layers::Adjustment::ID::ChromaKey);
                break;
            case Parameters::Type::TransferFunction:
                _typeOption =
                    std::to_underlying(layers::Adjustment::ID::TransferFunction);
                break;
        }
    }

    _chromaKeyColor = p.chromaKeyColor.value_or(_chromaKeyColor);
    _chromaKeyTolerance = p.chromaKeyTolerance.value_or(_chromaKeyTolerance);
}

layers::Adjustment::ID LayerAdjustment::type() const {
    return _typeId;
}

void LayerAdjustment::addVisibleProperties() {
    switch (_typeId) {
        case layers::Adjustment::ID::None:
            break;
        case layers::Adjustment::ID::ChromaKey:
            addProperty(_chromaKeyColor);
            addProperty(_chromaKeyTolerance);
            break;
        case layers::Adjustment::ID::TransferFunction:
            break;
    }
}

glm::vec3 LayerAdjustment::chromaKeyColor() const {
    return _chromaKeyColor;
}

float LayerAdjustment::chromaKeyTolerance() const {
    return _chromaKeyTolerance;
}

void LayerAdjustment::onChange(std::function<void(void)> callback) {
    _onChangeCallback = std::move(callback);
}

} // namespace openspace
