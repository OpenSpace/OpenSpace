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

#include <modules/globebrowsing/src/geojson/geojsonproperties.h>

#include <modules/globebrowsing/src/renderableglobe.h>
#include <openspace/documentation/documentation.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <scn/scan.h>
#include <algorithm>
#include <array>
#include <cctype>
#include <exception>
#include <filesystem>
#include <type_traits>

namespace {
    using namespace openspace;

    template <size_t SIZE>
    bool keyMatches(const std::string_view key,
                    const std::array<std::string_view, SIZE>& keyAlternativesArray,
                    std::optional<const PropertyInfo> propInfo = std::nullopt)
    {
        auto it = std::ranges::find(keyAlternativesArray, key);
        if (it != keyAlternativesArray.end()) {
            return true;
        }

        if (propInfo.has_value() && key == propInfo->identifier) {
            return true;
        }

        return false;
    }

    bool keyMatches(const std::string_view key, const std::string_view keyAlternative,
                    std::optional<const PropertyInfo> propInfo = std::nullopt)
    {
        const std::array<std::string_view, 1> array = { keyAlternative };
        return keyMatches(key, array, propInfo);
    }

    /**
     * Thrown when a property value cannot be interpreted as the expected type;
     * reported by the per-property catch in propsFromGeoJson.
     */
    struct PropertyTypeError : std::exception {};

    std::string_view geoJsonTypeName(const geojson::PropertyValue& value) {
        if (std::holds_alternative<std::string>(value)) {
            return "string";
        }
        if (std::holds_alternative<double>(value)) {
            return "number";
        }
        if (std::holds_alternative<bool>(value)) {
            return "boolean";
        }
        if (std::holds_alternative<std::vector<double>>(value)) {
            return "array";
        }
        return "null";
    }

    std::string geoJsonValueToString(const geojson::PropertyValue& value) {
        if (const std::string* s = std::get_if<std::string>(&value)) {
            return *s;
        }
        if (const double* d = std::get_if<double>(&value)) {
            return std::format("{}", *d);
        }
        if (const bool* b = std::get_if<bool>(&value)) {
            return *b ? "true" : "false";
        }
        return std::string(geoJsonTypeName(value));
    }

    // Tolerant readers for property values. GeoJSON files converted from KML commonly
    // encode booleans as numbers (0 = false, 1 or -1 = true) or strings, and numbers
    // as strings. Unconvertible values throw PropertyTypeError, which is reported by
    // the caller

    bool boolValue(const geojson::PropertyValue& value) {
        if (const bool* b = std::get_if<bool>(&value)) {
            return *b;
        }
        if (const double* d = std::get_if<double>(&value)) {
            return *d != 0.0;
        }
        if (const std::string* str = std::get_if<std::string>(&value)) {
            std::string s = *str;
            std::transform(
                s.begin(), s.end(), s.begin(),
                [](unsigned char c) { return static_cast<char>(std::tolower(c)); }
            );
            if (s == "true" || s == "1" || s == "-1") {
                return true;
            }
            if (s == "false" || s == "0") {
                return false;
            }
        }
        throw PropertyTypeError();
    }

    double numberValue(const geojson::PropertyValue& value) {
        if (const double* d = std::get_if<double>(&value)) {
            return *d;
        }
        if (const std::string* s = std::get_if<std::string>(&value)) {
            auto ret = scn::scan<double>(*s, "{}");
            if (ret && ret->range().empty()) {
                return ret->value();
            }
        }
        throw PropertyTypeError();
    }

    const std::string& stringValue(const geojson::PropertyValue& value) {
        if (const std::string* s = std::get_if<std::string>(&value)) {
            return *s;
        }
        throw PropertyTypeError();
    }

    std::optional<glm::vec3> hexToRgb(std::string_view hexColor) {
        // The string is supposed to have 7 characters:  #rrggbb
        if (hexColor.size() != 7) {
            return std::nullopt;
        }

        if (hexColor[0] == '#') {
            hexColor = hexColor.substr(1);
        }

        auto retR = scn::scan<int>(hexColor.substr(0, 2), "{:x}");
        auto retG = scn::scan<int>(hexColor.substr(2, 2), "{:x}");
        auto retB = scn::scan<int>(hexColor.substr(4, 2), "{:x}");

        if (retR && retG && retB) {
            const int r = retR->value();
            const int g = retG->value();
            const int b = retB->value();
            return (1.f / 255.f) * glm::vec3(r, g, b);
        }
        else {
            return std::nullopt;
        }
    }

    glm::vec3 colorValue(const geojson::PropertyValue& value, std::string_view context) {
        // Default garish color used for when the color loading fails
        glm::vec3 color = glm::vec3(1.f, 0.f, 1.f);
        if (const std::vector<double>* val = std::get_if<std::vector<double>>(&value)) {
            if (val->size() != 3) {
                LERRORC(
                    "GeoJson",
                    std::format(
                        "Failed reading color property for {}. Expected 3 values, got {}",
                        context, val->size()
                    )
                );
                return color;
            }
            // @TODO Use verifiers to verify color values
            // @TODO Parse values given in RGB in ranges 0-255?
            color = glm::vec3(
                static_cast<float>((*val)[0]),
                static_cast<float>((*val)[1]),
                static_cast<float>((*val)[2])
            );
        }
        else if (const std::string* hex = std::get_if<std::string>(&value)) {
            std::optional<glm::vec3> c = hexToRgb(*hex);
            if (!c) {
                LERRORC(
                    "GeoJson",
                    std::format(
                        "Failed reading color property for {}. Did not find a hex "
                        "color, got '{}'", context, *hex
                    )
                );
            }
            else {
                color = *c;
            }
        }
        else {
            LERRORC(
                "GeoJson",
                std::format(
                    "Failed reading color property for {}. Expected an array of 3 "
                    "values or a hex color string, got {}",
                    context, geoJsonTypeName(value)
                )
            );
        }
        return color;
    }

    constexpr FloatPropertyInfo OpacityInfo = {
        .identifier = "Opacity",
        .name = "Opacity",
        .description = "This value determines the opacity of this object. A value of 0 "
            "means completely transparent.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr Vec3PropertyInfo ColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "The color of the rendered geometry. For points it will be used "
            "as a multiply color for any provided texture.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(1.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo FillOpacityInfo = {
        .identifier = "FillOpacity",
        .name = "Fill opacity",
        .description = "This value determines the opacity of the filled portion of a "
            "polygon. Will also be used for extruded features.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.7f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr Vec3PropertyInfo FillColorInfo = {
        .identifier = "FillColor",
        .name = "Fill color",
        .description = "The color of the filled portion of a rendered polygon. Will also "
            "be used for extruded features.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.5f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo LineWidthInfo = {
        .identifier = "LineWidth",
        .name = "Line width",
        .description = "The width of any rendered lines.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 2.f,
            .minMax = { 0.01f, 10.f }
        }
    };

    constexpr FloatPropertyInfo PointSizeInfo = {
        .identifier = "PointSize",
        .name = "Point size",
        .description = "The size of any rendered points. The size will be scaled based "
            "on the bounding sphere of the globe.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 10.f,
            .minMax = { 0.01f, 100.f }
        }
    };

    constexpr StringPropertyInfo PointTextureInfo = {
        .identifier = "PointTexture",
        .name = "Point texture",
        .description = "A texture to be used for rendering points. No value means to use "
            "the default texture provided by the GlobeBrowsing module. If no texture is "
            "provided there either, the point will be rendered as a plane and colored by "
            "the color value.",
        .visibility = Visibility::User
    };

    constexpr BoolPropertyInfo ExtrudeInfo = {
        .identifier = "Extrude",
        .name = "Extrude",
        .description = "If true, extrude the geometry to intersect the "
            "globe. Lines/polygons will be extruded with polygons,and points with lines.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr BoolPropertyInfo PerformShadingInfo = {
        .identifier = "PerformShading",
        .name = "Perform shading",
        .description = "If true, perform shading on any create meshes, either from "
            "polygons or extruded lines. The shading will be computed based on any light "
            "sources of the GeoJson component.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr OptionPropertyInfo AltitudeModeInfo = {
        .identifier = "AltitudeMode",
        .name = "Altitude mode",
        .description = "The altitude mode decides how any height values of the geo "
            "coordinates should be interpreted. Absolute means that the height is "
            "interpreted as the height above the reference ellipsoid, while "
            "RelativeToGround takes the height map into account, so that the geometry "
            "stays above the terrain. For coordinates with only two values (latitude and "
            "longitude), the height is considered to be equal to zero.",
        .visibility = Visibility::User
    };

    constexpr OptionPropertyInfo PointAnchorOptionInfo = {
        .identifier = "PointTextureAnchor",
        .name = "Point texture anchor",
        .description = "Decides the placement of the point texture in relation to the "
            "position. Default is a the bottom of the texture, but it can also be put at "
            "the center.",
        .visibility = Visibility::User
    };

    constexpr BoolPropertyInfo TessellationEnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "If false, no tessellation to bend the geometry based on the "
            "curvature of the planet is performed. This leads to increased performance, "
            "but tessellation is necessary for large geometry that spans a big portion "
            "of the globe. Otherwise it may intersect the surface.",
        .visibility = Visibility::User,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo UseTessellationLevelInfo = {
        .identifier = "UseTessellationLevel",
        .name = "Use tessellation level",
        .description = "If true, use the 'Tessellation Level' to control the level of "
            "detail for the tessellation. The distance used will be the 'Tessellation "
            "Distance' divided by the 'Tessellation Level', so the higher the level "
            "value, the smaller each segment in the geometry will be.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    constexpr IntPropertyInfo TessellationLevelInfo = {
        .identifier = "TessellationLevel",
        .name = "Tessellation level",
        .description = "When manual tessellation is enabled, this value will be used to "
            "determine how much tessellation to apply. The resulting distance used for "
            "subdividing the geometry will be the 'Tessellation Distance' divided by "
            "this value. Zero means to use the 'Tessellation Distance' as is.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 10,
            .minMax = { 0, 100 }
        }
    };

    constexpr FloatPropertyInfo TessellationDistanceInfo = {
        .identifier = "TessellationDistance",
        .name = "Tessellation distance",
        .description = "Default distance to use for tessellation of line and polygon "
            "geometry. Anything larger than this distance will be automatically "
            "subdivided into smaller pieces matching this distance, while anything "
            "smaller will not be subdivided. Per default this will be set to a distance "
            "corresponding to about 1 degree longitude on the globe.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 100000.f,
            .minMax = { 0.f, 1e12f }
        }
    };

    struct [[codegen::Dictionary(GeoJsonProperties)]] Parameters {
        std::optional<float> opacity
            [[codegen::Info(OpacityInfo), codegen::inrange(0.0, 1.0)]];

        std::optional<glm::vec3> color [[codegen::Info(ColorInfo), codegen::color()]];

        std::optional<float> fillOpacity
            [[codegen::Info(FillOpacityInfo), codegen::inrange(0.0, 1.0)]];

        std::optional<glm::vec3> fillColor
            [[codegen::Info(FillColorInfo), codegen::color()]];

        std::optional<float> lineWidth
            [[codegen::Info(LineWidthInfo), codegen::greater(0.0)]];

        std::optional<float> pointSize
            [[codegen::Info(PointSizeInfo), codegen::greater(0.0)]];

        std::optional<std::string> pointTexture [[codegen::Info(PointTextureInfo)]];

        std::optional<bool> extrude [[codegen::Info(ExtrudeInfo)]];

        std::optional<bool> performShading [[codegen::Info(PerformShadingInfo)]];

        enum class
        [[codegen::map(openspace::GeoJsonProperties::AltitudeMode)]]
        AltitudeMode
        {
            Absolute,
            RelativeToGround
        };
        std::optional<AltitudeMode> altitudeMode [[codegen::Info(AltitudeModeInfo)]];

        enum class
        [[codegen::map(openspace::GeoJsonProperties::PointTextureAnchor)]]
        PointTextureAnchor
        {
            Bottom,
            Center
        };
        std::optional<PointTextureAnchor> pointTextureAnchor
            [[codegen::Info(PointAnchorOptionInfo)]];

        struct Tessellation {
            std::optional<bool> enabled [[codegen::Info(TessellationEnabledInfo)]];

            std::optional<bool> useTessellationLevel
                [[codegen::Info(UseTessellationLevelInfo)]];

            std::optional<int> tessellationLevel [[codegen::Info(TessellationLevelInfo)]];

            std::optional<float> tessellationDistance
                [[codegen::Info(TessellationDistanceInfo)]];
        };
        std::optional<Tessellation> tessellation;
    };
} // namespace
#include "geojsonproperties_codegen.cpp"

namespace openspace {

// Keys used to read properties from GeoJson files
namespace geojson::propertykeys {
    constexpr std::string_view Name = "name";

    constexpr std::string_view Opacity = "opacity";

    constexpr std::array<std::string_view, 2> Color = { "color", "stroke" };
    constexpr std::array<std::string_view, 2> FillColor = { "fill", "fill-color" };
    constexpr std::string_view FillOpacity = "fill-opacity";
    constexpr std::string_view LineWidth = "stroke-width";

    constexpr std::string_view PointSize = "point-size";
    constexpr std::array<std::string_view, 3> Texture = {
        "texture", "sprite", "point-texture"
    };

    constexpr std::array<std::string_view, 2> PointTextureAnchor = {
        "point-anchor", "anchor"
    };
    constexpr std::string_view PointTextureAnchorBottom = "bottom";
    constexpr std::string_view PointTextureAnchorCenter = "center";

    constexpr std::string_view Extrude = "extrude";

    constexpr std::string_view Tessellate = "tessellate";
    constexpr std::string_view TessellationLevel = "tessellationLevel";
    constexpr std::string_view TessellationMaxDistance = "tessellationDistance";

    constexpr std::string_view AltitudeMode = "altitudeMode";
    //constexpr std::string_view AltitudeModeClamp = "clampToGround";
    constexpr std::string_view AltitudeModeAbsolute = "absolute";
    constexpr std::string_view AltitudeModeRelative = "relativeToGround";

    constexpr std::string_view PerformShading = "performShading";
} // namespace geojson::propertykeys

Documentation GeoJsonProperties::Documentation() {
    return codegen::doc<Parameters>("globebrowsing_geojsonproperties");
}

GeoJsonProperties::Tessellation::Tessellation()
    : PropertyOwner({ "Tessellation" })
    , enabled(TessellationEnabledInfo)
    , useLevel(UseTessellationLevelInfo)
    , level(TessellationLevelInfo)
    , distance(TessellationDistanceInfo)
{
    addProperty(enabled);
    addProperty(distance);
    addProperty(level);
    addProperty(useLevel);
}

GeoJsonProperties::GeoJsonProperties()
    : PropertyOwner({ "DefaultProperties", "Default Properties" })
    , opacity(OpacityInfo)
    , color(ColorInfo)
    , fillOpacity(FillOpacityInfo)
    , fillColor(FillColorInfo)
    , lineWidth(LineWidthInfo)
    , pointSize(PointSizeInfo)
    , pointTexture(PointTextureInfo)
    , pointAnchorOption(PointAnchorOptionInfo)
    , extrude(ExtrudeInfo)
    , performShading(PerformShadingInfo)
    , altitudeModeOption(AltitudeModeInfo)
{
    addProperty(opacity);
    color.setViewOption(Property::ViewOptions::Color);
    addProperty(color);
    addProperty(fillOpacity);
    fillColor.setViewOption(Property::ViewOptions::Color);
    addProperty(fillColor);

    addProperty(lineWidth);

    addProperty(pointSize);
    addProperty(pointTexture);

    addProperty(extrude);
    addProperty(performShading);

    altitudeModeOption.addOptions({
        { std::to_underlying(AltitudeMode::Absolute), "Absolute" },
        { std::to_underlying(AltitudeMode::RelativeToGround), "Relative to Ground" }
        // TODO: add ClampToGround
        //{ std::to_underlying(AltitudeMode::ClampToGround), "Clamp to Ground" }
    });
    addProperty(altitudeModeOption);

    pointAnchorOption.addOptions({
        { std::to_underlying(PointTextureAnchor::Bottom), "Bottom" },
        { std::to_underlying(PointTextureAnchor::Center), "Center" }
    });
    addProperty(pointAnchorOption);

    addPropertySubOwner(tessellation);
}

void GeoJsonProperties::createFromDictionary(const Dictionary& dictionary,
                                             const RenderableGlobe& globe)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);
    opacity = p.opacity.value_or(opacity);
    color = p.color.value_or(color);

    fillOpacity = p.fillOpacity.value_or(fillOpacity);
    fillColor = p.fillColor.value_or(fillColor);

    lineWidth = p.lineWidth.value_or(lineWidth);

    pointSize = p.pointSize.value_or(pointSize);

    if (p.pointTexture.has_value()) {
        pointTexture = *p.pointTexture;
    }

    if (p.pointTextureAnchor.has_value()) {
        pointAnchorOption = static_cast<int>(codegen::map<PointTextureAnchor>(
            *p.pointTextureAnchor
        ));
    }

    extrude = p.extrude.value_or(extrude);
    performShading = p.performShading.value_or(performShading);

    if (p.altitudeMode.has_value()) {
        altitudeModeOption = static_cast<int>(
            codegen::map<AltitudeMode>(*p.altitudeMode)
        );
    }

    // Set up default value and max value for tessellation distance based on globe size.
    // Distances are computed based on a certain lat/long angle size
    constexpr float DefaultAngle = glm::radians(1.f);
    constexpr float MaxAngle = glm::radians(45.f);
    const float defaultDistance = static_cast<float>(
        globe.ellipsoid().longitudalDistance(0.f, 0.f, DefaultAngle)
    );
    const float maxDistance = static_cast<float>(
        globe.ellipsoid().longitudalDistance(0.f, 0.f, MaxAngle)
    );
    tessellation.distance = defaultDistance;
    tessellation.distance.setMaxValue(maxDistance);

    if (p.tessellation.has_value()) {
        const Parameters::Tessellation t = *p.tessellation;
        tessellation.enabled = t.useTessellationLevel.value_or(tessellation.enabled);
        tessellation.useLevel = t.useTessellationLevel.value_or(tessellation.useLevel);
        tessellation.level = t.tessellationLevel.value_or(tessellation.level);
        tessellation.distance = t.tessellationDistance.value_or(tessellation.distance);
    }
}

GeoJsonProperties::AltitudeMode GeoJsonProperties::altitudeMode() const {
    return static_cast<GeoJsonProperties::AltitudeMode>(altitudeModeOption.value());
}

GeoJsonProperties::PointTextureAnchor GeoJsonProperties::pointTextureAnchor() const {
    return static_cast<GeoJsonProperties::PointTextureAnchor>(pointAnchorOption.value());
}

GeoJsonOverrideProperties propsFromGeoJson(const geojson::PropertyMap& properties,
                                           std::string_view context)
{
    GeoJsonOverrideProperties result;

    auto parseProperty = [&result, context](const std::string_view key,
                                            const geojson::PropertyValue& value)
    {
        using namespace geojson;

        if (keyMatches(key, propertykeys::Name)) {
            result.name = stringValue(value);
        }
        else if (keyMatches(key, propertykeys::Opacity, OpacityInfo)) {
            result.opacity = static_cast<float>(numberValue(value));
        }
        else if (keyMatches(key, propertykeys::Color, ColorInfo)) {
            result.color = colorValue(value, context);
        }
        else if (keyMatches(key, propertykeys::FillOpacity, FillOpacityInfo)) {
            result.fillOpacity = static_cast<float>(numberValue(value));
        }
        else if (keyMatches(key, propertykeys::FillColor, FillColorInfo)) {
            result.fillColor = colorValue(value, context);
        }
        else if (keyMatches(key, propertykeys::LineWidth, LineWidthInfo)) {
            result.lineWidth = static_cast<float>(numberValue(value));
        }
        else if (keyMatches(key, propertykeys::PointSize, PointSizeInfo)) {
            result.pointSize = static_cast<float>(numberValue(value));
        }
        else if (keyMatches(key, propertykeys::Texture, PointTextureInfo)) {
            const std::string& texture = stringValue(value);
            result.pointTexture = absPath(texture);
        }
        else if (keyMatches(key, propertykeys::PointTextureAnchor, PointAnchorOptionInfo))
        {
            const std::string& mode = stringValue(value);

            if (mode == propertykeys::PointTextureAnchorBottom) {
                result.pointTextureAnchor = GeoJsonProperties::PointTextureAnchor::Bottom;
            }
            else if (mode == propertykeys::PointTextureAnchorCenter) {
                result.pointTextureAnchor = GeoJsonProperties::PointTextureAnchor::Center;
            }
            else {
                LERRORC("GeoJson", std::format(
                    "Point texture anchor mode '{}' not supported", mode
                ));
            }
        }
        else if (keyMatches(key, propertykeys::Extrude, ExtrudeInfo)) {
            result.extrude = boolValue(value);
        }
        else if (keyMatches(key, propertykeys::AltitudeMode, AltitudeModeInfo)) {
            const std::string& mode = stringValue(value);

            if (mode == propertykeys::AltitudeModeAbsolute) {
                result.altitudeMode = GeoJsonProperties::AltitudeMode::Absolute;
            }
            else if (mode == propertykeys::AltitudeModeRelative) {
                result.altitudeMode = GeoJsonProperties::AltitudeMode::RelativeToGround;
            }
            // @TODO Include when support is implemented
            //else if (mode == propertykeys::AltitudeModeClamp) {
            //    result.altitudeMode = GeoJsonProperties::AltitudeMode::ClampToGround;
            //}
            else {
                LERRORC("GeoJson", std::format(
                    "Altitude mode '{}' not supported", mode
                ));
            }
        }
        else if (keyMatches(key, propertykeys::PerformShading, PerformShadingInfo)) {
            result.performShading = boolValue(value);
        }
        else if (keyMatches(key, propertykeys::Tessellate, TessellationEnabledInfo)) {
            result.tessellationEnabled = boolValue(value);
        }
        else if (keyMatches(key, propertykeys::TessellationLevel, TessellationLevelInfo))
        {
            result.useTessellationLevel = true;
            result.tessellationLevel = static_cast<int>(numberValue(value));
        }
        else if (
            keyMatches(
                key,
                propertykeys::TessellationMaxDistance,
                TessellationDistanceInfo
            ))
        {
            result.tessellationDistance = static_cast<float>(numberValue(value));
        }
    };

    for (auto const& [key, value] : properties) {
        // Null values are common in converted GeoJSON files (e.g. from KML) and are
        // treated the same as if the property was not provided at all
        if (std::holds_alternative<std::monostate>(value)) {
            continue;
        }
        try {
            parseProperty(key, value);
        }
        catch (const PropertyTypeError&) {
            LERRORC("GeoJson", std::format(
                "Error reading property '{}' for {}: the {} value '{}' cannot be "
                "interpreted as the type expected by that property",
                key, context, geoJsonTypeName(value), geoJsonValueToString(value)
            ));
        }
    }

    return result;
}

float PropertySet::opacity() const {
    return overrideValues.opacity.value_or(defaultValues.opacity);
}

glm::vec3 PropertySet::color() const {
    return overrideValues.color.value_or(defaultValues.color);
}

float PropertySet::fillOpacity() const {
    return overrideValues.fillOpacity.value_or(defaultValues.fillOpacity);
}

glm::vec3 PropertySet::fillColor() const {
    return overrideValues.fillColor.value_or(defaultValues.fillColor);
}

float PropertySet::lineWidth() const {
    return overrideValues.lineWidth.value_or(defaultValues.lineWidth);
}

float PropertySet::pointSize() const {
    return overrideValues.pointSize.value_or(defaultValues.pointSize);
}

std::filesystem::path PropertySet::pointTexture() const {
    return overrideValues.pointTexture.value_or(defaultValues.pointTexture.value());
}

GeoJsonProperties::PointTextureAnchor PropertySet::pointTextureAnchor() const {
    return overrideValues.pointTextureAnchor.value_or(
        defaultValues.pointTextureAnchor()
    );
}

bool PropertySet::extrude() const {
    return overrideValues.extrude.value_or(defaultValues.extrude);
}

bool PropertySet::performShading() const {
    return overrideValues.performShading.value_or(defaultValues.performShading);
}

GeoJsonProperties::AltitudeMode PropertySet::altitudeMode() const {
    return overrideValues.altitudeMode.value_or(defaultValues.altitudeMode());
}

bool PropertySet::tessellationEnabled() const {
    return overrideValues.tessellationEnabled.value_or(
        defaultValues.tessellation.enabled
    );
}

bool PropertySet::useTessellationLevel() const {
    return overrideValues.useTessellationLevel.value_or(
        defaultValues.tessellation.useLevel
    );
}

int PropertySet::tessellationLevel() const {
    return overrideValues.tessellationLevel.value_or(defaultValues.tessellation.level);
}

float PropertySet::tessellationDistance() const {
    return overrideValues.tessellationDistance.value_or(
        defaultValues.tessellation.distance
    );
}

bool PropertySet::hasOverrideTexture() const {
    return overrideValues.pointTexture.has_value();
}

} // namespace openspace
