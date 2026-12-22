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

#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_floating_point.hpp>

#include <modules/globebrowsing/src/geojson/geojsoncache.h>
#include <modules/globebrowsing/src/geojson/geojsonculling.h>
#include <modules/globebrowsing/src/geojson/geojsonparser.h>
#include <modules/globebrowsing/src/geojson/geojsonproperties.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/exception.h>
#include <openspace/util/geodetic.h>
#include <geos/geom/CoordinateSequence.h>
#include <geos/geom/Geometry.h>
#include <cmath>
#include <cstdint>
#include <filesystem>
#include <fstream>
#include <string>
#include <variant>

using namespace openspace;
using namespace openspace::geojson;

namespace {
    const PropertyValue* findProperty(const ParsedFeature& feature, std::string_view key)
    {
        for (const auto& [k, v] : feature.properties) {
            if (k == key) {
                return &v;
            }
        }
        return nullptr;
    }

    // A frustum around the -z axis: |x| <= 10, |y| <= 10, z <= -1
    GeoJsonCullContext boxFrustum() {
        GeoJsonCullContext context;
        context.frustumEnabled = true;
        context.frustumPlanes = {
            glm::dvec4(1.0, 0.0, 0.0, 10.0),
            glm::dvec4(-1.0, 0.0, 0.0, 10.0),
            glm::dvec4(0.0, 1.0, 0.0, 10.0),
            glm::dvec4(0.0, -1.0, 0.0, 10.0),
            glm::dvec4(0.0, 0.0, -1.0, -1.0)
        };
        return context;
    }

    // A globe of radius 6 at the origin, seen from 10 units out on the +z axis
    GeoJsonCullContext globeHorizon() {
        GeoJsonCullContext context;
        context.horizonEnabled = true;
        context.cameraPosModel = glm::dvec3(0.0, 0.0, 10.0);
        context.cameraDistSq = 100.0;
        context.minimumRadius = 6.0;
        return context;
    }

    FeatureCullSphere sphere(glm::dvec3 center, double radius) {
        return { .center = center, .radius = radius, .distSq = glm::dot(center, center) };
    }

    std::filesystem::path tempFile(std::string_view name) {
        std::filesystem::path dir = absPath("${TEMPORARY}/test_geojson");
        std::filesystem::create_directories(dir);
        return dir / name;
    }
} // namespace

TEST_CASE("GeoJsonParser: FeatureCollection", "[geojsonparser]") {
    const ParsedGeoJson res = parseGeoJson(R"({
        "type": "FeatureCollection",
        "features": [
            {
                "type": "Feature",
                "geometry": { "type": "Point", "coordinates": [10.5, -20.25] },
                "properties": { "name": "A" }
            },
            {
                "type": "Feature",
                "geometry": null,
                "properties": null
            }
        ]
    })");

    REQUIRE(res.features.size() == 2);

    const ParsedGeometry& point = res.features[0].geometry;
    CHECK(point.kind == GeometryKind::Point);
    REQUIRE(point.coords.size() == 1);
    REQUIRE(point.coords[0].size() == 1);
    REQUIRE(point.coords[0][0].size() == 1);
    CHECK(point.coords[0][0][0].x == 10.5);
    CHECK(point.coords[0][0][0].y == -20.25);
    // A position without an altitude has a NaN z, like geos' Coordinate
    CHECK(std::isnan(point.coords[0][0][0].z));

    CHECK(res.features[1].geometry.kind == GeometryKind::None);
    CHECK(res.features[1].properties.empty());
}

TEST_CASE("GeoJsonParser: Single Feature and bare geometry", "[geojsonparser]") {
    const ParsedGeoJson feature = parseGeoJson(R"({
        "type": "Feature",
        "geometry": { "type": "LineString", "coordinates": [[0, 0, 100], [1, 1, 200]] },
        "properties": {}
    })");
    REQUIRE(feature.features.size() == 1);
    CHECK(feature.features[0].geometry.kind == GeometryKind::LineString);

    const ParsedGeoJson geometry = parseGeoJson(
        R"({ "type": "MultiPoint", "coordinates": [[0, 0], [1, 1], [2, 2]] })"
    );
    REQUIRE(geometry.features.size() == 1);
    const ParsedGeometry& g = geometry.features[0].geometry;
    CHECK(g.kind == GeometryKind::MultiPoint);
    REQUIRE(g.coords.size() == 1);
    REQUIRE(g.coords[0].size() == 1);
    CHECK(g.coords[0][0].size() == 3);
    CHECK(geometry.features[0].properties.empty());
}

TEST_CASE("GeoJsonParser: Coordinate nesting", "[geojsonparser]") {
    SECTION("LineString") {
        const ParsedGeoJson res = parseGeoJson(
            R"({ "type": "LineString", "coordinates": [[0, 0, 100], [1, 1, 200]] })"
        );
        const ParsedGeometry& g = res.features[0].geometry;
        REQUIRE(g.coords.size() == 1);
        REQUIRE(g.coords[0].size() == 1);
        REQUIRE(g.coords[0][0].size() == 2);
        CHECK(g.coords[0][0][1].x == 1.0);
        CHECK(g.coords[0][0][1].z == 200.0);
    }

    SECTION("MultiLineString") {
        const ParsedGeoJson res = parseGeoJson(R"({
            "type": "MultiLineString",
            "coordinates": [[[0, 0], [1, 1]], [[2, 2], [3, 3], [4, 4]]]
        })");
        const ParsedGeometry& g = res.features[0].geometry;
        REQUIRE(g.coords.size() == 1);
        REQUIRE(g.coords[0].size() == 2);
        CHECK(g.coords[0][0].size() == 2);
        CHECK(g.coords[0][1].size() == 3);
    }

    SECTION("Polygon with a hole") {
        const ParsedGeoJson res = parseGeoJson(R"({
            "type": "Polygon",
            "coordinates": [
                [[0, 0], [10, 0], [10, 10], [0, 10], [0, 0]],
                [[4, 4], [6, 4], [6, 6], [4, 4]]
            ]
        })");
        const ParsedGeometry& g = res.features[0].geometry;
        CHECK(g.kind == GeometryKind::Polygon);
        REQUIRE(g.coords.size() == 1);
        REQUIRE(g.coords[0].size() == 2);
        CHECK(g.coords[0][0].size() == 5);
        CHECK(g.coords[0][1].size() == 4);
    }

    SECTION("MultiPolygon") {
        const ParsedGeoJson res = parseGeoJson(R"({
            "type": "MultiPolygon",
            "coordinates": [
                [[[0, 0], [1, 0], [1, 1], [0, 0]]],
                [
                    [[5, 5], [6, 5], [6, 6], [5, 5]],
                    [[5.2, 5.1], [5.8, 5.1], [5.8, 5.7], [5.2, 5.1]]
                ]
            ]
        })");
        const ParsedGeometry& g = res.features[0].geometry;
        CHECK(g.kind == GeometryKind::MultiPolygon);
        REQUIRE(g.coords.size() == 2);
        CHECK(g.coords[0].size() == 1);
        CHECK(g.coords[1].size() == 2);
    }

    SECTION("GeometryCollection") {
        const ParsedGeoJson res = parseGeoJson(R"({
            "type": "GeometryCollection",
            "geometries": [
                { "type": "Point", "coordinates": [1, 2] },
                { "type": "LineString", "coordinates": [[0, 0], [1, 1]] }
            ]
        })");
        const ParsedGeometry& g = res.features[0].geometry;
        CHECK(g.kind == GeometryKind::GeometryCollection);
        CHECK(g.coords.empty());
        REQUIRE(g.children.size() == 2);
        CHECK(g.children[0].kind == GeometryKind::Point);
        CHECK(g.children[1].kind == GeometryKind::LineString);
    }
}

TEST_CASE("GeoJsonParser: Property values", "[geojsonparser]") {
    const ParsedGeoJson res = parseGeoJson(R"({
        "type": "Feature",
        "geometry": { "type": "Point", "coordinates": [0, 0] },
        "properties": {
            "name": "Station",
            "opacity": 0.5,
            "extrude": true,
            "visible": false,
            "color": [1, 0.5, 0],
            "comment": null,
            "nested": { "a": 1 },
            "labels": ["a", "b"]
        }
    })");
    REQUIRE(res.features.size() == 1);
    const ParsedFeature& f = res.features[0];
    CHECK(f.properties.size() == 8);

    const PropertyValue* name = findProperty(f, "name");
    REQUIRE(name);
    REQUIRE(std::holds_alternative<std::string>(*name));
    CHECK(std::get<std::string>(*name) == "Station");

    const PropertyValue* opacity = findProperty(f, "opacity");
    REQUIRE(opacity);
    REQUIRE(std::holds_alternative<double>(*opacity));
    CHECK(std::get<double>(*opacity) == 0.5);

    const PropertyValue* extrude = findProperty(f, "extrude");
    REQUIRE(extrude);
    REQUIRE(std::holds_alternative<bool>(*extrude));
    CHECK(std::get<bool>(*extrude));

    const PropertyValue* visible = findProperty(f, "visible");
    REQUIRE(visible);
    REQUIRE(std::holds_alternative<bool>(*visible));
    CHECK_FALSE(std::get<bool>(*visible));

    const PropertyValue* color = findProperty(f, "color");
    REQUIRE(color);
    REQUIRE(std::holds_alternative<std::vector<double>>(*color));
    CHECK(std::get<std::vector<double>>(*color) == std::vector<double>{ 1.0, 0.5, 0.0 });

    // Values that no consumer reads are kept as monostate
    for (std::string_view key : { "comment", "nested", "labels" }) {
        const PropertyValue* v = findProperty(f, key);
        REQUIRE(v);
        CHECK(std::holds_alternative<std::monostate>(*v));
    }
}

TEST_CASE("GeoJsonParser: Malformed input", "[geojsonparser]") {
    CHECK_THROWS_AS(parseGeoJson("{ \"type\": "), RuntimeError);
    CHECK_THROWS_AS(parseGeoJson("not json"), RuntimeError);
    CHECK_THROWS_AS(parseGeoJson(R"({ "type": "Unknown" })"), RuntimeError);
    CHECK_THROWS_AS(
        parseGeoJson(R"({ "type": "Point", "coordinates": [1] })"),
        RuntimeError
    );
    CHECK_THROWS_AS(
        parseGeoJson(R"({ "type": "Point", "coordinates": [1, 2, 3, 4] })"),
        RuntimeError
    );
    CHECK_THROWS_AS(
        parseGeoJson(R"({ "type": "LineString", "coordinates": [0, 0] })"),
        RuntimeError
    );
    CHECK_THROWS_AS(
        parseGeoJson(R"({
            "type": "Feature",
            "geometry": { "type": "Circle", "coordinates": [0, 0] }
        })"),
        RuntimeError
    );
}

TEST_CASE("GeoJsonParser: Build geos geometry", "[geojsonparser]") {
    // geos' own GeoJSON reader drops the altitude of MultiLineStrings; ours keeps it
    const ParsedGeoJson res = parseGeoJson(R"({
        "type": "MultiLineString",
        "coordinates": [[[0, 0, 100], [1, 1, 200]], [[2, 2, 300], [3, 3, 400]]]
    })");
    const std::unique_ptr<geos::geom::Geometry> geometry =
        buildGeosGeometry(res.features[0].geometry);
    REQUIRE(geometry);
    CHECK(geometry->getGeometryTypeId() == geos::geom::GEOS_MULTILINESTRING);
    CHECK(geometry->getNumGeometries() == 2);

    const std::unique_ptr<geos::geom::CoordinateSequence> coords =
        geometry->getCoordinates();
    REQUIRE(coords->size() == 4);
    CHECK(coords->getOrdinate(0, geos::geom::CoordinateSequence::Z) == 100.0);
    CHECK(coords->getOrdinate(3, geos::geom::CoordinateSequence::Z) == 400.0);

    const ParsedGeoJson polygon = parseGeoJson(R"({
        "type": "Polygon",
        "coordinates": [
            [[0, 0], [10, 0], [10, 10], [0, 10], [0, 0]],
            [[4, 4], [6, 4], [6, 6], [4, 4]]
        ]
    })");
    const std::unique_ptr<geos::geom::Geometry> p =
        buildGeosGeometry(polygon.features[0].geometry);
    REQUIRE(p);
    CHECK(p->getGeometryTypeId() == geos::geom::GEOS_POLYGON);
    CHECK(p->isValid());
    CHECK_THAT(p->getArea(), Catch::Matchers::WithinAbs(100.0 - 2.0, 1e-9));
}

TEST_CASE("GeoJsonParser: Style properties", "[geojsonparser]") {
    const ParsedGeoJson res = parseGeoJson(R"({
        "type": "Feature",
        "geometry": { "type": "Point", "coordinates": [0, 0] },
        "properties": {
            "name": "Feature",
            "stroke": "#ff0000",
            "fill": [0, 0, 1],
            "fill-opacity": 0.25,
            "stroke-width": 3,
            "extrude": "true",
            "altitudeMode": "relativeToGround",
            "point-anchor": "center",
            "tessellationLevel": 4,
            "opacity": null
        }
    })");
    const GeoJsonOverrideProperties props = propsFromGeoJson(res.features[0].properties);

    CHECK(props.name == "Feature");
    REQUIRE(props.color.has_value());
    CHECK_THAT(props.color->r, Catch::Matchers::WithinAbs(1.0, 1e-6));
    CHECK(props.color->g == 0.f);
    CHECK(props.color->b == 0.f);
    REQUIRE(props.fillColor.has_value());
    CHECK(*props.fillColor == glm::vec3(0.f, 0.f, 1.f));
    CHECK(props.fillOpacity == 0.25f);
    CHECK(props.lineWidth == 3.f);
    CHECK(props.extrude == true);
    CHECK(props.altitudeMode == GeoJsonProperties::AltitudeMode::RelativeToGround);
    CHECK(props.pointTextureAnchor == GeoJsonProperties::PointTextureAnchor::Center);
    CHECK(props.useTessellationLevel == true);
    CHECK(props.tessellationLevel == 4);
    // A null value counts as a property that is not set
    CHECK_FALSE(props.opacity.has_value());
    CHECK_FALSE(props.pointSize.has_value());
}

TEST_CASE("GeoJsonCache: Round trip", "[geojsoncache]") {
    GeoJsonOverrideProperties overrides;
    overrides.name = "Feature";
    overrides.opacity = 0.5f;
    overrides.color = glm::vec3(0.1f, 0.2f, 0.3f);
    overrides.pointTexture = std::filesystem::path("C:/textures/pin.png");
    overrides.pointTextureAnchor = GeoJsonProperties::PointTextureAnchor::Center;
    overrides.altitudeMode = GeoJsonProperties::AltitudeMode::Absolute;
    overrides.tessellationLevel = 3;

    const std::vector<Geodetic3> coords = {
        { .geodetic2 = { .lat = 0.1, .lon = 0.2 }, .height = 30.0 },
        { .geodetic2 = { .lat = -0.4, .lon = 0.5 }, .height = 0.0 }
    };

    GeoJsonCacheFile data;
    data.ignoreHeights = true;
    CachedSourceFeature& source = data.features.emplace_back();
    source.overrides = toCached(overrides);
    CachedRenderedFeature& rendered = source.rendered.emplace_back();
    rendered.geometryType = 2;
    rendered.geoCoordinates = { toCached(coords) };
    rendered.triangleCoordinates = toCached(coords);
    rendered.key = "key";
    rendered.centroidLatLong = { 1.f, 2.f };
    rendered.boundingboxLatLong = { 3.f, 4.f, 5.f, 6.f };
    rendered.identifier = "Feature_1";
    rendered.name = "Feature 1";

    const std::filesystem::path path = tempFile("roundtrip.geojson.cache");
    REQUIRE(saveGeoJsonCache(data, path));

    const std::optional<GeoJsonCacheFile> loaded = loadGeoJsonCache(path);
    REQUIRE(loaded.has_value());
    CHECK(loaded->version == CacheVersion);
    CHECK(loaded->ignoreHeights);
    REQUIRE(loaded->features.size() == 1);
    REQUIRE(loaded->features[0].rendered.size() == 1);

    const CachedRenderedFeature& r = loaded->features[0].rendered[0];
    CHECK(r.geometryType == 2);
    CHECK(r.key == "key");
    CHECK(r.identifier == "Feature_1");
    CHECK(r.name == "Feature 1");
    CHECK(r.centroidLatLong == std::array<float, 2>{ 1.f, 2.f });
    CHECK(r.boundingboxLatLong == std::array<float, 4>{ 3.f, 4.f, 5.f, 6.f });
    REQUIRE(r.geoCoordinates.size() == 1);

    const std::vector<Geodetic3> back = fromCached(r.geoCoordinates[0]);
    REQUIRE(back.size() == coords.size());
    for (size_t i = 0; i < coords.size(); i++) {
        CHECK(back[i].geodetic2.lat == coords[i].geodetic2.lat);
        CHECK(back[i].geodetic2.lon == coords[i].geodetic2.lon);
        CHECK(back[i].height == coords[i].height);
    }

    const GeoJsonOverrideProperties o = fromCached(loaded->features[0].overrides);
    CHECK(o.name == "Feature");
    CHECK(o.opacity == 0.5f);
    CHECK(o.color == glm::vec3(0.1f, 0.2f, 0.3f));
    CHECK_FALSE(o.fillColor.has_value());
    CHECK(o.pointTexture == std::filesystem::path("C:/textures/pin.png"));
    CHECK(o.pointTextureAnchor == GeoJsonProperties::PointTextureAnchor::Center);
    CHECK(o.altitudeMode == GeoJsonProperties::AltitudeMode::Absolute);
    CHECK(o.tessellationLevel == 3);
    CHECK_FALSE(o.extrude.has_value());

    std::filesystem::remove(path);
}

TEST_CASE("GeoJsonCache: Heights round trip", "[geojsoncache]") {
    GeoJsonHeightsCacheFile data;
    CachedFeatureHeights& heights = data.features.emplace_back();
    heights.controlHeights = { 1.0, 2.0, 3.0 };
    heights.perRenderFeatureHeights = { { 10.f, 20.f }, { 30.f } };

    const std::filesystem::path path = tempFile("roundtrip.heights.cache");
    REQUIRE(saveGeoJsonHeightsCache(data, path));

    const std::optional<GeoJsonHeightsCacheFile> loaded = loadGeoJsonHeightsCache(path);
    REQUIRE(loaded.has_value());
    CHECK(loaded->version == HeightsCacheVersion);
    REQUIRE(loaded->features.size() == 1);
    CHECK(loaded->features[0].controlHeights == heights.controlHeights);
    CHECK(
        loaded->features[0].perRenderFeatureHeights == heights.perRenderFeatureHeights
    );

    std::filesystem::remove(path);
}

TEST_CASE("GeoJsonCache: Missing and damaged files", "[geojsoncache]") {
    const std::filesystem::path missing = tempFile("missing.geojson.cache");
    std::filesystem::remove(missing);
    CHECK_FALSE(loadGeoJsonCache(missing).has_value());
    CHECK_FALSE(loadGeoJsonHeightsCache(missing).has_value());

    // A file that was cut off while it was written
    GeoJsonCacheFile data;
    CachedSourceFeature& source = data.features.emplace_back();
    CachedRenderedFeature& rendered = source.rendered.emplace_back();
    rendered.identifier = "Feature";
    rendered.triangleCoordinates = std::vector<CachedGeodetic3>(100);

    const std::filesystem::path path = tempFile("truncated.geojson.cache");
    REQUIRE(saveGeoJsonCache(data, path));
    const std::uintmax_t size = std::filesystem::file_size(path);
    std::filesystem::resize_file(path, size / 2);
    CHECK_FALSE(loadGeoJsonCache(path).has_value());

    // An empty file
    std::filesystem::resize_file(path, 0);
    CHECK_FALSE(loadGeoJsonCache(path).has_value());

    std::filesystem::remove(path);
}

TEST_CASE("GeoJsonCulling: Frustum", "[geojsonculling]") {
    const GeoJsonCullContext context = boxFrustum();

    // Inside
    CHECK_FALSE(isSphereOutsideFrustum(sphere({ 0.0, 0.0, -5.0 }, 1.0), context, 0.0));
    // Outside the right plane
    CHECK(isSphereOutsideFrustum(sphere({ 20.0, 0.0, -5.0 }, 1.0), context, 0.0));
    // Outside the top plane
    CHECK(isSphereOutsideFrustum(sphere({ 0.0, 20.0, -5.0 }, 1.0), context, 0.0));
    // Behind the near plane
    CHECK(isSphereOutsideFrustum(sphere({ 0.0, 0.0, 5.0 }, 1.0), context, 0.0));
    // Center outside, but the sphere reaches into the frustum
    CHECK_FALSE(isSphereOutsideFrustum(sphere({ 10.5, 0.0, -5.0 }, 1.0), context, 0.0));
    // Outside, but within the slack
    CHECK(isSphereOutsideFrustum(sphere({ 12.0, 0.0, -5.0 }, 1.0), context, 0.0));
    CHECK_FALSE(isSphereOutsideFrustum(sphere({ 12.0, 0.0, -5.0 }, 1.0), context, 5.0));
    // A feature without a bounding sphere is never culled
    CHECK_FALSE(isSphereOutsideFrustum(sphere({ 100.0, 0.0, 0.0 }, -1.0), context, 0.0));
}

TEST_CASE("GeoJsonCulling: Horizon", "[geojsonculling]") {
    const GeoJsonCullContext context = globeHorizon();

    // On the side that faces the camera
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 0.0, 0.0, 6.5 }, 0.1), context, 0.0));
    // On the far side of the globe
    CHECK(isSphereBeyondHorizon(sphere({ 0.0, 0.0, -6.5 }, 0.1), context, 0.0));
    // Near the limb, but the line of sight passes through the globe
    CHECK(isSphereBeyondHorizon(sphere({ 6.5, 0.0, 0.0 }, 0.1), context, 0.0));
    // Near the limb and above the horizon
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 6.5, 0.0, 3.0 }, 0.1), context, 0.0));
    // A feature that is as large as the globe can always be seen
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 0.0, 0.0, -6.5 }, 6.0), context, 0.0));
    // The slack grows the feature in the same way
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 0.0, 0.0, -6.5 }, 0.1), context, 6.0));
    // A feature without a bounding sphere is never culled
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 0.0, 0.0, -6.5 }, -1.0), context, 0.0));

    // A camera inside the occluder never culls anything
    GeoJsonCullContext inside = context;
    inside.cameraPosModel = glm::dvec3(0.0, 0.0, 1.0);
    inside.cameraDistSq = 1.0;
    CHECK_FALSE(isSphereBeyondHorizon(sphere({ 0.0, 0.0, -6.5 }, 0.1), inside, 0.0));
}
