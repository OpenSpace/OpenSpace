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

#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>

#include <modules/globebrowsing/src/threedtiles/boundingvolume.h>
#include <openspace/util/ellipsoid.h>
#include <openspace/util/geodetic.h>
#include <cmath>

using namespace openspace;
using namespace openspace::threedtiles;

namespace {
    const Ellipsoid Wgs84 = Ellipsoid(glm::dvec3(6378137.0, 6378137.0, 6356752.3142));

    BoundingVolume unitCube() {
        return BoundingVolume(BoundingVolume::Box{
            .center = glm::dvec3(0.0),
            .halfAxes = glm::dmat3(1.0)
        });
    }
} // namespace

TEST_CASE("ThreedTiles BoundingVolume: Box distance and containment", "[threedtiles]") {
    const BoundingVolume box = unitCube();
    REQUIRE(box.box());
    CHECK_FALSE(box.region());
    CHECK_FALSE(box.sphere());

    CHECK(box.distanceTo(glm::dvec3(2.0, 0.0, 0.0), Wgs84) == Catch::Approx(1.0));
    CHECK(box.distanceTo(glm::dvec3(0.5, 0.5, 0.5), Wgs84) == 0.0);
    CHECK(box.distanceTo(glm::dvec3(2.0, 2.0, 0.0), Wgs84) ==
        Catch::Approx(std::sqrt(2.0)));
    CHECK(box.contains(glm::dvec3(1.0, 0.0, 0.0), Wgs84));
    CHECK_FALSE(box.contains(glm::dvec3(1.1, 0.0, 0.0), Wgs84));

    const BoundingVolume::Sphere sphere = box.boundingSphere(Wgs84);
    CHECK(sphere.radius == Catch::Approx(std::sqrt(3.0)));
}

TEST_CASE("ThreedTiles BoundingVolume: Flat box", "[threedtiles]") {
    // A box with a zero-length axis, as used for flat terrain patches
    const BoundingVolume box = BoundingVolume(BoundingVolume::Box{
        .center = glm::dvec3(0.0),
        .halfAxes = glm::dmat3(
            2.0, 0.0, 0.0,
            0.0, 2.0, 0.0,
            0.0, 0.0, 0.0
        )
    });
    CHECK(box.distanceTo(glm::dvec3(0.0, 0.0, 3.0), Wgs84) == Catch::Approx(3.0));
    CHECK(box.distanceTo(glm::dvec3(3.0, 0.0, 0.0), Wgs84) == Catch::Approx(1.0));
    CHECK(box.contains(glm::dvec3(1.0, 1.0, 0.0), Wgs84));
}

TEST_CASE("ThreedTiles BoundingVolume: Transform box and sphere", "[threedtiles]") {
    const glm::dmat4 transform =
        glm::translate(glm::dmat4(1.0), glm::dvec3(10.0, 0.0, 0.0)) *
        glm::scale(glm::dmat4(1.0), glm::dvec3(2.0));

    const BoundingVolume box = unitCube().transformed(transform);
    REQUIRE(box.box());
    CHECK(box.box()->center.x == Catch::Approx(10.0));
    CHECK(glm::length(box.box()->halfAxes[0]) == Catch::Approx(2.0));
    CHECK(box.distanceTo(glm::dvec3(13.0, 0.0, 0.0), Wgs84) == Catch::Approx(1.0));

    const BoundingVolume sphere = BoundingVolume(BoundingVolume::Sphere{
        .center = glm::dvec3(1.0, 0.0, 0.0),
        .radius = 1.0
    }).transformed(transform);
    REQUIRE(sphere.sphere());
    CHECK(sphere.sphere()->center.x == Catch::Approx(12.0));
    CHECK(sphere.sphere()->radius == Catch::Approx(2.0));
    CHECK(sphere.distanceTo(glm::dvec3(20.0, 0.0, 0.0), Wgs84) == Catch::Approx(6.0));

    // Regions are given in absolute coordinates and are not transformed
    const BoundingVolume region = BoundingVolume(BoundingVolume::Region{
        .west = 0.0,
        .south = 0.0,
        .east = 0.1,
        .north = 0.1
    }).transformed(transform);
    REQUIRE(region.region());
    CHECK(region.region()->east == 0.1);
}

TEST_CASE("ThreedTiles BoundingVolume: Region", "[threedtiles]") {
    const BoundingVolume region = BoundingVolume(BoundingVolume::Region{
        .west = glm::radians(10.0),
        .south = glm::radians(40.0),
        .east = glm::radians(11.0),
        .north = glm::radians(41.0),
        .minimumHeight = 0.0,
        .maximumHeight = 100.0
    });

    const glm::dvec3 inside = Wgs84.cartesianPosition(
        Geodetic3{ { glm::radians(40.5), glm::radians(10.5) }, 50.0 }
    );
    CHECK(region.contains(inside, Wgs84));
    CHECK(region.distanceTo(inside, Wgs84) == 0.0);

    // A point straight above the region is at the distance of the height difference
    const glm::dvec3 above = Wgs84.cartesianPosition(
        Geodetic3{ { glm::radians(40.5), glm::radians(10.5) }, 1100.0 }
    );
    CHECK_FALSE(region.contains(above, Wgs84));
    CHECK(region.distanceTo(above, Wgs84) == Catch::Approx(1000.0).epsilon(1e-4));

    // The bounding sphere has to contain all corners of the region
    const BoundingVolume::Sphere sphere = region.boundingSphere(Wgs84);
    for (const double lat : { 40.0, 40.5, 41.0 }) {
        for (const double lon : { 10.0, 10.5, 11.0 }) {
            for (const double h : { 0.0, 100.0 }) {
                const glm::dvec3 p = Wgs84.cartesianPosition(
                    Geodetic3{ { glm::radians(lat), glm::radians(lon) }, h }
                );
                CHECK(glm::distance(p, sphere.center) <= sphere.radius);
            }
        }
    }
}

TEST_CASE("ThreedTiles BoundingVolume: Region across the antimeridian", "[threedtiles]") {
    const BoundingVolume region = BoundingVolume(BoundingVolume::Region{
        .west = glm::radians(179.0),
        .south = glm::radians(-1.0),
        .east = glm::radians(-179.0),
        .north = glm::radians(1.0),
        .minimumHeight = 0.0,
        .maximumHeight = 10.0
    });
    const glm::dvec3 onAntimeridian = Wgs84.cartesianPosition(
        Geodetic3{ { 0.0, glm::radians(180.0) }, 5.0 }
    );
    CHECK(region.contains(onAntimeridian, Wgs84));
    const glm::dvec3 east = Wgs84.cartesianPosition(
        Geodetic3{ { 0.0, glm::radians(-179.5) }, 5.0 }
    );
    CHECK(region.contains(east, Wgs84));
    const glm::dvec3 outside = Wgs84.cartesianPosition(
        Geodetic3{ { 0.0, glm::radians(0.0) }, 5.0 }
    );
    CHECK_FALSE(region.contains(outside, Wgs84));

    // The bounding sphere is small and located at the antimeridian
    const BoundingVolume::Sphere sphere = region.boundingSphere(Wgs84);
    CHECK(sphere.radius < 500000.0);
    CHECK(sphere.center.x < 0.0);
}

TEST_CASE("ThreedTiles BoundingVolume: Planes", "[threedtiles]") {
    const BoundingVolume box = unitCube();
    // The plane x = 5 with the normal pointing towards +x
    const glm::dvec4 plane = glm::dvec4(1.0, 0.0, 0.0, -5.0);
    CHECK(box.isOutsidePlane(plane, Wgs84));
    // The plane x = 0.5 intersects the box
    CHECK_FALSE(box.isOutsidePlane(glm::dvec4(1.0, 0.0, 0.0, -0.5), Wgs84));
    // The box is on the positive side of the plane x = -5
    CHECK_FALSE(box.isOutsidePlane(glm::dvec4(1.0, 0.0, 0.0, 5.0), Wgs84));
}

TEST_CASE("ThreedTiles BoundingVolume: Horizon culling", "[threedtiles]") {
    const double radius = 6378137.0;
    const glm::dvec3 viewer = glm::dvec3(radius + 1000.0, 0.0, 0.0);

    // A sphere next to the viewer is visible
    const BoundingVolume::Sphere near = { glm::dvec3(radius, 1000.0, 0.0), 100.0 };
    CHECK_FALSE(isOccludedByHorizon(near, viewer, radius));

    // A sphere on the other side of the planet is hidden
    const BoundingVolume::Sphere far = { glm::dvec3(-radius, 0.0, 0.0), 1000.0 };
    CHECK(isOccludedByHorizon(far, viewer, radius));

    // A large sphere that sticks out over the horizon is visible
    const BoundingVolume::Sphere large = { glm::dvec3(-radius, 0.0, 0.0), 2.0 * radius };
    CHECK_FALSE(isOccludedByHorizon(large, viewer, radius));

    // Nothing is occluded for a viewer inside the occluder
    CHECK_FALSE(isOccludedByHorizon(far, glm::dvec3(0.0), radius));
}
