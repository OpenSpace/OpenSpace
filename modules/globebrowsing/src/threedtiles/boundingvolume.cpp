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

#include <modules/globebrowsing/src/threedtiles/boundingvolume.h>

#include <openspace/util/ellipsoid.h>
#include <openspace/util/geodetic.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>

namespace {
    using namespace openspace;
    using namespace openspace::threedtiles;

    constexpr double TwoPi = 2.0 * glm::pi<double>();

    // The number of samples per axis that are used to compute a region's bounding sphere
    constexpr int RegionSamples = 5;

    // Returns the eastern longitude of the region, unwrapped to be larger than the
    // western longitude if the region crosses the antimeridian
    double unwrappedEast(const BoundingVolume::Region& region) {
        return region.east < region.west ? region.east + TwoPi : region.east;
    }

    // Returns the longitude in the range of the region that is closest to `lon`
    double clampLongitude(double lon, double west, double east) {
        double l = lon;
        while (l < west) {
            l += TwoPi;
        }
        while (l >= west + TwoPi) {
            l -= TwoPi;
        }
        if (l <= east) {
            return l;
        }
        const double toEast = l - east;
        const double toWest = west + TwoPi - l;
        return toEast < toWest ? east : west;
    }

    struct GeodeticPoint {
        Geodetic2 position;
        double height = 0.0;
    };

    GeodeticPoint toGeodetic(const glm::dvec3& point, const Ellipsoid& ellipsoid) {
        const Geodetic2 geodetic = ellipsoid.cartesianToGeodetic2(point);
        const glm::dvec3 surface = ellipsoid.cartesianSurfacePosition(geodetic);
        const glm::dvec3 normal = ellipsoid.geodeticSurfaceNormal(geodetic);
        return { geodetic, glm::dot(point - surface, normal) };
    }

    glm::dvec3 regionPoint(double lat, double lon, double height,
                           const Ellipsoid& ellipsoid)
    {
        return ellipsoid.cartesianPosition(Geodetic3{ { lat, lon }, height });
    }

    // Closest point of the box to `point`, assuming orthogonal half-axes. Half-axes of
    // zero length (flat boxes) are supported
    glm::dvec3 closestBoxPoint(const BoundingVolume::Box& box, const glm::dvec3& point) {
        const glm::dvec3 offset = point - box.center;
        glm::dvec3 closest = box.center;
        for (int i = 0; i < 3; i++) {
            const double length = glm::length(box.halfAxes[i]);
            if (length <= 0.0) {
                continue;
            }
            const glm::dvec3 direction = box.halfAxes[i] / length;
            const double local = std::clamp(glm::dot(offset, direction), -length, length);
            closest += direction * local;
        }
        return closest;
    }

    BoundingVolume::Sphere regionSphere(const BoundingVolume::Region& region,
                                        const Ellipsoid& ellipsoid)
    {
        const double east = unwrappedEast(region);
        const double lonSpan = east - region.west;
        const double latSpan = region.north - region.south;
        const double outerRadius =
            ellipsoid.maximumRadius() + std::max(region.maximumHeight, 0.0);

        if (lonSpan > glm::pi<double>()) {
            // For regions spanning more than a hemisphere, the center of the ellipsoid is
            // a better center for the sphere than the center of the samples
            return { glm::dvec3(0.0), outerRadius };
        }

        std::array<glm::dvec3, 2 * RegionSamples * RegionSamples> samples;
        size_t n = 0;
        glm::dvec3 minimum = glm::dvec3(std::numeric_limits<double>::max());
        glm::dvec3 maximum = glm::dvec3(-std::numeric_limits<double>::max());
        for (int i = 0; i < RegionSamples; i++) {
            const double t = static_cast<double>(i) / (RegionSamples - 1);
            const double lat = region.south + t * latSpan;
            for (int j = 0; j < RegionSamples; j++) {
                const double s = static_cast<double>(j) / (RegionSamples - 1);
                const double lon = region.west + s * lonSpan;
                for (const double h : { region.minimumHeight, region.maximumHeight }) {
                    const glm::dvec3 p = regionPoint(lat, lon, h, ellipsoid);
                    minimum = glm::min(minimum, p);
                    maximum = glm::max(maximum, p);
                    samples[n] = p;
                    n++;
                }
            }
        }

        const glm::dvec3 center = 0.5 * (minimum + maximum);
        double radius = 0.0;
        for (const glm::dvec3& p : samples) {
            radius = std::max(radius, glm::distance(p, center));
        }

        // The surface bulges outwards between the samples, so we add the maximum
        // sagitta of the arc between two neighboring samples
        const double spacing = std::max(lonSpan, latSpan) / (RegionSamples - 1);
        const double sagitta = outerRadius * (1.0 - std::cos(0.5 * spacing));
        return { center, radius + sagitta };
    }
} // namespace

namespace openspace::threedtiles {

BoundingVolume::BoundingVolume(Box box)
    : _volume(std::move(box))
{}

BoundingVolume::BoundingVolume(Region region)
    : _volume(std::move(region))
{}

BoundingVolume::BoundingVolume(Sphere sphere)
    : _volume(std::move(sphere))
{}

const BoundingVolume::Box* BoundingVolume::box() const {
    return std::get_if<Box>(&_volume);
}

const BoundingVolume::Region* BoundingVolume::region() const {
    return std::get_if<Region>(&_volume);
}

const BoundingVolume::Sphere* BoundingVolume::sphere() const {
    return std::get_if<Sphere>(&_volume);
}

BoundingVolume BoundingVolume::transformed(const glm::dmat4& transform) const {
    if (const Box* b = box()) {
        Box result;
        result.center = glm::dvec3(transform * glm::dvec4(b->center, 1.0));
        result.halfAxes = glm::dmat3(transform) * b->halfAxes;
        return BoundingVolume(result);
    }
    if (const Sphere* s = sphere()) {
        const glm::dmat3 linear = glm::dmat3(transform);
        const double scale = std::max({
            glm::length(linear[0]),
            glm::length(linear[1]),
            glm::length(linear[2])
        });
        Sphere result;
        result.center = glm::dvec3(transform * glm::dvec4(s->center, 1.0));
        result.radius = s->radius * scale;
        return BoundingVolume(result);
    }
    return *this;
}

BoundingVolume::Sphere BoundingVolume::boundingSphere(const Ellipsoid& ellipsoid) const {
    if (const Box* b = box()) {
        const glm::dvec3& x = b->halfAxes[0];
        const glm::dvec3& y = b->halfAxes[1];
        const glm::dvec3& z = b->halfAxes[2];
        const double radius = std::max({
            glm::length(x + y + z),
            glm::length(x + y - z),
            glm::length(x - y + z),
            glm::length(-x + y + z)
        });
        return { b->center, radius };
    }
    if (const Sphere* s = sphere()) {
        return *s;
    }
    return regionSphere(*region(), ellipsoid);
}

double BoundingVolume::distanceTo(const glm::dvec3& point,
                                  const Ellipsoid& ellipsoid) const
{
    if (const Box* b = box()) {
        return glm::distance(point, closestBoxPoint(*b, point));
    }
    if (const Sphere* s = sphere()) {
        return std::max(glm::distance(point, s->center) - s->radius, 0.0);
    }

    const Region& r = *region();
    if (glm::length(point) < 1.0) {
        // The geodetic conversion is undefined at the center of the ellipsoid
        return ellipsoid.minimumRadius() + r.minimumHeight;
    }
    const GeodeticPoint geodetic = toGeodetic(point, ellipsoid);
    const double lon = clampLongitude(geodetic.position.lon, r.west, unwrappedEast(r));
    const double lat = std::clamp(geodetic.position.lat, r.south, r.north);
    const double height =
        std::clamp(geodetic.height, r.minimumHeight, r.maximumHeight);
    if (lat == geodetic.position.lat && height == geodetic.height &&
        std::abs(std::remainder(lon - geodetic.position.lon, TwoPi)) < 1e-12)
    {
        // The point is inside of the region. Converting the geodetic coordinates back
        // would introduce a small error, so we return the exact result instead
        return 0.0;
    }
    return glm::distance(point, regionPoint(lat, lon, height, ellipsoid));
}

bool BoundingVolume::contains(const glm::dvec3& point, const Ellipsoid& ellipsoid) const {
    if (const Box* b = box()) {
        // Allow for a tiny tolerance to account for rounding errors on the boundary
        return glm::distance(point, closestBoxPoint(*b, point)) < 1e-9;
    }
    if (const Sphere* s = sphere()) {
        return glm::distance(point, s->center) <= s->radius;
    }

    const Region& r = *region();
    if (glm::length(point) < 1.0) {
        return false;
    }
    const GeodeticPoint geodetic = toGeodetic(point, ellipsoid);
    const double east = unwrappedEast(r);
    const double lon = clampLongitude(geodetic.position.lon, r.west, east);
    double unwrapped = geodetic.position.lon;
    while (unwrapped < r.west) {
        unwrapped += TwoPi;
    }
    return std::abs(lon - unwrapped) < 1e-12 &&
        geodetic.position.lat >= r.south && geodetic.position.lat <= r.north &&
        geodetic.height >= r.minimumHeight && geodetic.height <= r.maximumHeight;
}

bool BoundingVolume::isOutsidePlane(const glm::dvec4& plane,
                                    const Ellipsoid& ellipsoid) const
{
    const glm::dvec3 normal = glm::dvec3(plane);
    if (const Box* b = box()) {
        const double centerDistance = glm::dot(normal, b->center) + plane.w;
        const double extent = std::abs(glm::dot(normal, b->halfAxes[0])) +
            std::abs(glm::dot(normal, b->halfAxes[1])) +
            std::abs(glm::dot(normal, b->halfAxes[2]));
        return centerDistance < -extent;
    }

    const Sphere s = boundingSphere(ellipsoid);
    return glm::dot(normal, s.center) + plane.w < -s.radius;
}

bool isOccludedByHorizon(const BoundingVolume::Sphere& sphere, const glm::dvec3& viewer,
                         double occluderRadius)
{
    const double viewerDistance = glm::length(viewer);
    if (viewerDistance <= occluderRadius) {
        return false;
    }

    const glm::dvec3 toSphere = sphere.center - viewer;
    const double sphereDistance = glm::length(toSphere);
    if (sphereDistance <= sphere.radius) {
        return false;
    }

    // Everything that is inside the cone that is tangent to the occluder and that lies
    // beyond the plane through the tangent points is hidden behind the occluder
    const glm::dvec3 axis = -viewer / viewerDistance;
    const double tangentPlaneDistance =
        (viewerDistance * viewerDistance - occluderRadius * occluderRadius) /
        viewerDistance;
    const double alongAxis = glm::dot(toSphere, axis);
    if (alongAxis - sphere.radius < tangentPlaneDistance) {
        return false;
    }

    const double coneAngle = std::asin(occluderRadius / viewerDistance);
    const double sphereAngle =
        std::acos(std::clamp(alongAxis / sphereDistance, -1.0, 1.0));
    const double sphereHalfAngle = std::asin(sphere.radius / sphereDistance);
    return sphereAngle + sphereHalfAngle <= coneAngle;
}

} // namespace openspace::threedtiles
