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

#ifndef __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__BOUNDINGVOLUME___H__
#define __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__BOUNDINGVOLUME___H__

#include <openspace/glm.h>
#include <variant>

namespace openspace { class Ellipsoid; }

namespace openspace::threedtiles {

/**
 * A bounding volume as defined by the 3D Tiles specification: an oriented box, a
 * geodetic region, or a sphere. Boxes and spheres are expressed in the coordinate frame
 * of the tileset (usually Earth-centered, Earth-fixed), regions are always geodetic
 * coordinates on the reference ellipsoid of the tileset.
 */
class BoundingVolume {
public:
    /// An oriented box with a center and three half-axes (the columns of `halfAxes`)
    struct Box {
        glm::dvec3 center = glm::dvec3(0.0);
        glm::dmat3 halfAxes = glm::dmat3(0.0);
    };

    /**
     * A geodetic region spanning a longitude, latitude, and height range. Angles are in
     * radians, heights in meters above the ellipsoid. A region with `east < west`
     * crosses the antimeridian.
     */
    struct Region {
        double west = 0.0;
        double south = 0.0;
        double east = 0.0;
        double north = 0.0;
        double minimumHeight = 0.0;
        double maximumHeight = 0.0;
    };

    struct Sphere {
        glm::dvec3 center = glm::dvec3(0.0);
        double radius = 0.0;
    };

    BoundingVolume() = default;
    explicit BoundingVolume(Box box);
    explicit BoundingVolume(Region region);
    explicit BoundingVolume(Sphere sphere);

    /// Returns the box if this volume is a box, or `nullptr` otherwise
    const Box* box() const;

    /// Returns the region if this volume is a region, or `nullptr` otherwise
    const Region* region() const;

    /// Returns the sphere if this volume is a sphere, or `nullptr` otherwise
    const Sphere* sphere() const;

    /**
     * Returns this volume transformed by the \p transform. Boxes and spheres are
     * transformed, regions are returned unchanged as the specification defines them in
     * absolute geodetic coordinates.
     */
    BoundingVolume transformed(const glm::dmat4& transform) const;

    /**
     * Returns a sphere that encloses this volume.
     *
     * \param ellipsoid The reference ellipsoid, used for regions
     */
    Sphere boundingSphere(const Ellipsoid& ellipsoid) const;

    /**
     * Returns the distance in meters from the \p point to the closest point of this
     * volume, or 0 if the \p point is inside the volume. For regions, the closest point
     * is approximated by clamping the geodetic coordinates of the \p point.
     *
     * \param point The point in the tileset coordinate frame
     * \param ellipsoid The reference ellipsoid, used for regions
     */
    double distanceTo(const glm::dvec3& point, const Ellipsoid& ellipsoid) const;

    /**
     * Returns whether the \p point is inside this volume.
     *
     * \param point The point in the tileset coordinate frame
     * \param ellipsoid The reference ellipsoid, used for regions
     */
    bool contains(const glm::dvec3& point, const Ellipsoid& ellipsoid) const;

    /**
     * Returns whether this volume is entirely on the negative side of the \p plane,
     * where the plane is `(normal, distance)` and points `p` with
     * `dot(normal, p) + distance < 0` are on the negative side. The normal must be
     * normalized.
     *
     * \param plane The plane in the tileset coordinate frame
     * \param ellipsoid The reference ellipsoid, used for regions
     */
    bool isOutsidePlane(const glm::dvec4& plane, const Ellipsoid& ellipsoid) const;

private:
    std::variant<Box, Region, Sphere> _volume;
};

/**
 * Returns whether the \p sphere is completely hidden behind the horizon of a spherical
 * occluder with radius \p occluderRadius that is centered at the origin, as seen from
 * the \p viewer.
 */
bool isOccludedByHorizon(const BoundingVolume::Sphere& sphere, const glm::dvec3& viewer,
    double occluderRadius);

} // namespace openspace::threedtiles

#endif // __OPENSPACE_MODULE_GLOBEBROWSING___THREEDTILES__BOUNDINGVOLUME___H__
