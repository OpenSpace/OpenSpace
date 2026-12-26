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

#include <modules/globebrowsing/src/geojson/globegeometryhelper.h>

#include <modules/globebrowsing/src/renderableglobe.h>
#include <openspace/opengl/gl.h>
#include <openspace/rendering/helper.h>
#include <openspace/util/ellipsoid.h>
#include <openspace/util/geodetic.h>
#include <openspace/util/updatestructures.h>
#include <geos/geom/Coordinate.h>
#include <geos/geom/Geometry.h>
#include <geos/geom/GeometryCollection.h>
#include <geos/geom/GeometryFactory.h>
#include <geos/geom/MultiPoint.h>
#include <geos/geom/Point.h>
#include <geos/triangulate/DelaunayTriangulationBuilder.h>
#include <geos/triangulate/quadedge/QuadEdgeSubdivision.h>
#include <algorithm>
#include <cmath>
#include <limits>
#include <memory>
#include <utility>

namespace openspace {

Geodetic3 toGeodetic(const geos::geom::Coordinate& c) {
    return {
        .geodetic2 = {.lat = glm::radians(c.y), .lon = glm::radians(c.x) },
        .height = std::isnan(c.z) ? 0.0 : c.z
    };
}

geos::geom::Coordinate toGeosCoord(const Geodetic3& gd) {
    return geos::geom::Coordinate(
        glm::degrees(gd.geodetic2.lon),
        glm::degrees(gd.geodetic2.lat),
        gd.height
    );
}

std::vector<Geodetic3>
coordsToGeodetic(const std::vector<geos::geom::Coordinate>& coords)
{
    std::vector<Geodetic3> res;
    res.reserve(coords.size());
    for (const geos::geom::Coordinate& c : coords) {
        res.push_back(toGeodetic(c));
    }
    return res;
}

std::vector<Geodetic3> geometryCoordsAsGeoVector(const geos::geom::Geometry* geometry) {
    std::vector<geos::geom::Coordinate> coords;
    geometry->getCoordinates()->toVector(coords);
    return coordsToGeodetic(coords);
}

std::vector<Geodetic2> geodetic2FromVertexList(const RenderableGlobe& globe,
                                     const std::vector<rendering::VertexXYZNormal>& verts)
{
    std::vector<Geodetic2> res;
    res.reserve(verts.size());
    for (const rendering::VertexXYZNormal& v : verts) {
        res.push_back(globe.ellipsoid().cartesianToGeodetic2(v.position));
    }
    return res;
}

std::vector<float> heightMapHeightsFromGeodetic2List(const RenderableGlobe& globe,
                                                     const std::vector<Geodetic2>& list)
{
    std::vector<float> res;
    res.reserve(list.size());
    for (const Geodetic2& geo : list) {
        const float h = static_cast<float>(getHeightToReferenceSurface(geo, globe));
        res.push_back(h);
    }
    return res;
}

std::vector<rendering::VertexXYZNormal>
createExtrudedGeometryVertices(const std::vector<std::vector<glm::vec3>>& edgeVertices)
{
    std::vector<rendering::VertexXYZNormal> vertices;

    size_t nVerts = 0;
    for (const std::vector<glm::vec3>& edge : edgeVertices) {
        nVerts += edge.size();
    }
    vertices.reserve(nVerts * 3);

    // Extrude polygon
    for (size_t nBound = 0; nBound < edgeVertices.size(); nBound++) {
        const std::vector<glm::vec3>& boundary = edgeVertices[nBound];
        for (size_t i = 1; i < boundary.size(); i++) {
            const glm::vec3& v0 = boundary[i - 1];
            const glm::vec3& v1 = boundary[i];

            // Vertices close to globe (Based on origin which is the zero point here). For
            // now, use center of globe (TODO: allow setting the height)
            const glm::vec3 vOrigin = glm::vec3(0.f);

            // Outer boundary is the first one
            if (nBound == 0) {
                const glm::vec3 n = glm::vec3(
                    glm::normalize(glm::cross(v1 - vOrigin, v0 - vOrigin))
                );
                vertices.push_back({
                    { vOrigin.x, vOrigin.y, vOrigin.z },
                    { n.x, n.y, n.z }
                });
                vertices.push_back({ { v1.x, v1.y, v1.z }, { n.x, n.y, n.z } });
                vertices.push_back({ { v0.x, v0.y, v0.z }, { n.x, n.y, n.z } });
            }
            else {
                // Inner boundary

                // Flipped winding order and normal for inner rings
                const glm::vec3 n = glm::normalize(
                    glm::cross(v0 - vOrigin, v1 - vOrigin)
                );
                vertices.push_back({
                    { vOrigin.x, vOrigin.y, vOrigin.z },
                    { n.x, n.y, n.z }
                });
                vertices.push_back({ { v0.x, v0.y, v0.z }, { n.x, n.y, n.z } });
                vertices.push_back({ { v1.x, v1.y, v1.z }, { n.x, n.y, n.z } });
            }

            // TODO: Fix faulty triangle directions and draw triangles with correct
            // shading on both sides of the mesh
        }
    }

    vertices.shrink_to_fit();
    return vertices;

    // TODO: extrude lines as a box shape
}

double getHeightToReferenceSurface(const Geodetic2& geo, const RenderableGlobe& globe) {
    // Compute model space coordinate, and potentially account for height map
    const glm::dvec3 posModelSpaceZeroHeight =
        globe.ellipsoid().cartesianSurfacePosition(geo);

    const SurfacePositionHandle posHandle =
        globe.calculateSurfacePositionHandle(posModelSpaceZeroHeight);

    return posHandle.heightToSurface;
}

glm::dvec3 computeOffsetedModelCoordinate(const Geodetic3& geo,
                                          const RenderableGlobe& globe,
                                          float latOffset, float lonOffset)
{
    // Account for lat long offset
    const double offsetLatRadians = glm::radians(latOffset);
    const double offsetLonRadians = glm::radians(lonOffset);

    Geodetic3 adjusted = geo;
    adjusted.geodetic2.lat += offsetLatRadians;
    adjusted.geodetic2.lon += offsetLonRadians;

    return globe.ellipsoid().cartesianPosition(adjusted);
}

std::vector<PosHeightPair> subdivideLine(const glm::dvec3& v0, const glm::dvec3& v1,
                                         double h0, double h1, double maxDistance)
{
    const double edgeLength = glm::distance(v1, v0);
    const int nSegments = static_cast<int>(std::ceil(edgeLength / maxDistance));

    std::vector<PosHeightPair> positions;
    positions.reserve(nSegments + 1);

    // If step distance is too big, just add first position
    if (nSegments == 0) {
        positions.push_back({ .position = glm::vec3(v0), .height = h0 });
    }

    for (int seg = 0; seg < nSegments; seg++) {
        const double t = static_cast<double>(seg) / static_cast<double>(nSegments);

        // Interpolate both position and height value
        const glm::dvec3 newV = glm::mix(v0, v1, t);
        const double newHeight = glm::mix(h0, h1, t);
        const double heightDiff = newHeight - h0;

        // Compute position along arc between v0 and v1, with adjusted height value
        const glm::vec3 newVf = static_cast<glm::vec3>(
            (glm::length(v0) + heightDiff) * glm::normalize(newV)
        );
        positions.push_back({ .position = newVf, .height = newHeight });
    }

    // Add final position
    positions.push_back({ .position = static_cast<glm::vec3>(v1), .height = h1 });

    positions.shrink_to_fit();
    return positions;
}

std::vector<rendering::VertexXYZNormal>
subdivideTriangle(const glm::vec3& v0, const glm::vec3& v1, const glm::vec3& v2,
                  double h0, double h1, double h2, double maxDistance,
                  const RenderableGlobe& globe)
{
    std::vector<rendering::VertexXYZNormal> vertices;

    // A triangle whose edges are all short enough is its own subdivision. Most
    // triangles of a detailed polygon layer are, and for them the triangulation below
    // only returns the same three points, at many times the cost
    const bool isSmall = glm::distance(glm::dvec3(v0), glm::dvec3(v1)) <= maxDistance &&
        glm::distance(glm::dvec3(v0), glm::dvec3(v2)) <= maxDistance &&
        glm::distance(glm::dvec3(v1), glm::dvec3(v2)) <= maxDistance;
    if (isSmall) {
        // The triangulation below returns triangles that face away from the globe, so
        // that winding is kept here
        const bool isFacingOut = glm::dot(glm::cross(v1 - v0, v2 - v0), v0) >= 0.f;
        const glm::vec3 second = isFacingOut ? v1 : v2;
        const glm::vec3 third = isFacingOut ? v2 : v1;
        const glm::vec3 n = -glm::normalize(glm::cross(second - v0, third - v0));
        vertices.push_back({ .position = v0, .normal = n });
        vertices.push_back({ .position = second, .normal = n });
        vertices.push_back({ .position = third, .normal = n });
        return vertices;
    }

    // Subdivide edges
    std::vector<PosHeightPair> edge01 = subdivideLine(v0, v1, h0, h1, maxDistance);
    std::vector<PosHeightPair> edge02 = subdivideLine(v0, v2, h0, h2, maxDistance);
    std::vector<PosHeightPair> edge12 = subdivideLine(v1, v2, h1, h2, maxDistance);

    const size_t nSteps01 = edge01.size();
    const size_t nSteps02 = edge02.size();
    const size_t nSteps12 = edge12.size();
    const size_t maxSteps = std::max(std::max(nSteps01, nSteps02), nSteps12);
    vertices.reserve(maxSteps * maxSteps);

    // Add points inside the triangle
    std::vector<geos::geom::Coordinate> pointCoords;
    pointCoords.reserve(3 * maxSteps + 1);

    const Ellipsoid& ellipsoid = globe.ellipsoid();

    const float lengthEdge01 = glm::length(v1 - v0);
    const float lengthEdge02 = glm::length(v2 - v0);
    for (size_t i = 1; i < nSteps01; i++) {
        for (size_t j = 1; j < nSteps02; j++) {
            const glm::vec3 comp01 = edge01[i].position - v0;
            const glm::vec3 comp02 = edge02[j].position - v0;

            const double hComp01 = edge01[i].height - h0;
            const double hComp02 = edge02[j].height - h0;

            const float w1 = glm::length(comp01) / lengthEdge01;
            const float w2 = glm::length(comp02) / lengthEdge02;

            if (w1 + w2 > 1.f - std::numeric_limits<float>::epsilon()) {
                // Sum larger than 1.0 => Outside of triangle
                continue;
            }

            const glm::vec3 pos = v0 + comp01 + comp02;
            const double height = h0 + hComp01 + hComp02;

            const Geodetic3 geo = {
                .geodetic2 = ellipsoid.cartesianToGeodetic2(pos),
                .height = height
            };
            pointCoords.push_back(toGeosCoord(geo));
        }
    }

    // Add edge positions
    for (size_t i = 0; i < maxSteps; i++) {
        if (i < edge01.size() - 1) {
            const Geodetic3 geo = {
                .geodetic2 = ellipsoid.cartesianToGeodetic2(edge01[i].position),
                .height = edge01[i].height
            };
            pointCoords.push_back(toGeosCoord(geo));
        }
        if (i < edge02.size() - 1) {
            const Geodetic3 geo = {
                .geodetic2 = ellipsoid.cartesianToGeodetic2(edge02[i].position),
                .height = edge02[i].height
            };
            pointCoords.push_back(toGeosCoord(geo));
        }
        if (i < edge12.size() - 1) {
            const Geodetic3 geo = {
                .geodetic2 = ellipsoid.cartesianToGeodetic2(edge12[i].position),
                .height = edge12[i].height
            };
            pointCoords.push_back(toGeosCoord(geo));
        }
    }

    // Also add the final position (not part of the subdivide step above)
    const glm::dvec3 centerToEllipsoidSurface = ellipsoid.geodeticSurfaceProjection(v2);
    const double height = glm::length(glm::dvec3(v2) - centerToEllipsoidSurface);
    const Geodetic3 geo = {
        .geodetic2 = ellipsoid.cartesianToGeodetic2(v2),
        .height = height
    };
    pointCoords.push_back(toGeosCoord(geo));

    pointCoords.shrink_to_fit();

    using namespace geos::geom;

    GeometryFactory::Ptr geometryFactory = GeometryFactory::create();
    // @TODO (emmbr, 2023-04-18): This is a bit of a temporary workaround to make the
    // createMultiPoint call compile on Mac. It should work with just passing in the
    // pointCoords variable directly, but for some reason it didn't. We should come up
    // with a solution that does not iterate over the (quite big) std::vector an extra
    // time
    std::vector<std::unique_ptr<Point>> geosPoints;
    geosPoints.reserve(pointCoords.size());
    for (const geos::geom::Coordinate& c : pointCoords) {
        geosPoints.emplace_back(geometryFactory->createPoint(c));
    }
    std::unique_ptr<MultiPoint> points = geometryFactory->createMultiPoint(
        std::move(geosPoints)
    );
    // Create triangulation of points
    geos::triangulate::DelaunayTriangulationBuilder builder;
    builder.setSites(*points->getCoordinates());

    // Returns a list of triangles, as geos polygons
    GeometryCollection* triangleGeoms = builder.getTriangles(*geometryFactory).release();
    std::vector<geos::geom::Coordinate> triCoords;
    triangleGeoms->getCoordinates()->toVector(triCoords);

    vertices.reserve(vertices.size() + triCoords.size() + 1);

    int count = 0;
    for (const geos::geom::Coordinate& coord : triCoords) {
        count++;
        if (count == 4) {
            // Skip every 4th coord, as polygons have one extra coord per triangle. Also,
            // reset the counting at this point
            count = 0;
            continue;
        }
        const Geodetic3 geodetic = toGeodetic(coord);

        // Note that offset should already have been applied to the coordinates. Use zero
        // offset => just get model coordinate
        const glm::vec3 v = computeOffsetedModelCoordinate(geodetic, globe, 0.f, 0.f);

        vertices.push_back({ .position = v, .normal = glm::vec3(0.f) });

        // Every third set of coordinates is a triangle => update normal of previous
        // triangle vertices
        if (count == 3) {
            // Find previous vertices
            const size_t lastIndex = vertices.size() - 1;
            rendering::VertexXYZNormal& vert0 = vertices[lastIndex - 2];
            rendering::VertexXYZNormal& vert1 = vertices[lastIndex - 1];
            rendering::VertexXYZNormal& vert2 = vertices[lastIndex];

            const glm::vec3 v0Pos = vert0.position;
            const glm::vec3 v1Pos = vert1.position;
            const glm::vec3 n = -glm::normalize(glm::cross(v1Pos - v0Pos, v - v0Pos));

            vert0.normal = n;
            vert1.normal = n;
            vert2.normal = n;
        }
    }

    vertices.shrink_to_fit();
    return vertices;
}

} // namespace openspace
