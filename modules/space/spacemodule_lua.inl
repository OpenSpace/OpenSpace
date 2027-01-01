/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2027                                                               *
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

#include <modules/space/kepler.h>
#include <openspace/lua/lua_helper.h>
#include <openspace/misc/overloaded.h>
#include <openspace/util/coordinateconversion.h>

using namespace openspace;

namespace {

/**
 * Returns the cartesian world position of a ra dec coordinate with distance. If the
 * coordinate is given as strings the format should be ra 'XhYmZs' and dec 'XdYmZs'. If
 * the coordinate is given as numbers the values should be in degrees.
 */
[[codegen::luawrap]] glm::dvec3 convertFromRaDec(
                                         std::variant<double, std::string> rightAscension,
                                            std::variant<double, std::string> declination,
                                                                          double distance)
{
    glm::dvec2 degrees = std::visit(overloaded{
        [](double ra, double dec) {
            return glm::dvec2(ra, dec);
        },
        [](const std::string& ra, const std::string& dec) {
            return icrsToDecimalDegrees(ra, dec);
        },
        [](const auto&, const auto&) -> glm::dvec2 {
            throw lua::LuaError(
                "Ra and Dec have to be of the same type, either String or Number"
            );
        }
    }, rightAscension, declination);

    return icrsToGalacticCartesian(degrees.x, degrees.y, distance);
}

/**
 * Returns the formatted ra, dec strings and distance for a given cartesian world
 * coordinate.
 */
[[codegen::luawrap]] std::tuple<std::string, std::string, double> convertToRaDec(double x,
                                                                                 double y,
                                                                                 double z)
{
    glm::dvec3 deg = galacticCartesianToIcrs(x, y, z);
    std::pair<std::string, std::string> raDecPair = decimalDegreesToIcrs(deg.x, deg.y);
    return { raDecPair.first, raDecPair.second, deg.z };
}

[[codegen::luawrap]]
std::vector<Dictionary> readKeplerFile(std::filesystem::path p, std::string type) {
    kepler::Format f;
    if (type == "TLE") {
        f = kepler::Format::TLE;
    }
    else if (type == "OMM") {
        f = kepler::Format::OMM;
    }
    else if (type == "CSV") {
        f = kepler::Format::CSV;
    }
    else if (type == "SBDB") {
        f = kepler::Format::SBDB;
    }
    else {
        throw lua::LuaError(std::format("Unsupported format '{}'", type));
    }

    std::vector<kepler::Parameters> params = kepler::readFile(p, f);
    std::vector<Dictionary> res;
    res.reserve(params.size());
    for (const kepler::Parameters& param : params) {
        Dictionary d;
        d.setValue("Name", param.name);
        d.setValue("ID", param.id);
        d.setValue("inclination", param.inclination);
        d.setValue("SemiMajorAxis", param.semiMajorAxis);
        d.setValue("AscendingNode", param.ascendingNode);
        d.setValue("Eccentricity", param.eccentricity);
        d.setValue("ArgumentOfPeriapsis", param.argumentOfPeriapsis);
        d.setValue("MeanAnomaly", param.meanAnomaly);
        d.setValue("Epoch", param.epoch);
        d.setValue("Period", param.period);
        res.push_back(d);
    }
    return res;
}

} // namespace

#include "spacemodule_lua_codegen.cpp"
