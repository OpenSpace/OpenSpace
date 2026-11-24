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

#include <modules/exoplanets/datastructure.h>
#include <modules/exoplanets/exoplanetshelper.h>
#include <modules/exoplanets/tasks/exoplanetsdatapreparationtask.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/lua/lua_helper.h>
#include <openspace/misc/csvreader.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/scene/scene.h>
#include <openspace/scripting/scriptengine.h>
#include <algorithm>
#include <map>
#include <string>
#include <string_view>

using namespace openspace;

namespace {

constexpr std::string_view _loggerCat = "ExoplanetsModule";

ExoplanetSystem findSystemInData(std::string_view starName) {
    const ExoplanetsModule* module = global::moduleEngine->module<ExoplanetsModule>();

    const std::filesystem::path binPath = module->exoplanetsDataPath();
    std::ifstream data = std::ifstream(absPath(binPath), std::ios::in | std::ios::binary);
    if (!data.good()) {
        throw lua::LuaError(std::format(
            "Failed to open exoplanets data file '{}'", binPath
        ));
    }

    const std::filesystem::path lutPath = module->lookUpTablePath();
    std::ifstream lut = std::ifstream(absPath(lutPath));
    if (!lut.good()) {
        throw lua::LuaError(std::format(
            "Failed to open exoplanets look-up table '{}'", lutPath
        ));
    }

    ExoplanetSystem system;

    // 1. Search lut for the starname and return the corresponding location
    // 2. Go to that location in the data file
    // 3. Read sizeof(exoplanet) bytes into an exoplanet object
    ExoplanetDataEntry p;
    std::string line;
    while (openspace::getline(lut, line)) {
        std::istringstream ss = std::istringstream(line);
        std::string name;
        openspace::getline(ss, name, ',');

        if (name.substr(0, name.length() - 2) != starName) {
            continue;
        }

        std::string location_s;
        openspace::getline(ss, location_s);
        long location = std::stol(location_s.c_str());

        data.seekg(location);
        data.read(reinterpret_cast<char*>(&p), sizeof(ExoplanetDataEntry));

        sanitizeNameString(name);

        const SufficiencyInfo sufficiency = hasSufficientData(p);
        if (!sufficiency.isSufficient) {
            LWARNING(std::format(
                "Insufficient data for exoplanet '{}'. Missing required data: {}",
                name,
                sufficiency.missingData
            ));
            continue;
        }

        system.planetNames.push_back(name);
        system.planetsData.push_back(p);

        updateStarDataFromNewPlanet(system.starData, p);
    }

    system.starName = starName;
    return system;
}

std::vector<std::string> hostStarsWithSufficientData() {
    const ExoplanetsModule* module = global::moduleEngine->module<ExoplanetsModule>();

    if (!module->hasDataFiles()) {
        // If no data file path has been configured at all, we just bail out early here
        throw lua::LuaError("No data path was configured for the exoplanets");
    }

    const std::filesystem::path lutPath = module->lookUpTablePath();
    std::ifstream lookupTableFile(absPath(lutPath));
    if (!lookupTableFile.good()) {
        throw lua::LuaError(std::format(
            "Failed to open lookup table file '{}'", lutPath
        ));
    }

    const std::filesystem::path binPath = module->exoplanetsDataPath();
    std::ifstream data = std::ifstream(absPath(binPath), std::ios::in | std::ios::binary);
    if (!data.good()) {
        throw lua::LuaError(std::format("Failed to open data file '{}'", binPath));
    }

    std::vector<std::string> names;
    std::string line;

    // Read number of lines
    int nExoplanets = 0;
    while (openspace::getline(lookupTableFile, line)) {
        nExoplanets++;
    }
    lookupTableFile.clear();
    lookupTableFile.seekg(0);
    names.reserve(nExoplanets);

    ExoplanetDataEntry p;
    while (openspace::getline(lookupTableFile, line)) {
        std::stringstream ss(line);
        std::string name;
        openspace::getline(ss, name, ',');
        // Remove the last two characters, that specify the planet
        name = name.substr(0, name.size() - 2);

        // Don't want to list systems where there is not enough data to visualize. So,
        // test if there is before adding the name to the list
        std::string location_s;
        openspace::getline(ss, location_s);
        long location = std::stol(location_s.c_str());

        data.seekg(location);
        data.read(reinterpret_cast<char*>(&p), sizeof(ExoplanetDataEntry));

        const SufficiencyInfo sufficiency = hasSufficientData(p);
        if (sufficiency.isSufficient) {
            names.push_back(name);
        }
    }

    // For easier read, sort by names and remove duplicates
    std::sort(names.begin(), names.end());
    names.erase(std::unique(names.begin(), names.end()), names.end());
    return names;
}

/**
 * Return an object containing the information needed to add a specific exoplanet system.
 * The data is retrieved from the module's prepared datafile for exoplanets. This file is
 * in a binary format, for fast retrieval during runtime.
 *
 * \param starName The name of the star to get the information for
 *
 * \return An object of the type [ExoplanetSystemData](#exoplanets_data_exoplanetsystem)
 *         that can be used to create the scene graph nodes for the exoplanet system
 */
[[codegen::luawrap]] Dictionary systemData(std::string starName){
    ExoplanetSystem systemData = findSystemInData(starName);

    if (systemData.planetsData.empty()) {
        throw lua::LuaError(std::format(
            "Exoplanet system '{}' could not be found", starName
        ));
    }

    return systemData.toDataDictionary();
}

/**
 * Remove a loaded exoplanet system.
 *
 * \param starName The name of the host star for the system to remove
 */
[[codegen::luawrap]] void removeExoplanetSystem(std::string starName) {
    const std::string starIdentifier = makeIdentifier(std::move(starName));

    // No sync or send because this is already inside a Lua script, therefore it has
    // already been synced and sent to the connected nodes and peers
    global::scriptEngine->queueScript({
        .code = "openspace.removeSceneGraphNode('" + starIdentifier + "');",
        .synchronized = ScriptEngine::Script::ShouldBeSynchronized::No,
        .sendToRemote = ScriptEngine::Script::ShouldSendToRemote::No
    });
}

/**
 * Returns a list with names of the host star of all the exoplanet systems that have
 * sufficient data for generating a visualization, based on the module's loaded data file.
 *
 * \return A list of exoplanet host star names
 */
[[codegen::luawrap]] std::vector<std::string> listOfExoplanets() {
    std::vector<std::string> names = hostStarsWithSufficientData();
    return names;
}

/**
 * Lists the names of the host stars of all exoplanet systems that have sufficient data
 * for generating a visualization, and prints the list to the console.
 */
[[codegen::luawrap]] void listAvailableExoplanetSystems() {
    std::vector<std::string> names = hostStarsWithSufficientData();

    std::string output;
    for (const std::string& name : names) {
        output += name + ", ";
    }
    output.pop_back();
    output.pop_back();

    LINFO(std::format(
        "There is data available for the following {} exoplanet systems: {}",
        names.size(), output
    ));
}

 /**
  * Load a set of exoplanet information based on custom data in the form of a CSV file.
  *
  * The format and column names in the CSV should be the same as the ones provided by the
  * [NASA Exoplanet Archive](https://exoplanetarchive.ipac.caltech.edu/).
  *
  * When downloading the data from the archive we recommend including all columns, since a
  * few required ones are not selected by default.
  *
  * \param csvFile A path to the CSV file to load the data from
  * \param hostName If nonempty, load only data for a given star. Pass an empty string
  *        to load all stars when specifying a column
  * \param hostNameColumn The CSV column containing the host star name. Defaults to
  *        `hostname`. The column must exist when filtering or specifying a column
  *
  * \return A list of objects of the type
  *         [ExoplanetSystemData](#exoplanets_data_exoplanetsystem), that can be used to
  *         create the scene graph nodes for the exoplanet systems
  */
[[codegen::luawrap]] std::vector<Dictionary> loadSystemDataFromCsv(std::string csvFile,
                                                      std::optional<std::string> hostName,
                                                std::string hostNameColumn = "hostname")
{
    using PlanetData = ExoplanetsDataPreparationTask::PlanetData;

    std::ifstream inputDataFile = std::ifstream(csvFile);
    if (!inputDataFile.good()) {
        throw lua::LuaError(std::format("Failed to open input file '{}'", csvFile));
    }

    std::vector<std::string> columnNames =
        ExoplanetsDataPreparationTask::readFirstDataRow(inputDataFile);

    const ExoplanetsModule* module = global::moduleEngine->module<ExoplanetsModule>();
    const std::filesystem::path teffBvConversionPath =
        module->teffToBvConversionFilePath();
    const std::string stellarInclinationColumn = module->stellarInclinationColumn();

    std::map<std::string, ExoplanetSystem> hostNameToSystemDataMap;

    LINFO(std::format("Reading exoplanet data from file '{}'", csvFile));


    const bool filterByHost = hostName.has_value() && !hostName->empty();
    size_t hostColumnIndex = 0;
    if (filterByHost || hostNameColumn != "hostname") {
        const auto it = std::find(columnNames.begin(), columnNames.end(), hostNameColumn);
        if (it == columnNames.end()) {
            throw lua::LuaError(std::format(
                "Exoplanet CSV '{}' does not contain the host name column '{}'",
                csvFile,
                hostNameColumn
            ));
        }
        hostColumnIndex = static_cast<size_t>(std::distance(columnNames.begin(), it));
    }

    // Parse the file line by line to compose system information
    std::string row;
    size_t dataRowIndex = 0;
    while (openspace::getline(inputDataFile, row)) {
        dataRowIndex++;
        if (filterByHost) {
            size_t start = 0;
            for (size_t i = 0; i < hostColumnIndex && start != std::string::npos; i++) {
                const size_t separator = row.find(',', start);
                start = separator == std::string::npos ? separator : separator + 1;
            }
            if (start == std::string::npos || start == row.size()) {
                continue;
            }

            const size_t end = row.find(',', start);
            const std::string_view field =
                std::string_view(row).substr(start, end - start);
            size_t nameIndex = 0;
            bool matches = true;
            for (const char c : field) {
                if (c != '"') {
                    if (nameIndex == hostName->size() || c != (*hostName)[nameIndex]) {
                        matches = false;
                        break;
                    }
                    nameIndex++;
                }
            }
            // The row parser removes all double quotes from string fields.
            if (!matches || nameIndex != hostName->size()) {
                continue;
            }
        }

        PlanetData planetData;
        try {
            planetData = ExoplanetsDataPreparationTask::parseDataRow(
                row,
                columnNames,
                "",
                teffBvConversionPath,
                stellarInclinationColumn,
                hostNameColumn
            );
        }
        catch (const RuntimeError& error) {
            throw lua::LuaError(std::format(
                "Failed to load exoplanet CSV '{}', data row {}: {}",
                csvFile,
                dataRowIndex,
                error.message
            ));
        }

        const SufficiencyInfo sufficiency = hasSufficientData(planetData.dataEntry);
        std::string missingData = sufficiency.missingData;
        if (planetData.host.empty()) {
            missingData += missingData.empty() ? hostNameColumn : ", " + hostNameColumn;
        }
        if (planetData.name.empty()) {
            missingData += missingData.empty() ? "pl_name" : ", pl_name";
        }

        if (!missingData.empty()) {
            LWARNING(std::format(
                "Insufficient data for exoplanet '{}'. Missing required data: {}",
                planetData.name,
                missingData
            ));
            continue;
        }

        LINFO(std::format("Loaded data for planet '{}'", planetData.name));

        auto found = hostNameToSystemDataMap.find(planetData.host);
        if (found != hostNameToSystemDataMap.end()) {
            // Found a match. Add the planet to the system data
            ExoplanetSystem& system = found->second;
            sanitizeNameString(planetData.name);
            system.planetNames.push_back(planetData.name);
            system.planetsData.push_back(planetData.dataEntry);
            updateStarDataFromNewPlanet(system.starData, planetData.dataEntry);
        }
        else {
            // No host found. Add a new one
            ExoplanetSystem system;
            sanitizeNameString(planetData.name);
            system.starName = planetData.host;
            system.planetNames.push_back(planetData.name);
            system.planetsData.push_back(planetData.dataEntry);
            updateStarDataFromNewPlanet(system.starData, planetData.dataEntry);

            hostNameToSystemDataMap[planetData.host] = system;
        }
    }

    std::vector<Dictionary> result;
    result.reserve(hostNameToSystemDataMap.size());

    for (auto const& [_, system]: hostNameToSystemDataMap) {
        result.push_back(system.toDataDictionary());
    }
    return result;
}

/**
 * Compute the rotation matrix for an orbital plane based on Keplerian orbital elements.
 * The matrix is used to transform coordinates from the orbital plane to the reference
 * coordinate system.
 *
 * \param inclination The inclination of the orbit in degrees (angle between the orbital
 *        plane and the reference plane)
 * \param ascendingNode The longitude of the ascending node in degrees (angle from the
 *        reference direction to the point where the orbit crosses the reference plane
 *        going northward). Default is 180 degrees
 * \param argumentOfPeriapsis The argument of periapsis in degrees (angle from the
 *        ascending node to the periapsis). Default is 90 degrees
 *
 * \return A 3x3 rotation matrix that transforms coordinates from the orbital plane to
 *         the reference coordinate system
 */
[[codegen::luawrap]] glm::dmat3 computeOrbitPlaneRotationMatrix(float inclination,
                                                             float ascendingNode = 180.f,
                                                        float argumentOfPeriapsis = 90.f)
{
    return static_cast<glm::dmat3>(
        openspace::computeOrbitPlaneRotationMatrix(
            inclination,
            ascendingNode,
            argumentOfPeriapsis
        )
    );
}

} // namespace

#include "exoplanetsmodule_lua_codegen.cpp"
