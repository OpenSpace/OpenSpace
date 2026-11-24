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

#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/logging/logmanager.h>
#include <openspace/lua/lua_helper.h>
#include <openspace/scripting/scriptengine.h>

using namespace openspace;

namespace {
    void setCsvFile(lua_State* state, const char* path) {
        lua::push(state, absPath(path).string());
        lua_setglobal(state, "ExoplanetTestCsv");
    }
} // namespace

TEST_CASE("Exoplanets CSV: Filter by host", "[exoplanetscsv]") {
    lua_State* state = *global::scriptEngine->luaState();
    setCsvFile(state, "${TESTDIR}/exoplanets/systems.csv");
    const int warnings = LogMgr.messageCounter(logging::LogLevel::Warning);
    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv("
        "  ExoplanetTestCsv, 'Target')\n"
        "assert(#systems == 1 and systems[1].StarName == 'Target')\n"
        "assert(systems[1].NumPlanets == 2)\n"
    );
    CHECK(LogMgr.messageCounter(logging::LogLevel::Warning) - warnings == 1);

    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv("
        "  ExoplanetTestCsv, 'Missing')\n"
        "assert(#systems == 0)\n"
    );
    CHECK(LogMgr.messageCounter(logging::LogLevel::Warning) - warnings == 1);

    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv(ExoplanetTestCsv)\n"
        "assert(#systems == 2)\n"
    );
    CHECK(LogMgr.messageCounter(logging::LogLevel::Warning) - warnings == 3);
}

TEST_CASE("Exoplanets CSV: Filter before parsing", "[exoplanetscsv]") {
    lua_State* state = *global::scriptEngine->luaState();
    setCsvFile(state, "${TESTDIR}/exoplanets/unrelatedmalformed.csv");
    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv("
        "  ExoplanetTestCsv, 'Target')\n"
        "assert(#systems == 1 and systems[1].StarName == 'Target')\n"
    );

    setCsvFile(state, "${TESTDIR}/exoplanets/missinghostname.csv");
    lua::runScript(state,
        "local ok, err = pcall(openspace.exoplanets.loadSystemDataFromCsv,"
        "  ExoplanetTestCsv, 'Target')\n"
        "assert(not ok and err:find(\"host name column 'hostname'\", 1, true))\n"
    );
}

TEST_CASE("Exoplanets CSV: Custom host column", "[exoplanetscsv]") {
    lua_State* state = *global::scriptEngine->luaState();
    setCsvFile(state, "${TESTDIR}/exoplanets/customhostname.csv");
    const int warnings = LogMgr.messageCounter(logging::LogLevel::Warning);
    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv("
        "  ExoplanetTestCsv, 'Target', 'custom_host')\n"
        "assert(#systems == 1 and systems[1].StarName == 'Target')\n"
        "assert(systems[1].NumPlanets == 1)\n"
    );
    CHECK(LogMgr.messageCounter(logging::LogLevel::Warning) == warnings);

    lua::runScript(state,
        "local systems = openspace.exoplanets.loadSystemDataFromCsv("
        "  ExoplanetTestCsv, '', 'custom_host')\n"
        "assert(#systems == 1 and systems[1].StarName == 'Target')\n"
    );
    CHECK(LogMgr.messageCounter(logging::LogLevel::Warning) - warnings == 1);

    lua::runScript(state,
        "local ok, err = pcall(openspace.exoplanets.loadSystemDataFromCsv,"
        "  ExoplanetTestCsv, 'Target', 'missing')\n"
        "assert(not ok and err:find(\"host name column 'missing'\", 1, true))\n"
    );
}
