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

#include <zip/zip.h>
#include <openspace/misc/stringhelper.h>
#include <vector>
#ifdef WIN32
#include <windows.h>
#include <shellapi.h>
#else // ^^^^ WIN32 // !WIN32 vvvv
#include <cerrno>
#include <cstdlib>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>
#endif // WIN32

using namespace openspace;

namespace {

int printInternal(logging::LogLevel level, lua_State* L) {
    const int nArguments = lua_gettop(L);
    for (int i = 1; i <= nArguments; i++) {
        log(level, "print", lua::luaValueToString(L, i));
    }
    lua_pop(L, nArguments);
    return 0;
}

int printTrace(lua_State* L) {
    return printInternal(logging::LogLevel::Trace, L);
}

int printDebug(lua_State* L) {
    return printInternal(logging::LogLevel::Debug, L);
}

int printInfo(lua_State* L) {
    return printInternal(logging::LogLevel::Info, L);
}

int printWarning(lua_State* L) {
    return printInternal(logging::LogLevel::Warning, L);
}

int printError(lua_State* L) {
    return printInternal(logging::LogLevel::Error, L);
}

int printFatal(lua_State* L) {
    return printInternal(logging::LogLevel::Fatal, L);
}

/**
 * Opens a folder in the native file explorer. If `path` is a folder, that folder is
 * opened directly. If `path` is a file, its containing folder is opened.
 *
 * \param path The file or folder path to open in the file explorer
 * \return Windows: `true` if the explorer window was successfully launched, `false`
 *         otherwise.
 *
 *         Linux: `true` if the request to launch the file manager was successfully handed
 *         off, `false` otherwise. This does not guarantee that xdg-open successfully
 *         opened the requested path.
 */
bool openFileLocation(const std::filesystem::path& path) {
    std::filesystem::path fullPath = std::filesystem::absolute(path);
    fullPath.make_preferred();

    const bool isDirectory = std::filesystem::is_directory(fullPath);

#ifdef WIN32
    HINSTANCE result = nullptr;
    if (isDirectory) {
        result = ShellExecuteW(
            nullptr,
            L"open",
            fullPath.c_str(),
            nullptr,
            nullptr,
            SW_SHOWNORMAL
        );
    }
    else {
        const std::wstring arg = std::format(L"/select,\"{}\"", fullPath.wstring());
        result = ShellExecuteW(
            nullptr,
            L"open",
            L"explorer.exe",
            arg.c_str(),
            nullptr,
            SW_SHOWNORMAL
        );
    }

    // If successful ShellExecuteW returns a value greater than 32
    return reinterpret_cast<std::intptr_t>(result) > 32;
#else // ^^^^ WIN32 // !WIN32 vvvv
    // xdg-open doesn't have a "highlight this file" option, so for files open the
    // containing folder
    const std::string target = isDirectory ?
        fullPath.string() :
        fullPath.parent_path().string();

    const pid_t pid = fork();

    if (pid < 0) {
        return false;
    }

    if (pid == 0) {
        // Intermediate child
        const pid_t grandchild = fork();

        if (grandchild < 0) {
            _exit(EXIT_FAILURE);
        }

        // Launch xdg-open from a grandchild so that the system reaps it when it
        // exits. OpenSpace only needs to reap the intermediate child
        if (grandchild == 0) {
            execlp(
                "xdg-open",
                "xdg-open",
                target.c_str(),
                static_cast<char*>(nullptr)
            );

            // execlp only returns on failure, so terminate the grandchild
            _exit(EXIT_FAILURE);
        }

        // Intermediate child is no longer needed
        _exit(EXIT_SUCCESS);
    }

    // Reap the intermediate child, should return almost immediately
    int status = 0;
    pid_t waited = -1;
    do {
        waited = waitpid(pid, &status, 0);
    } while (waited == -1 && errno == EINTR);

    if (waited == -1) {
        return false;
    }

    // Check whether the intermediate child successfully spawned the grandchild
    return WIFEXITED(status) && WEXITSTATUS(status) == EXIT_SUCCESS;
#endif // WIN32
}

/**
 * Passes the argument to FileSystem::absolutePath, which resolves occurring path tokens
 * and returns the absolute path.
 */
[[codegen::luawrap("absPath")]] std::filesystem::path absolutePath(std::string path) {
    std::filesystem::path result = absPath(path);
    return result;
}

/**
 * Registers the path token provided by the first argument to the path in the second
 * argument. If the path token already exists, it will be silently overridden.
 */
[[codegen::luawrap]] void setPathToken(std::string pathToken, std::filesystem::path path)
{
    FileSys.registerPathToken(
        std::move(pathToken),
        std::move(path),
        filesystem::FileSystem::Override::Yes
    );
}

/**
 * Checks whether the provided file exists.
 */
[[codegen::luawrap]] bool fileExists(std::string file) {
    const bool e = std::filesystem::is_regular_file(absPath(std::move(file)));
    return e;
}

/**
 * Returns the size of the provided file in bytes. The file must exist for this function
 * to work.
 *
 * \param file The path to the file
 * \return The size of the file
 */
[[codegen::luawrap]] double fileSize(std::string file) {
    return static_cast<double>(std::filesystem::file_size(file));
}

/**
 * Reads a file from disk and return its contents.
 */
[[codegen::luawrap]] std::string readFile(std::filesystem::path file) {
    std::filesystem::path p = absPath(file);
    if (!std::filesystem::is_regular_file(p)) {
        throw lua::LuaError(std::format("Could not open file '{}'", file));
    }

    std::ifstream f(p);
    std::stringstream buffer;
    buffer << f.rdbuf();
    std::string contents = buffer.str();
    return contents;
}

/**
 * Reads a file from disk and return its as a list of lines.
 */
[[codegen::luawrap]] std::vector<std::string> readFileLines(std::filesystem::path file) {
    std::filesystem::path p = absPath(file);
    if (!std::filesystem::is_regular_file(p)) {
        throw lua::LuaError(std::format("Could not open file '{}'", file));
    }

    std::ifstream f = std::ifstream(p);
    std::vector<std::string> contents;
    while (f.good()) {
        std::string line;
        getline(f, line);
        contents.push_back(std::move(line));
    }

    return contents;
}

/**
 * Checks whether the provided directory exists.
 */
[[codegen::luawrap]] bool directoryExists(std::filesystem::path file) {
    const bool e = std::filesystem::is_directory(absPath(std::move(file)));
    return e;
}

/**
 * Creates a directory at the provided path, returns true if directory was newly created
 * and false otherwise. If `recursive` flag is set to true, it will automatically create
 * any missing parent folder as well.
 */
[[codegen::luawrap]] bool createDirectory(std::filesystem::path path,
                                          bool recursive = false)
{
    if (recursive) {
        return std::filesystem::create_directories(std::move(path));
    }
    else {
        return std::filesystem::create_directory(std::move(path));
    }
}

/**
 * Walks a directory and returns the contents of the directory as absolute paths. The
 * first argument is the path of the directory that should be walked, the second argument
 * determines if the walk is recursive and will continue in contained directories. The
 * default value for this parameter is "false". The third argument determines whether the
 * table that is returned is sorted. The default value for this parameter is "false".
 */
[[codegen::luawrap]] std::vector<std::filesystem::path> walkDirectory(
                                                               std::filesystem::path path,
                                                                   bool recursive = false,
                                                                      bool sorted = false)
{
    if (!std::filesystem::is_directory(path)) {
        return std::vector<std::filesystem::path>();
    }

    namespace fs = std::filesystem;
    return filesystem::walkDirectory(
        path,
        filesystem::Recursive(recursive),
        filesystem::Sorted(sorted),
        [](const fs::path& p) { return fs::is_directory(p) || fs::is_regular_file(p); }
    );
}

/**
 * Walks a directory and returns the files of the directory as absolute paths. The first
 * argument is the path of the directory that should be walked, the second argument
 * determines if the walk is recursive and will continue in contained directories. The
 * default value for this parameter is "false". The third argument determines whether the
 * table that is returned is sorted. The default value for this parameter is "false".
 */
[[codegen::luawrap]] std::vector<std::filesystem::path> walkDirectoryFiles(
                                                               std::filesystem::path path,
                                                                   bool recursive = false,
                                                                      bool sorted = false)
{
    if (!std::filesystem::is_directory(path)) {
        return std::vector<std::filesystem::path>();
    }

    namespace fs = std::filesystem;
    return filesystem::walkDirectory(
        path,
        filesystem::Recursive(recursive),
        filesystem::Sorted(sorted),
        [](const fs::path& p) { return fs::is_regular_file(p); }
    );
}

/**
 * Walks a directory and returns the subfolders of the directory as absolute paths. The
 * first argument is the path of the directory that should be walked, the second argument
 * determines if the walk is recursive and will continue in contained directories. The
 * default value for this parameter is "false". The third argument determines whether the
 * table that is returned is sorted. The default value for this parameter is "false".
 */
[[codegen::luawrap]] std::vector<std::filesystem::path> walkDirectoryFolders(
                                                               std::filesystem::path path,
                                                                   bool recursive = false,
                                                                      bool sorted = false)
{
    if (!std::filesystem::is_directory(path)) {
        return std::vector<std::filesystem::path>();
    }

    return filesystem::walkDirectory(
        path,
        filesystem::Recursive(recursive),
        filesystem::Sorted(sorted),
        [](const std::filesystem::path& p) { return std::filesystem::is_directory(p); }
    );
}

/**
 * This function extracts the directory part of the passed path. For example, if the
 * parameter is 'C:\\OpenSpace\\foobar\\foo.txt', this function returns
 * 'C:\\OpenSpace\\foobar'.
 */
[[codegen::luawrap]] std::filesystem::path directoryForPath(std::filesystem::path file) {
    std::filesystem::path path = std::filesystem::path(std::move(file)).parent_path();
    return path;
}

/**
 * Opens a file or folder path in the native OS file explorer. If the path is a folder,
 * that folder is opened directly. If the path is a file, its containing folder is opened.
 */
[[codegen::luawrap]] void openFileExplorer(std::filesystem::path path) {
    path.make_preferred();

    if (!std::filesystem::exists(path)) {
        throw lua::LuaError(std::format("Could not find path '{}'", path));
    }

    const bool success = openFileLocation(path);

    if (!success) {
        throw lua::LuaError(std::format("Could not open path '{}'", path));
    }
}

/**
 * This function extracts the contents of a zip file. The first argument is the path to
 * the zip file. The second argument is the directory where to put the extracted files. If
 * the third argument is true, the compressed file will be deleted after the decompression
 * is finished.
 */
[[codegen::luawrap]] void unzipFile(std::string source, std::string destination,
                                    bool deleteSource = false)
{
    if (!std::filesystem::exists(source)) {
        throw lua::LuaError("Source file was not found");
    }

    struct zip_t* z = zip_open(source.c_str(), 0, 'r');
    const bool is64 = zip_is64(z) == 1;
    zip_close(z);

    if (is64) {
        throw lua::LuaError(std::format(
            "Error while unzipping '{}': Zip64 archives are not supported", source
        ));
    }

    if (!std::filesystem::exists(destination)) {
        std::filesystem::create_directories(destination);
    }

    int ret = zip_extract(source.c_str(), destination.c_str(), nullptr, nullptr);
    if (ret != 0) {
        const char* error = zip_strerror(ret);
        throw lua::LuaError(std::format(
            "Error while unzipping '{}': {}", source, error
        ));
    }

    if (deleteSource && std::filesystem::is_regular_file(source)) {
        std::filesystem::remove(source);
    }
}

/**
 * This function registers another Lua script that will be periodically executed as long
 * as the application is running. The `identifier` is used to later remove the script. The
 * `script` is being executed every `timeout` seconds. This timeout is only as accurate as
 * the framerate at which the application is running. Optionally the `preScript` Lua
 * script is run when registering the repeated script and the `postScript` is run when
 * unregistering it or when the application closes.
 * If the `timeout` is 0, the script will be executed every frame.
 * The `printToLog` parameter determines whether the `script`, `preScript`, or
 * `postScript` are printed to the script log. he `identifier` has to be a unique name
 * that cannot have been used to register a repeated script before. A registered script is
 * removed with the #removeRepeatedScript function.
 */
[[codegen::luawrap]] void registerRepeatedScript(std::string identifier,
                                                 std::string script, double timeout = 0.0,
                                                 std::string preScript = "",
                                                 std::string postScript = "",
                                                 bool printToLog = false)
{
    global::scriptEngine->registerRepeatedScript(
        std::move(identifier),
        std::move(script),
        timeout,
        std::move(preScript),
        std::move(postScript),
        ScriptEngine::ShouldBeLogged(printToLog)
    );
}

/**
 * Removes a previously registered repeated script (see #registerRepeatedScript).
 */
[[codegen::luawrap]] void removeRepeatedScript(std::string identifier) {
    global::scriptEngine->removeRepeatedScript(identifier);
}

/**
 * Schedules a `script` to be run in `delay` seconds. The delay is measured in wallclock
 * time, which is seconds that occur in the real world, not in relation to the in-game
 * time.
 */
[[codegen::luawrap]] void scheduleScript(std::string script, double delay) {
    global::scriptEngine->scheduleScript(std::move(script), delay);
}

} // namespace

#include "scriptengine_lua_codegen.cpp"
