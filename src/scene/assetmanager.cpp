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

#include <openspace/scene/assetmanager.h>

#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/events/event.h>
#include <openspace/events/eventengine.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/logging/logmanager.h>
#include <openspace/lua/lua_helper.h>
#include <openspace/lua/luastate.h>
#include <openspace/scene/asset.h>
#include <openspace/scene/jasset.h>
#include <openspace/scene/profile.h>
#include <openspace/scripting/lualibrary.h>
#include <openspace/util/resourcesynchronization.h>
#include <algorithm>
#include <string_view>
#include <utility>

#include "assetmanager_lua.inl"

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "AssetManager";

    constexpr const char* AssetGlobalVariableName = "asset";

    constexpr const char* ExportsTableName = "_exports";
    constexpr const char* AssetTableName = "_asset";

    enum class PathType {
        /// Specified as a path relative to the requiring asset
        RelativeToAsset,
        /// Specified as a path relative to the root folder
        RelativeToAssetRoot,
        /// Specified as an absolute path
        Absolute,
        /// Specified as a path that starts with a token
        Tokenized
    };

    PathType classifyPath(const std::string& path) {
        if (path.size() > 2 && path[0] == '.' && path[1] == '/') {
            return PathType::RelativeToAsset;
        }
        if (path.size() > 3 && path[0] == '.' && path[1] == '.' && path[2] == '/') {
            return PathType::RelativeToAsset;
        }
        if (path.size() > 3 && path[1] == ':' && (path[2] == '\\' || path[2] == '/')) {
            return PathType::Absolute;
        }
        if (path.size() > 1 && (path[0] == '\\' || path[0] == '/')) {
            return PathType::Absolute;
        }
        if (FileSys.containsToken(path)) {
            return PathType::Tokenized;
        }
        return PathType::RelativeToAssetRoot;
    }

    bool isDataAssetFile(const std::filesystem::path& path) {
        const std::string ext = toLowerCase(path.extension().string());
        return ext == ".geojson" || ext == ".vrt";
    }

    // Generates a wrapper asset for a raw data file that can be required like a regular
    // asset. GeoJson files become a GeoJson layer on the Earth globe and VRT (GDAL
    // virtual raster) files become a color layer on it. The Earth scene graph node must
    // exist by the time the wrapper initializes, i.e. a globe asset has to be loaded
    // before the data file
    std::string dataAssetToLua(const std::filesystem::path& path) {
        const std::string file = path.generic_string();
        const std::string stem = path.stem().string();
        const std::string ext = toLowerCase(path.extension().string());

        std::string add;
        std::string remove;
        std::string description;
        if (ext == ".geojson") {
            add = std::format(
                "openspace.globebrowsing.addGeoJson(Globe, {{ "
                "Identifier = Identifier, Name = [[{}]], File = [[{}]] }})", stem, file
            );
            remove = "openspace.globebrowsing.deleteGeoJson(Globe, Identifier)";
            description = std::format("GeoJson layer loaded from '{}'", file);
        }
        else if (ext == ".vrt") {
            add = std::format(
                "openspace.globebrowsing.addLayer(Globe, \"ColorLayers\", {{ "
                "Identifier = Identifier, Name = [[{}]], FilePath = [[{}]] }})",
                stem, file
            );
            remove =
                "openspace.globebrowsing.deleteLayer(Globe, \"ColorLayers\", Identifier)";
            description = std::format("Color layer loaded from '{}'", file);
        }
        else {
            throw RuntimeError(std::format(
                "Unsupported data asset file '{}'", path
            ));
        }

        return std::format(R"(
local Globe = "Earth"
local Identifier = openspace.makeIdentifier([[{0}]])
asset.onInitialize(function()
  if not openspace.hasSceneGraphNode(Globe) then
    error("Cannot load '{1}': No 'Earth' scene graph node exists. " ..
      "A globe asset must be loaded before this file")
  end
  {2}
end)
asset.onDeinitialize(function()
  if openspace.hasSceneGraphNode(Globe) then
    {3}
  end
end)
asset.export("Globe", Globe)
asset.export("Identifier", Identifier)
asset.meta = {{ Name = [[{0}]], Description = [[{4}]] }}
)",
            stem, file, add, remove, description
        );
    }

    /**
     * Check if \p path belongs to directory of \p root
     *
     * \param path The path to check
     * \param root The root directory to check \p path against
     * \return True if a \p path is belonging to a subdirectory \p root, false otherwise
     */
    bool isSameRoot(const std::filesystem::path& path, const std::filesystem::path& root)
    {
        if (path.root_name() != root.root_name()) {
            return false;
        }

        const std::filesystem::path relativePath = std::filesystem::relative(path, root);
        return relativePath.empty() || *relativePath.begin() != "..";
    }

    struct [[codegen::Dictionary(AssetMeta)]] Parameters {
        // The user-facing name of the asset. It should describe to the user what they can
        // expect when loading the asset into a profile.
        std::optional<std::string> name;

        // A version number for this specific asset. It is recommended to use SemVer for
        // the versioning. The versioning used here does not have to correspond to any
        // versioning information provided by OpenSpace.
        std::optional<std::string> version;

        // A user-facing description of the asset explaining what the contents are, where
        // the data has been acquired from and what a user can do or see with this asset.
        // This might also provide additional URLs for a user to read more details about
        // the content of this asset.
        std::optional<std::string> description;

        // The name of the author for this asset file.
        std::optional<std::string> author;

        // A representative URL for this asset as chosen by the asset author. This might
        // be a URL to the research group that provided the data, the personal URL of the
        // author, or a webpage for the group that is responsible for this asset.
        std::optional<std::string> url [[codegen::key("URL")]];

        // The license information under which this asset is released. For suggestions on
        // potential licenses, see https://opensource.org/licenses but we suggest the MIT
        // or BSD 2-Clause or BSD 3-Clause license.
        std::optional<std::string> license;

        // A list of all identifiers that are exposed by this asset. This list is needed
        // to populate the descriptions in the main user interface.
        std::optional<std::vector<std::string>> identifiers [[codegen::identifier()]];
    };
} // namespace
#include "assetmanager_codegen.cpp"

namespace openspace {

AssetManager::AssetManager(lua::LuaState* state, std::filesystem::path assetRootDirectory)
    : _assetRootDirectory(std::move(assetRootDirectory))
    , _luaState(state)
{
    precondition(state, "Lua state must not be nullptr");
    _userAssetRootDirectory = absPath("${USER_ASSETS}");

    // Create _assets table
    lua_newtable(*_luaState);
    _assetsTableRef = luaL_ref(*_luaState, LUA_REGISTRYINDEX);
    rescanAssetPaths();
}

AssetManager::~AssetManager() {
    _assets.clear();
    luaL_unref(*_luaState, LUA_REGISTRYINDEX, _assetsTableRef);
}

void AssetManager::deinitialize() {
    ZoneScoped;

    // In general, the potential dependencies in the root assets are ordered, which is
    // index 0 might be the parent of 1, but not vice versa. So it is safer to do the
    // order deinitialization in reverse
    while (!_rootAssets.empty()) {
        Asset* asset = _rootAssets.back();
        if (!asset->hasInitializedParent()) {
            asset->deinitialize();
            asset->unload();
        }
        _rootAssets.pop_back();
    }
    notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::RootAssets });
    _toBeDeleted.clear();
}

void AssetManager::runRemoveQueue() {
    ZoneScoped;
    for (const std::string& asset : _assetRemoveQueue) {
        std::filesystem::path path = generateAssetPath(_assetRootDirectory, asset);

        const auto it = std::ranges::find_if(
            _assets,
            [&path](const std::unique_ptr<Asset>& a) { return a->path() == path; }
        );
        if (it == _assets.cend()) {
            LWARNING(std::format("Tried to remove unknown asset '{}'. Skipping", asset));
            continue;
        }

        Asset* a = it->get();
        auto jt = std::ranges::find(_rootAssets, a);
        if (jt == _rootAssets.cend()) {
            // Trying to remove an asset from the middle of the tree might have some
            // unexpected behavior since if we were to remove an asset with children, we
            // would have to unload those children as well. Also, we don't know if that
            // Asset's parents are actually requiring the asset we are about to remove so
            // we might break things horribly for people.
            // We should figure out a way to fix this without reintroducing the
            // require/request confusion, but until then, we'll prohibit removing non-root
            // assets

            LWARNING("Tried to remove an asset that was not on the root level. Skipping");
            continue;
        }

        _rootAssets.erase(jt);
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::RootAssets });
        // Even though we are removing a root asset, we might not be the only person that
        // is interested in the asset, so we can only deinitialize it if we were, in fact,
        // the only person, meaning that the asset never had any parents
        if (!a->hasInitializedParent()) {
            a->deinitialize();
        }
        if (!a->hasLoadedParent()) {
            a->unload();
        }
        global::profile->removeAsset(asset);
    }
    _assetRemoveQueue.clear();
}

void AssetManager::runAddQueue() {
    ZoneScoped;
    for (const std::string& asset : _assetAddQueue) {
        const std::filesystem::path path = generateAssetPath(_assetRootDirectory, asset);
        Asset* a = nullptr;
        try {
            a = retrieveAsset(path, "");
        }
        catch (const RuntimeError& e) {
            LERRORC(e.component, e.message);
            continue;
        }

        const auto it = std::ranges::find(_rootAssets, a);
        if (it != _rootAssets.cend()) {
            // Do nothing if the asset has already been requested on a root level. Even if
            // another asset has already required this asset, calling `load`,
            // `startSynchronization`, etc on it are still fine since all of those
            // functions bail out early if they already have been called before
            continue;
        }

        a->load(nullptr);
        if (a->isFailed()) {
            // The loading might fail because of any number of reasons, most likely of
            // them some Lua syntax error
            continue;
        }
        _rootAssets.push_back(a);
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::RootAssets });
        a->startSynchronizations();

        _toBeInitialized.push_back(a);
        global::profile->addAsset(asset);
    }
    _assetAddQueue.clear();
}

void AssetManager::update() {
    ZoneScoped;
    // Delete all the assets that have been marked for deletion in the previous frame
    {
        ZoneScopedN("Deleting assets");

        _toBeDeleted.clear();
    }

    // Initialize all assets that have been loaded and synchronized but that not yet
    // initialized
    for (auto it = _toBeInitialized.cbegin(); it != _toBeInitialized.cend(); it++) {
        ZoneScopedN("Initializing queued assets");
        Asset* a = *it;

        if (a->isFailed()) {
            _toBeInitialized.erase(it);
            global::eventEngine->publishEvent<EventAssetLoading>(
                a->path().string(),
                EventAssetLoading::State::Error
            );
            updateAssetState(a->path(), EventAssetLoading::State::Error);
            break;
        }

        if (!a->isSynchronized()) {
            // nothing to do here
            continue;
        }

        if (!a->isInitialized()) {
            a->initialize();
        }

        // We are only doing one asset per frame to keep the loading screen working a bit
        // smoother, so we remove the current one and then break out of the loop
        _toBeInitialized.erase(it);

        // OBS: This can't be replaced with a (get the first one and then bail) as the
        // first asset in the list might wait for its child later in the list to finished.
        // So if we check the first one over and over again, we'll be in an infinite loop
        break;
    }

    // Remove assets
    runRemoveQueue();
    // Add all assets that have been queued for loading since the last `update` call
    runAddQueue();

    // Change state based on synchronizations. If any of the unfinished synchronizations
    // has finished since the last call of this function, we should notify the assets and
    // remove the synchronization from the list of unfinished ones so that we don't need
    // to check as much next time around
    for (auto it = _unfinishedSynchronizations.begin();
         it != _unfinishedSynchronizations.end();)
    {
        SyncItem* si = *it;
        if (si->synchronization->isResolved()) {
            for (Asset* a : si->assets) {
                a->setSynchronizationStateResolved();
            }
            it = _unfinishedSynchronizations.erase(it);
        }
        else if (si->synchronization->isRejected()) {
            LERROR(std::format(
                "Failed to synchronize resource '{}'", si->synchronization->name()
            ));
            for (Asset* a : si->assets) {
                a->setSynchronizationStateRejected();
            }
            it = _unfinishedSynchronizations.erase(it);
        }
        else {
            it++;
        }
    }
}

void AssetManager::add(const std::string& path) {
    precondition(!path.empty(), "Path must not be empty");
    // First check if the path is already in the remove queue. If so, remove it from there
    _assetRemoveQueue.remove(path);
    _assetAddQueue.push_back(path);
}

void AssetManager::remove(const std::string& path) {
    precondition(!path.empty(), "Path must not be empty");
    // First check if the path is already in the add queue. If so, remove it from there
    _assetAddQueue.remove(path);
    _assetRemoveQueue.push_back(path);
}

void AssetManager::reload(const std::string& path) {
    precondition(!path.empty(), "Path must not be empty");
    _assetRemoveQueue.push_back(path);
    _assetAddQueue.push_back(path);
}

std::vector<const Asset*> AssetManager::allAssets() const {
    std::vector<const Asset*> res;
    res.reserve(_assets.size());
    for (const std::unique_ptr<Asset>& asset : _assets) {
        res.push_back(asset.get());
    }
    return res;
}

std::vector<const Asset*> AssetManager::rootAssets() const {
    std::vector<const Asset*> res;
    res.reserve(_rootAssets.size());
    for (Asset* asset : _rootAssets) {
        res.push_back(asset);
    }
    return res;
}

std::vector<const ResourceSynchronization*> AssetManager::allSynchronizations() const {
    std::vector<const ResourceSynchronization*> res;
    res.reserve(_synchronizations.size());
    using K = std::string;
    using V = std::unique_ptr<SyncItem>;
    for (const std::pair<const K, V>& p : _synchronizations) {
        res.push_back(p.second->synchronization.get());
    }
    return res;
}

bool AssetManager::isRootAsset(const Asset* asset) const {
    auto it = std::ranges::find(_rootAssets, asset);
    return it != _rootAssets.end();
}

bool AssetManager::loadAsset(Asset* asset, Asset* parent) {
    precondition(asset, "Asset must not be nullptr");

    const int top = lua_gettop(*_luaState);

    setCurrentAsset(asset);
    defer {
        lua_settop(*_luaState, top);
        setCurrentAsset(parent);
    };

    if (!std::filesystem::is_regular_file(asset->path())) {
        LERROR(std::format(
            "Could not load asset '{}': File does not exist", asset->path())
        );
        return false;
    }
    const bool isRegularAsset = asset->path().extension() == ".asset";
    const bool isJasset = asset->path().extension() == ".jasset";
    const bool isDataAsset = isDataAssetFile(asset->path());
    if (!(isRegularAsset || isJasset || isDataAsset)) {
        LERROR(std::format(
            "Could not load asset '{}': Unknown extension. Supported extensions are "
            "'.asset', '.jasset', '.geojson', and '.vrt'", asset->path())
        );
        return false;
    }

    try {
        if (isRegularAsset) {
            lua::runScriptFile(*_luaState, asset->path());
        }
        else if (isJasset) {
            std::string jassetString = jassetToLua(asset->path());
            lua::runScript(*_luaState, jassetString);
        }
        else if (isDataAsset) {
            std::string dataAssetString = dataAssetToLua(asset->path());
            lua::runScript(*_luaState, dataAssetString);
        }
    }
    catch (const lua::LuaRuntimeException& e) {
        LERROR(std::format("Could not load asset '{}': {}", asset->path(), e.message));
        global::eventEngine->publishEvent<EventAssetLoading>(
            asset->path().string(),
            EventAssetLoading::State::Error
        );
        updateAssetState(asset->path(), EventAssetLoading::State::Error);
        return false;
    }
    catch (const RuntimeError& e) {
        LERRORC(e.component, e.message);
        global::eventEngine->publishEvent<EventAssetLoading>(
            asset->path().string(),
            EventAssetLoading::State::Error
        );
        updateAssetState(asset->path(), EventAssetLoading::State::Error);
        return false;
    }

    // Extract meta information from the asset file if it was provided
    lua_getglobal(*_luaState, AssetGlobalVariableName);
    assert_msg(lua_istable(*_luaState, -1), "Expected 'asset' table");
    lua_getfield(*_luaState, -1, "meta");
    const Dictionary metaDict = lua::luaDictionaryFromState(*_luaState);
    if (!metaDict.isEmpty()) {
        const Parameters p = codegen::bake<Parameters>(metaDict);

        Asset::MetaInformation meta = {
            .name = p.name.value_or(""),
            .version = p.version.value_or(""),
            .description = p.description.value_or(""),
            .author = p.author.value_or(""),
            .url = p.url.value_or(""),
            .license = p.license.value_or(""),
            .identifiers = p.identifiers.value_or(std::vector<std::string>())
        };

        // We need to do this as the asset might have 'export'ed identifiers before
        // defining the meta table.  Therefore the meta information already contains some
        // identifiers that we don't want to throw away
        if (asset->metaInformation().has_value() &&
            !asset->metaInformation()->identifiers.empty())
        {
            std::vector<std::string> ids = asset->metaInformation()->identifiers;
            meta.identifiers.insert(meta.identifiers.end(), ids.begin(), ids.end());
        }
        asset->setMetaInformation(std::move(meta));
    }

    return true;
}

void AssetManager::unloadAsset(Asset* asset) {
    precondition(asset, "Asset must not be nullptr");

    for (const int ref : _onInitializeFunctionRefs[asset]) {
       luaL_unref(*_luaState, LUA_REGISTRYINDEX, ref);
    }
    _onInitializeFunctionRefs[asset].clear();

    for (const int ref : _onDeinitializeFunctionRefs[asset]) {
        luaL_unref(*_luaState, LUA_REGISTRYINDEX, ref);
    }
    _onDeinitializeFunctionRefs[asset].clear();

    // Tear down asset lua table
    const int top = lua_gettop(*_luaState);
    // Push the global table of AssetInfos to the lua stack
    lua_rawgeti(*_luaState, LUA_REGISTRYINDEX, _assetsTableRef);
    const int globalTableIndex = lua_gettop(*_luaState);

    lua::push(*_luaState, lua::nil_t());

    // Clear entry from global asset table (pushed to the Lua stack earlier)
    const std::string path = asset->path().string();
    lua_setfield(*_luaState, globalTableIndex, path.c_str());
    lua_settop(*_luaState, top);


    const auto it = std::ranges::find_if(
        _assets,
        [&asset](const std::unique_ptr<Asset>& a) { return a.get() == asset; }
    );
    if (it != _assets.end()) {
        // Instead of deleting the asset directly, we are moving it into a to-delete queue
        // as this unloadAsset function is called from the asset that we are manipulating
        // right now. And deleting the asset while we are in a function of the same asset
        // might be painful
        _toBeDeleted.push_back(std::move(*it));
        _assets.erase(it);
        global::eventEngine->publishEvent<EventAssetLoading>(
            asset->path().string(),
            EventAssetLoading::State::Unloaded
        );
        updateAssetState(asset->path(), EventAssetLoading::State::Unloaded);
    }
}

void AssetManager::setUpAssetLuaTable(Asset* asset) {
    // Set up Lua table:
    // AssetInfo
    // |- Exports (table<name, exported data>)
    // |- Asset
    // |  |- resource
    // |  |- require
    // |  |- exists
    // |  |- export
    // |  |- onInitialize
    // |  |- onDeinitialize
    // |  |- directory
    // |  |- filePath
    // |  |- enabled
    // |- Dependents (table<dependent, Dependency dep>)
    //
    // where Dependency is a table:
    // Dependency
    // |- onInitialize
    // |- onDeinitialize

    const int top = lua_gettop(*_luaState);

    // Push the global table of AssetInfos
    lua_rawgeti(*_luaState, LUA_REGISTRYINDEX, _assetsTableRef);
    const int globalTableIndex = lua_gettop(*_luaState);

    // Create a AssetInfo table for the current asset
    lua_newtable(*_luaState);
    const int assetInfoTableIndex = lua_gettop(*_luaState);

    // Register empty Exports table for the current asset
    // (string => exported object)
    lua_newtable(*_luaState);
    lua_setfield(*_luaState, assetInfoTableIndex, ExportsTableName);

    // Create Asset table
    // (string => Lua functions)
    lua_newtable(*_luaState);
    const int assetTableIndex = lua_gettop(*_luaState);

    // Register local resource function
    // string resource(string path or table)
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            lua::checkArgumentsAndThrow(L, { 0, 1 }, "lua::resource");

            if (lua::hasValue<Dictionary>(L)) {
                const Dictionary d = lua::value<Dictionary>(L);
                std::unique_ptr<ResourceSynchronization> s =
                    ResourceSynchronization::createFromDictionary(d);

                const std::string uid = std::format(
                    "{}/{}", d.value<std::string>("Type"), s->generateUid()
                );
                SyncItem* syncItem = nullptr;
                auto it = manager->_synchronizations.find(uid);
                if (it == manager->_synchronizations.end()) {
                    auto si = std::make_unique<SyncItem>();
                    si->synchronization = std::move(s);
                    si->assets.push_back(thisAsset);
                    syncItem = si.get();
                    manager->_synchronizations[uid] = std::move(si);
                }
                else {
                    syncItem = it->second.get();
                    syncItem->assets.push_back(thisAsset);
                }

                if (!syncItem->synchronization->isResolved()) {
                    manager->_unfinishedSynchronizations.push_back(syncItem);
                }

                thisAsset->addSynchronization(syncItem->synchronization.get());
                std::filesystem::path path = syncItem->synchronization->directory();
                path += std::filesystem::path::preferred_separator;
                lua::push(L, path);
            }
            else if (lua::hasValue<std::optional<std::string>>(L)) {
                auto [name] = lua::values<std::optional<std::string>>(L);
                const std::filesystem::path path =
                    name.has_value() ?
                    thisAsset->path().parent_path() / *name :
                    thisAsset->path().parent_path();
                lua::push(L, path);
            }
            else {
                lua::luaError(L, "Invalid parameter");
            }

            return 1;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "resource");

    // @DEPRECATED(abock) This should be removed after 0.20.0
    lua::push(*_luaState, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            LWARNING(
                "'asset.localResource' has been deprecrated and should be replaced with "
                "'asset.resource' instead. No change to the parameters are needed"
            );

            Asset* thisAsset = lua::userData<Asset>(L, 1);
            lua::checkArgumentsAndThrow(L, { 0, 1 }, "lua::resource");

            auto [name] = lua::values<std::optional<std::string>>(L);
            const std::filesystem::path path =
                name.has_value() ?
                thisAsset->path().parent_path() / *name :
                thisAsset->path().parent_path();
            lua::push(L, path);

            return 1;
        },
        1
    );
    lua_setfield(*_luaState, assetTableIndex, "localResource");

    // @DEPRECATED(abock) This should be removed after 0.20.0
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            LWARNING(
                "'asset.syncedResource' has been deprecrated and should be replaced with "
                "'asset.resource' instead. No change to the parameters are needed"
            );

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            lua::checkArgumentsAndThrow(L, { 0, 1 }, "lua::resource");

            const Dictionary d = lua::value<Dictionary>(L);
            std::unique_ptr<ResourceSynchronization> s =
                ResourceSynchronization::createFromDictionary(d);

            const std::string uid = d.value<std::string>("Type") + "/" + s->generateUid();
            SyncItem* syncItem = nullptr;
            auto it = manager->_synchronizations.find(uid);
            if (it == manager->_synchronizations.end()) {
                auto si = std::make_unique<SyncItem>();
                si->synchronization = std::move(s);
                si->assets.push_back(thisAsset);
                syncItem = si.get();
                manager->_synchronizations[uid] = std::move(si);
            }
            else {
                syncItem = it->second.get();
                syncItem->assets.push_back(thisAsset);
            }

            if (!syncItem->synchronization->isResolved()) {
                manager->_unfinishedSynchronizations.push_back(syncItem);
            }

            thisAsset->addSynchronization(syncItem->synchronization.get());
            std::filesystem::path path = syncItem->synchronization->directory();
            path += std::filesystem::path::preferred_separator;
            lua::push(L, path);

            return 1;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "syncedResource");

    // Register require function
    // Asset require(string path, bool? explicitEnable = true)
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* parent = lua::userData<Asset>(L, 2);

            lua::checkArgumentsAndThrow(L, { 1, 2 }, "lua::require");
            auto [assetName, explicitEnable] =
                lua::values<std::string, std::optional<bool>>(L);

            const std::filesystem::path path = manager->generateAssetPath(
                parent->path().parent_path(),
                assetName
            );
            Asset* dependency = manager->retrieveAsset(
                path,
                parent->path(),
                explicitEnable
            );
            if (!dependency) {
                return lua::luaError(
                    L,
                    std::format("Asset '{}' not found", assetName)
                );
            }
            // this = parent ;  child = dependency
            if (parent->isLoaded()) {
                return lua::luaError(
                    L,
                    "Cannot require child asset when already loaded"
                );

            }

            if (parent == dependency) {
                return lua::luaError(L, "Asset required itself");
            }

            if (dependency->isFailed()) {
                return 0;
            }

            dependency->load(parent);
            if (dependency->isLoaded()) {
                if (parent->isSynchronized()) {
                    dependency->startSynchronizations();
                }
                parent->require(dependency);
            }

            // Get the exports table
            lua_rawgeti(L, LUA_REGISTRYINDEX, manager->_assetsTableRef);
            const std::string p = dependency->path().string();
            lua_getfield(L, -1, p.c_str());
            lua_getfield(L, -1, ExportsTableName);
            return 1;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "require");

    // Register exists function
    // bool exists(string path)
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            lua::checkArgumentsAndThrow(L, 1, "lua::exists");
            const std::string name = lua::value<std::string>(L);

            const std::filesystem::path path = manager->generateAssetPath(
                thisAsset->path().parent_path(),
                name
            );

            lua::push(L, std::filesystem::is_regular_file(path));
            return 1;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "exists");

    // Register export-dependency function
    // export(string key, any value)
    // or export(table value) with table.Identifier being defined and a string
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            const int n = lua::checkArgumentsAndThrow(
                L,
                { 1 , 2 },
                "lua::exportAsset"
            );
            std::string exportName;
            std::string identifier;
            int targetLocation = 0;
            if (n == 1) {
                const Dictionary d = lua::value<Dictionary>(L, 1, lua::PopValue::No);
                if (!d.hasValue<std::string>("Identifier")) {
                    return lua::luaError(
                        L,
                        "Table being exported does not have an Identifier necessary to "
                        "generate the export key automatically"
                    );
                }
                identifier = d.value<std::string>("Identifier");
                exportName = identifier;
                targetLocation = 1;
            }
            else if (n == 2) {
                exportName = lua::value<std::string>(L, 1, lua::PopValue::No);
                targetLocation = 2;

                if (lua_type(L, targetLocation) == LUA_TTABLE) {
                    // The second argument might be anything and we only try to extract
                    // the identifier if it actually is a table *and* if that table
                    // contains the 'Identifier' key

                    const Dictionary d = lua::value<Dictionary>(L, 2, lua::PopValue::No);

                    if (d.hasValue<std::string>("Identifier")) {
                        identifier = d.value<std::string>("Identifier");
                    }
                }
            }
            else {
                throw MissingCaseException();
            }


            lua_rawgeti(L, LUA_REGISTRYINDEX, manager->_assetsTableRef);
            const std::string path = thisAsset->path().string();
            lua_getfield(L, -1, path.c_str());
            lua_getfield(L, -1, ExportsTableName);
            const int exportsTableIndex = lua_gettop(L);

            // Push the second argument
            lua_pushvalue(L, targetLocation);
            lua_setfield(L, exportsTableIndex, exportName.c_str());

            // Register registerIdentifierWithMeta function to add meta at runtime
            if (!identifier.empty()) {
                thisAsset->addIdentifier(identifier);
            }

            lua_settop(L, 0);
            return 0;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "export");

    // Register onInitialize function to be called upon asset initialization
    // void onInitialize(function<void()> initializationFunction)
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            lua::checkArgumentsAndThrow(L, 1, "lua::onInitialize");

            const int referenceIndex = luaL_ref(L, LUA_REGISTRYINDEX);
            manager->_onInitializeFunctionRefs[thisAsset].push_back(referenceIndex);

            lua_settop(L, 0);
            return 0;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "onInitialize");

    // Register onDeinitialize function to be called upon asset deinitialization
    // void onDeinitialize(function<void()> deinitializationFunction)
    lua::push(*_luaState, this, asset);
    lua_pushcclosure(
        *_luaState,
        [](lua_State* L) {
            ZoneScoped;

            AssetManager* manager = lua::userData<AssetManager>(L, 1);
            Asset* thisAsset = lua::userData<Asset>(L, 2);
            lua::checkArgumentsAndThrow(L, 1, "lua::onDeinitialize");

            const int referenceIndex = luaL_ref(L, LUA_REGISTRYINDEX);
            manager->_onDeinitializeFunctionRefs[thisAsset].push_back(referenceIndex);

            lua_settop(L, 0);
            return 0;
        },
        2
    );
    lua_setfield(*_luaState, assetTableIndex, "onDeinitialize");

    // Register directory constant
    // string directory
    lua::push(*_luaState, asset->path().parent_path());
    lua_setfield(*_luaState, assetTableIndex, "directory");

    // Register filePath constant
    // string filePath
    lua::push(*_luaState, asset->path());
    lua_setfield(*_luaState, assetTableIndex, "filePath");

    // Register enabled state
    // bool enabled
    lua::push(*_luaState, asset->explicitEnabled().value_or(true));
    lua_setfield(*_luaState, assetTableIndex, "enabled");

    // Attach Asset table to AssetInfo table
    lua_setfield(*_luaState, assetInfoTableIndex, AssetTableName);

    // Extend global asset info table (pushed to the Lua stack earlier)
    // with this AssetInfo table
    const std::string path = asset->path().string();
    lua_setfield(*_luaState, globalTableIndex, path.c_str());
    lua_settop(*_luaState, top);
}

Asset* AssetManager::retrieveAsset(const std::filesystem::path& path,
                                   const std::filesystem::path& retriever,
                                   std::optional<bool> explicitEnable)
{
    // Check if asset is already loaded
    const auto it = std::ranges::find_if(
        _assets,
        [&path](const std::unique_ptr<Asset>& asset) {
#ifdef WIN32
            // `std::filesystem::path` is case-sensitive, but paths on Windows are not, so
            // we have to compare them in lower-case instead
            std::string p1 = asset->path().string();
            std::ranges::transform(
                p1,
                p1.begin(),
                [](unsigned char c) { return std::tolower(c); }
            );
            std::string p2 = path.string();
            std::ranges::transform(
                p2,
                p2.begin(),
                [](unsigned char c) { return std::tolower(c); }
            );

            return p1 == p2;
#else // ^^^^ WIN32 // !WIN32
            return asset->path() == path;
#endif // WIN32
        }
    );
    if (it != _assets.end()) {
        Asset* a = it->get();
        // We should warn if an asset is requested twice with different enable settings or
        // else the resulting status will depend on the order of asset loading
        if (a->explicitEnabled() != explicitEnable) {
            if (a->firstParent()) {
                // The first request came from another asset, so we can mention it in the
                // error message
                LWARNING(std::format(
                    "Loading asset {0} from {1} with enable state {3} different from "
                    "initial loading from {2} with state {4}. Only {4} will have an "
                    "effect",
                    path, retriever, a->firstParent()->path(),
                    explicitEnable.value_or(true), a->explicitEnabled().value_or(true)
                ));
            }
            else {
                // This can only happen if the asset was loaded from the profile directly,
                // in which case we don't have to warn the user since it won't depend on
                // the load order as it is always guaranteed that the profile assets are
                // loaded first
                assert_msg(
                    std::ranges::find(_rootAssets, a) != _rootAssets.end(),
                    "Asset not loaded from profile"
                );
            }
        }
        return it->get();
    }

    if (!std::filesystem::is_regular_file(path)) {
        if (retriever.empty()) {
            throw RuntimeError(std::format(
                "Could not find asset file '{}' requested by profile", path
            ));
        }
        else {
            throw RuntimeError(std::format(
                "Could not find asset file '{}' requested by '{}'", path, retriever
            ));
        }
    }
    auto asset = std::make_unique<Asset>(*this, path, explicitEnable);
    Asset* res = asset.get();
    setUpAssetLuaTable(res);
    _assets.push_back(std::move(asset));
    return res;
}

void AssetManager::callOnInitialize(Asset* asset) const {
    ZoneScoped;
    ZoneText(asset->path().string().c_str(), asset->path().string().length());
    precondition(asset, "Asset must not be nullptr");

    auto it = _onInitializeFunctionRefs.find(asset);
    if (it == _onInitializeFunctionRefs.end()) {
        return;
    }

    for (const int init : it->second) {
        lua_rawgeti(*_luaState, LUA_REGISTRYINDEX, init);
        if (lua_pcall(*_luaState, 0, 0, 0) != LUA_OK) {
            throw lua::LuaRuntimeException(std::format(
                "When initializing '{}': {}",
                asset->path(),
                lua::value<std::string>(*_luaState, -1)
            ));
        }
        // Clean up the stack, in case the pcall left anything there
        lua_settop(*_luaState, 0);
    }
}

void AssetManager::callOnDeinitialize(Asset* asset) const {
    ZoneScoped;
    precondition(asset, "Asset must not be nullptr");

    auto it = _onDeinitializeFunctionRefs.find(asset);
    if (it == _onDeinitializeFunctionRefs.end()) {
        return;
    }

    for (const int deinit : it->second) {
        lua_rawgeti(*_luaState, LUA_REGISTRYINDEX, deinit);
        if (lua_pcall(*_luaState, 0, 0, 0) != LUA_OK) {
            throw lua::LuaRuntimeException(std::format(
                "When deinitializing '{}': {}",
                asset->path(),
                lua::value<std::string>(*_luaState, -1)
            ));
        }
        // Clean up stack, in case the pcall left anything there
        lua_settop(*_luaState, 0);
    }
}

void AssetManager::setCurrentAsset(Asset* asset) {
    const int top = lua_gettop(*_luaState);

    if (asset == nullptr) {
        lua::push(*_luaState, lua::nil_t());
        lua_setglobal(*_luaState, AssetGlobalVariableName);
        lua_settop(*_luaState, top);
    }
    else {
        // Set `asset` lua global to point to the current asset table
        lua_rawgeti(*_luaState, LUA_REGISTRYINDEX, _assetsTableRef);
        const std::string path = asset->path().string();
        lua_getfield(*_luaState, -1, path.c_str());
        lua_getfield(*_luaState, -1, AssetTableName);
        lua_setglobal(*_luaState, AssetGlobalVariableName);
        lua_settop(*_luaState, top);
    }
}

std::filesystem::path AssetManager::resolveAssetPath(const std::string& assetPath) const {
    return generateAssetPath(_assetRootDirectory, assetPath);
}

std::filesystem::path AssetManager::generateAssetPath(
                                               const std::filesystem::path& baseDirectory,
                                                       const std::string& assetPath) const
{
    // Support paths that are
    // 1) Relative to baseDirectory (./* or ../*)
    // 3) Absolute paths (*:/* or /*)
    // 2) Relative to the global asset root (*)

    const PathType pathType = classifyPath(assetPath);
    std::filesystem::path prefix;
    if (pathType == PathType::RelativeToAsset) {
        prefix = baseDirectory / "";
    }
    else if (pathType == PathType::RelativeToAssetRoot) {
        prefix = _assetRootDirectory / "";
    }
    // We treat the Absolute and the Tokenized paths the same here since they will
    // behave the same when passed into the `absPath` function

    // Construct the full path including the .asset extension if there is no extension
    std::string fullAssetPath = std::format("{}{}", prefix, assetPath);
    std::filesystem::path path = absPath(fullAssetPath);
    if (std::filesystem::exists(path) && std::filesystem::is_regular_file(path)) {
        return path;
    }

    if (path.extension().empty()) {
        std::filesystem::path pathAsset = path;
        pathAsset.replace_extension(".asset");
        if (std::filesystem::exists(pathAsset) &&
            std::filesystem::is_regular_file(pathAsset))
        {
            return pathAsset;
        }

        std::filesystem::path pathJasset = path;
        pathJasset.replace_extension(".jasset");
        if (std::filesystem::exists(pathJasset) &&
            std::filesystem::is_regular_file(pathJasset))
        {
            return pathJasset;
        }
    }

    // We don't check whether the file exists here as the error will be more
    // comprehensively logged by Lua either way
    return absPath(fullAssetPath);
}

void AssetManager::updateAssetState(const std::filesystem::path& path,
                                    EventAssetLoading::State state)
{
    const std::string key = path.generic_string();
    _assetStates[key] = state;

    AssetTreeChange change = {
        .type = AssetTreeChange::MessageType::AssetState,
        .statePath = key,
        .state = state
    };
    notifyAssetTreeSubscribers(change);

    if (classifyAssetPath(path) != AssetPathLocation::Other) {
        return;
    }

    // We may need to update the `otherAssetPaths` list
    const auto it = std::ranges::find(_otherAssetPaths, path);
    const bool alreadyTracked = it != _otherAssetPaths.end();

    // If we we're tracking a now unloaded asset, we need to remove it and notify
    if (state == EventAssetLoading::State::Unloaded && alreadyTracked) {
        _otherAssetPaths.erase(it);
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::Other });
    }

    // If the asset is loading, has finished loading or errored out and we were not
    // already tracking it - add it to the list and notify
    if (state != EventAssetLoading::State::Unloaded && !alreadyTracked) {
        _otherAssetPaths.push_back(path);
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::Other });
    }
}

size_t AssetManager::subscribeAssetTree(AssetTreeCallback callback) {
    const size_t id = _nextAssetTreeSubscriptionId++;
    _assetTreeSubscribers[id] = std::move(callback);
    return id;
}

void AssetManager::unsubscribeAssetTree(size_t id) {
    _assetTreeSubscribers.erase(id);
}

void AssetManager::notifyAssetTreeSubscribers(const AssetTreeChange& change) const {
    for (auto& [_, callback] : _assetTreeSubscribers) {
        callback(change);
    }
}

void AssetManager::rescanAssetPaths() {
    auto scanAssets = [](const std::filesystem::path& root) {
        return filesystem::walkDirectory(
            root,
            filesystem::Recursive::Yes,
            filesystem::Sorted::Yes,
            [](const std::filesystem::path& p) {
                return (
                    std::filesystem::is_regular_file(p) &&
                    (p.extension() == ".asset" || p.extension() == ".jasset")
                );
            }
        );
    };

    std::vector<std::filesystem::path> newShipped = scanAssets(_assetRootDirectory);
    std::vector<std::filesystem::path> newUser = scanAssets(_userAssetRootDirectory);

    const bool shippedChanged = newShipped != _shippedAssetPaths;
    const bool userChanged = newUser != _userAssetPaths;

    _shippedAssetPaths = std::move(newShipped);
    _userAssetPaths = std::move(newUser);

    if (shippedChanged) {
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::Shipped });
    }
    if (userChanged) {
        notifyAssetTreeSubscribers({ AssetTreeChange::MessageType::User });
    }
}

AssetManager::AssetPathLocation
AssetManager::classifyAssetPath(const std::filesystem::path& path) const
{
    if (isSameRoot(path, _assetRootDirectory)) {
        return AssetPathLocation::Shipped;
    }
    if (isSameRoot(path, _userAssetRootDirectory)) {
        return AssetPathLocation::User;
    }
    return AssetPathLocation::Other;
}

std::vector<std::filesystem::path> AssetManager::shippedAssetPaths() const {
    return _shippedAssetPaths;
}

std::vector<std::filesystem::path> AssetManager::userAssetPaths() const {
    return _userAssetPaths;
}

std::vector<std::filesystem::path> AssetManager::otherAssetPaths() const {
    return _otherAssetPaths;
}

std::vector<std::filesystem::path> AssetManager::rootAssetPaths() const {
    std::vector<std::filesystem::path> result;
    result.reserve(_rootAssets.size());
    for (const Asset* a : _rootAssets) {
        result.push_back(a->path());
    }
    return result;
}

std::unordered_map<std::string, EventAssetLoading::State>
AssetManager::assetStates() const
{
    return _assetStates;
}

std::string AssetManager::tokenizePath(const std::filesystem::path& path) const {
    const AssetPathLocation location = classifyAssetPath(path);
    if (location == AssetPathLocation::Shipped) {
        const std::filesystem::path relative =
            std::filesystem::relative(path, _assetRootDirectory);
        return std::format("{}/{}", "${ASSETS}", relative.generic_string());
    }
    if (location == AssetPathLocation::User) {
        const std::filesystem::path relative =
            std::filesystem::relative(path, _userAssetRootDirectory);
        return std::format("{}/{}", "${USER_ASSETS}", relative.generic_string());
    }
    return path.generic_string();
}

LuaLibrary AssetManager::luaLibrary() {
    return {
        "asset",
        {
            codegen::lua::Add,
            codegen::lua::Remove,
            codegen::lua::Reload,
            codegen::lua::RemoveAll,
            codegen::lua::IsLoaded,
            codegen::lua::AllAssets,
            codegen::lua::RootAssets,
            codegen::lua::Parents
        }
    };
}

} // namespace openspace
