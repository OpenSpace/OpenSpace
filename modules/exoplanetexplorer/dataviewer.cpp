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

#include <modules/exoplanetexplorer/dataviewer.h>

#include <modules/exoplanetexplorer/dataloader.h>
#include <modules/exoplanetexplorer/exoplanetexplorermodule.h>
#include <modules/exoplanetexplorer/util/columnfilter.h>
#include <modules/exoplanetexplorer/util/datahelper.h>
#include <modules/exoplanetexplorer/views/viewhelper.h>
#include <modules/imgui/include/imgui_include.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/globalscallbacks.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/glm.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/dictionaryluaformatter.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/navigation/navigationhandler.h>
#include <openspace/query/query.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/scripting/scriptengine.h>

#include <algorithm>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <set>
#include <stdexcept>
#include <string_view>

#include <chrono>

#ifdef WIN32
#include <Windows.h>
#else // WIN32
#include <iomanip>
#include <sstream>
#include <sys/time.h>
#endif // WIN32


#include <implot.h>

//#define SHOW_IMGUI_HELPERS

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "ExoplanetsDataViewer";

    // @TODO (2026-10-19, emmbr) Use a web-hosted webpage, once we've figured how to host
    // the data over HTTPS. For now, let OpenSpace host the webpage
    //constexpr char WebpageLink[] = "https://research.openspaceproject.com/exoplanetexplorer/1/";
    constexpr char WebpageLink[] = "http://localhost:4680/exoplanetexplorer/web/";

    constexpr std::string_view AboutTheTool =
        "This is a research tool under development and we are currently \n"
        "looking for feedback from users. This feedback will be included \n"
        "in our scientific publication covering the tool. \n"
        "\n"
        "Thank you for taking the time to trying it out, and please do not \n"
        "hesitate to reach out with any questions, input or feedback";

    constexpr char GetInTouchLink[] =
        "https://data.openspaceproject.com/release/ExoplanetExplorer/misc/get_in_touch";

    bool hasTag(const openspace::SceneGraphNode* node, std::string_view tag) {
        if (!node) {
            return false;
        }
        const std::vector<std::string>& tags = node->tags();

        return std::find(tags.begin(), tags.end(), tag) != std::end(tags);
    };

    // Stolen from Log.cpp. // TODO: move to some util file in the module
    std::string timeString() {
#ifdef WIN32
        SYSTEMTIME t = {};
        GetLocalTime(&t);

        return std::format(
            "{:0>2}:{:0>2}:{:0>2}.{:0<3}", t.wHour, t.wMinute, t.wSecond, t.wMilliseconds
        );
#else
        struct timeval t;
        gettimeofday(&t, nullptr);
        tm* m = gmtime(&t.tv_sec);

        return std::format(
            "{:0>2}:{:0>2}:{:0>2}.{:0<3}", m->tm_hour, m->tm_min, m->tm_sec, t.tv_usec / 1000
        );
#endif
    }

    std::string stripSurroundingQuotes(std::string path) {
        trimWhitespace(path);
        trimSurroundingCharacters(path, '\"');
        trimSurroundingCharacters(path, '\'');
        trimWhitespace(path);
        return path;
    };

    constexpr const IntListPropertyInfo ExternalSelectionInfo = {
        .identifier = "ExternalSelection",
        .name = "External Selection from Webpage",
        .description = "Contains the indices of the rows in the data file that should be "
            "included, based on the filtering on the external webpage.",
        .visibility = Visibility::Hidden
    };
}

namespace openspace::exoplanets {

DataViewer::DataViewer(std::string identifier, std::string guiName)
    : PropertyOwner({ std::move(identifier), std::move(guiName) })
    , _glyphHandler(*this)
    , _spatialSelectionHandler()
    , _externalSelection(ExternalSelectionInfo)
{
    _externalSelection.setReadOnly(true);
    addProperty(_externalSelection);

    _externalSelection.onChange([this]() {
        if (_externalSelection.value().empty()) {
            // Selection was cleared. Clear timestamp
            _lastExternalSelectionTimeStamp = "";
        }
        else {
            LINFO("Updated selection from webpage");
            _lastExternalSelectionTimeStamp = timeString();
        }
        _externalSelectionChanged = true;
    });

    // Interaction callbacks. OBS! A bit ugly to handle this separately from ImGui io....
    global::callback::keyboard->emplace_back(
        [&](Key key, KeyModifier, KeyAction action, bool) -> bool {
            bool isCtrl = key == Key::LeftControl;
            if (isCtrl && action == KeyAction::Press) {
                _holdingCtrl = true;
            }
            else if (isCtrl && action == KeyAction::Release) {
                _holdingCtrl = false;
            }
            // Do not capture
            return false;
        }
    );
}

void DataViewer::initializeData() {
    LDEBUG("Initializing dataset from files specified in module");

    try {
        auto mod = global::moduleEngine->module<ExoplanetExplorerModule>();
        const std::filesystem::path settingsJsonPath = mod->dataConfigFile();
        if (settingsJsonPath.empty()) {
            throw std::runtime_error("No dataset settings (.json) file was provided");
        }
        const std::filesystem::path resolvedSettingsJsonPath =
            absPath(settingsJsonPath.string());
        DataSettings settings =
            DataLoader::loadDataSettingsFromJson(resolvedSettingsJsonPath);
        if (settings.dataFile.empty()) {
            throw std::runtime_error("The dataset settings file does not specify a datafile");
        }
        prepareDataLoad(std::move(settings), false, resolvedSettingsJsonPath);
    }
    catch (const std::exception& e) {
        _pendingDataError = e.what();
        LERROR(std::format("Failed to prepare dataset: {}", e.what()));
    }
}

bool DataViewer::loadCsvFile(std::filesystem::path path) {
    DataSettings settings = _dataSettings;
    settings.dataFile = std::move(path);
    settings.dataMapping.nameFromRowIndex = false;
    try {
        return prepareDataLoad(std::move(settings), false, _settingsJsonPath) &&
            !_pendingDataSettings;
    }
    catch (const std::exception& e) {
        _pendingDataError = e.what();
        LERROR(std::format("Failed to prepare dataset: {}", e.what()));
        return false;
    }
}

bool DataViewer::prepareDataLoad(DataSettings settings, bool showMappingPrompt,
                                 std::filesystem::path settingsJsonPath)
{
    if (settings.dataFile.empty()) {
        throw std::invalid_argument("No CSV file was selected");
    }

    _pendingDataError.clear();

    const std::vector<std::string> columns = DataLoader::csvColumnNames(settings.dataFile);

    const std::set<std::string> availableColumns(columns.begin(), columns.end());

    // Warn about configured columns that aren't available, then clear them so they won't be used.
    auto clearMissing = [&availableColumns](ColumnKey& key, std::string_view role) {
        if (!key.empty() && !availableColumns.contains(key)) {
            LWARNING(std::format("Ignoring missing {} column '{}'", role, key));
            key.clear();
        }
    };

    DataSettings::DataMapping& mapping = settings.dataMapping;
    clearMissing(mapping.positionRa, "right ascension");
    clearMissing(mapping.positionDec, "declination");
    clearMissing(mapping.positionDistance, "distance");
    clearMissing(mapping.positionX, "Galactic X");
    clearMissing(mapping.positionY, "Galactic Y");
    clearMissing(mapping.positionZ, "Galactic Z");
    if (!mapping.nameFromRowIndex) {
        clearMissing(mapping.name, "object name");
    }
    clearMissing(mapping.hostName, "host name");
    clearMissing(mapping.ringSize, "ring size");
    clearMissing(mapping.referenceName, "reference name");
    clearMissing(mapping.referenceLink, "reference link");
    clearMissing(mapping.metallicityRatio, "metallicity ratio");
    clearMissing(mapping.discoveryMethod, "discovery method");
    clearMissing(mapping.inclination, "inclination");
    clearMissing(mapping.stellarInclination, "stellar inclination");

    if (mapping.nameFromRowIndex) {
        std::string generatedName = "name";
        size_t suffix = 1;
        while (availableColumns.contains(generatedName)) {
            generatedName = std::format("name_{}", suffix++);
        }
        mapping.name = generatedName;
    }

    std::erase_if(settings.columnInfo, [&availableColumns](const auto& item) {
        return !availableColumns.contains(item.first);
    });

    auto removeMissingColumns = [&availableColumns](std::vector<ColumnKey>& keys) {
        std::erase_if(keys, [&availableColumns](const ColumnKey& key) {
            return !availableColumns.contains(key);
        });
    };

    removeMissingColumns(settings.systemView.systemColumns);
    removeMissingColumns(settings.systemView.starColumns);
    removeMissingColumns(settings.systemView.planetColumns);

    if (settings.defaultColormapping.has_value() &&
        !availableColumns.contains(settings.defaultColormapping->column))
    {
        settings.defaultColormapping.reset();
    }

    std::erase_if(settings.quickFilterGroups, [&availableColumns](
        const DataSettings::QuickFilterGroup& group
    ) {
        for (const DataSettings::QuickFilter& filter : group.quickFilters) {
            for (const DataSettings::QuickFilter::Filter& clause : filter.filters) {
                if (!availableColumns.contains(clause.column)) {
                    return true;
                }
            }
        }
        return false;
    });

    _pendingDataColumns = columns;
    _pendingDataSettings = std::move(settings);
    _pendingSettingsJsonPath = std::move(settingsJsonPath);
    _pendingUseRowIndexForName = _pendingDataSettings->dataMapping.nameFromRowIndex;

    const DataSettings::DataMapping& pendingMapping = _pendingDataSettings->dataMapping;

    const bool hasRequiredMappings = pendingMapping.positionType ==
        DataSettings::DataMapping::PositionType::Equatorial ?
        (!pendingMapping.positionRa.empty() && !pendingMapping.positionDec.empty() &&
         !pendingMapping.positionDistance.empty()) :
        (!pendingMapping.positionX.empty() && !pendingMapping.positionY.empty() &&
         !pendingMapping.positionZ.empty());

    const bool hasName = pendingMapping.nameFromRowIndex || !pendingMapping.name.empty();

    return showMappingPrompt || !hasRequiredMappings || !hasName || commitPendingDataLoad();
}

bool DataViewer::commitPendingDataLoad() {
    if (!_pendingDataSettings) {
        return false;
    }

    const DataSettings::DataMapping& mapping = _pendingDataSettings->dataMapping;
    const bool hasPositionMappings = mapping.positionType ==
        DataSettings::DataMapping::PositionType::Equatorial ?
        (!mapping.positionRa.empty() && !mapping.positionDec.empty() &&
         !mapping.positionDistance.empty()) :
        (!mapping.positionX.empty() && !mapping.positionY.empty() &&
         !mapping.positionZ.empty());
    if (!hasPositionMappings) {
        _pendingDataError = mapping.positionType ==
            DataSettings::DataMapping::PositionType::Equatorial ?
            "Select right ascension, declination, and distance columns." :
            "Select Galactic X, Galactic Y, and Galactic Z columns.";
        return false;
    }
    if (!mapping.nameFromRowIndex && mapping.name.empty()) {
        _pendingDataError = "Select an object-name column or enable row-index names.";
        return false;
    }

    DataSettings settings = *_pendingDataSettings;
    if (!initializeData(std::move(settings))) {
        return false;
    }
    _settingsJsonPath = std::move(_pendingSettingsJsonPath);
    _pendingSettingsJsonPath.clear();
    _pendingDataSettings.reset();
    _pendingDataColumns.clear();
    _pendingDataError.clear();
    return true;
}

void DataViewer::renderPendingDataMappings() {
    if (!_pendingDataSettings) {
        return;
    }

    const ImGuiViewport* viewport = ImGui::GetMainViewport();
    ImGui::SetNextWindowPos(
        viewport->GetCenter(),
        ImGuiCond_Always,
        ImVec2(0.5f, 0.5f)
    );
    ImGui::SetNextWindowSize(ImVec2(460.f, 0.f), ImGuiCond_Always);
    if (!ImGui::Begin("Map dataset columns", nullptr, ImGuiWindowFlags_AlwaysAutoResize)) {
        ImGui::End();
        return;
    }

    auto renderColumnCombo = [this](const char* label, ColumnKey& selected) {
        const char* preview = selected.empty() ? "Select a column" : selected.c_str();
        bool changed = false;
        if (ImGui::BeginCombo(label, preview)) {
            static ImGuiTextFilter columnFilter;
            if (ImGui::IsWindowAppearing()) {
                ImGui::SetKeyboardFocusHere();
                columnFilter.Clear();
            }
            columnFilter.Draw("##Filter");

            for (const std::string& column : _pendingDataColumns) {
                if (!columnFilter.PassFilter(column.c_str())) {
                    continue;
                }

                const bool isSelected = selected == column;
                if (ImGui::Selectable(column.c_str(), isSelected)) {
                    selected = column;
                    changed = true;
                }
                if (isSelected) {
                    ImGui::SetItemDefaultFocus();
                }
            }
            ImGui::EndCombo();
        }
        return changed;
    };

    DataSettings::DataMapping& mapping = _pendingDataSettings->dataMapping;

    ImGui::SeparatorText("Object Name");

    if (ImGui::Checkbox("Use row index for object name", &_pendingUseRowIndexForName)) {
        mapping.nameFromRowIndex = _pendingUseRowIndexForName;
        if (mapping.nameFromRowIndex) {
            std::set<std::string> availableColumns(
                _pendingDataColumns.begin(), _pendingDataColumns.end()
            );
            std::string generatedName = "name";
            size_t suffix = 1;
            while (availableColumns.contains(generatedName)) {
                generatedName = std::format("name_{}", suffix++);
            }
            mapping.name = generatedName;
        }
        else {
            mapping.name.clear();
        }
    }
    if (!_pendingUseRowIndexForName) {
        mapping.nameFromRowIndex = false;
        renderColumnCombo("Object name", mapping.name);
    }

    ImGui::SeparatorText("Position Mapping");

    const char* coordinateTypes[] = { "RA / Dec / Distance", "Galactic X / Y / Z" };
    int coordinateType = mapping.positionType ==
        DataSettings::DataMapping::PositionType::Equatorial ? 0 : 1;
    if (ImGui::Combo("Position coordinates", &coordinateType, coordinateTypes,
                     IM_ARRAYSIZE(coordinateTypes)))
    {
        mapping.positionType = coordinateType == 0 ?
            DataSettings::DataMapping::PositionType::Equatorial :
            DataSettings::DataMapping::PositionType::GalacticCartesian;
    }

    if (mapping.positionType == DataSettings::DataMapping::PositionType::Equatorial) {
        renderColumnCombo("Right ascension", mapping.positionRa);
        renderColumnCombo("Declination", mapping.positionDec);
        renderColumnCombo("Distance", mapping.positionDistance);
    }
    else {
        renderColumnCombo("Galactic X", mapping.positionX);
        renderColumnCombo("Galactic Y", mapping.positionY);
        renderColumnCombo("Galactic Z", mapping.positionZ);
    }

    const std::string unitPreview = std::format(
        "{} ({})",
        nameForDistanceUnit(mapping.positionUnit),
        abbreviationForDistanceUnit(mapping.positionUnit)
    );
    if (ImGui::BeginCombo("Position distance unit", unitPreview.c_str())) {
        for (DistanceUnit unit : DistanceUnits) {
            const std::string unitName = std::format(
                "{} ({})",
                nameForDistanceUnit(unit),
                abbreviationForDistanceUnit(unit)
            );
            const bool selected = unit == mapping.positionUnit;
            if (ImGui::Selectable(unitName.c_str(), selected)) {
                mapping.positionUnit = unit;
            }
            if (selected) {
                ImGui::SetItemDefaultFocus();
            }
        }
        ImGui::EndCombo();
    }

    if (!_pendingDataError.empty()) {
        ImGui::TextColored(
            view::helper::toImVec4(view::colors::Error),
            "%s",
            _pendingDataError.c_str()
        );
    }

    const bool hasPositionMappings = mapping.positionType ==
        DataSettings::DataMapping::PositionType::Equatorial ?
        (!mapping.positionRa.empty() && !mapping.positionDec.empty() &&
         !mapping.positionDistance.empty()) :
        (!mapping.positionX.empty() && !mapping.positionY.empty() &&
         !mapping.positionZ.empty());

    const bool ready = (mapping.nameFromRowIndex || !mapping.name.empty()) &&
        hasPositionMappings;

    if (ImGui::Button("Load", ImVec2(100.f, 0.f)) && ready) {
        if (!commitPendingDataLoad() && _pendingDataError.empty()) {
            _pendingDataError = "The dataset could not be loaded; check the selected columns.";
        }
    }
    ImGui::SameLine();
    if (ImGui::Button("Cancel", ImVec2(100.f, 0.f))) {
        _pendingDataSettings.reset();
        _pendingSettingsJsonPath.clear();
        _pendingDataColumns.clear();
        _pendingDataError.clear();
    }

    ImGui::End();
}

bool DataViewer::initializeData(DataSettings settings) {
    LINFO("Loading data from file: " + settings.dataFile.string());

    std::vector<ExoplanetItem> data;
    try {
        data = DataLoader::loadData(settings);
    }
    catch (const std::exception& e) {
        _pendingDataError = e.what();
        LERROR(std::format("Failed to load data: {}", e.what()));
        return false;
    }

    if (data.empty()) {
        _pendingDataError = "No data rows were loaded from the CSV file.";
        LERROR("No data was loaded!");
        return false;
    }

    if (_systemViewer) {
        _systemViewer->removeAllExoplanetSystems();
    }

    hideSelectionVolume();
    _glyphHandler.resetHoverLabel();
    _dataSettings = std::move(settings);

    // Set the inclination column to use in the regular exoplanet module to be the same
    // as the one specified in the data settings
    if (!_dataSettings.dataMapping.stellarInclination.empty()) {
        global::scriptEngine->queueScript(std::format(
            "openspace.setPropertyValueSingle('Modules.Exoplanets.StellarInclinationColumn', '{}')",
            _dataSettings.dataMapping.stellarInclination
        ));
    }

    _data = std::move(data);
    _computedColumns.clear();
    _hostIdToPlanetsMap.clear();
    _meanColumnValues.clear();
    _selection.clear();
    _externalSelection = {};

    // Initialize filtered data index list and map of host star to planet indices
    _filteredData.clear();
    _filteredData.reserve(_data.size());
    for (size_t i = 0; i < _data.size(); i++) {
        _filteredData.push_back(i);

        if (!_dataSettings.dataMapping.hostName.empty() && !_data[i].hostName.empty()) {
            _hostIdToPlanetsMap[makeIdentifier(_data[i].hostName)].push_back(i);
        }
    }

    _columns = _columnSelectionView.initializeColumnsFromData(_data, _dataSettings);

    // The other views use the loaded data, so call this afterwards
    _colorMappingView = std::make_unique<ColorMappingView>(*this, _dataSettings);
    _filteringView = std::make_unique<FilteringView>(*this, _dataSettings);
    _systemViewer = std::make_unique<SystemViewer>(*this);
    _tableView = std::make_unique<TableView>(
        *this,
        _columnSelectionView.orderedSelectedColumns()
    );
    _computeColumnsView = std::make_unique<ComputeColumnsView>(*this);
    _spatialSelectionView = std::make_unique<SpatialSelectionView>(*this);
    if (_isGLInitialized) {
        _colorMappingView->initializeGL();
        _spatialSelectionView->initializeGL();
    }

    _currentlyTargettedSystem = std::nullopt;

    LDEBUG("Finished initializing based on dataset");

    // Compute mean values
    for (size_t i = 0; i < _columns.size(); i++) {
        if (!isNumericColumn(i)) {
            continue;
        }
        computeMeanForColumn(_columns[i]);
    }

    _colormapWasChanged = true;
    _filterChanged = true;
    _selectionChanged = true;
    _filterChanged = true;
    _isInitialized = true;

    // This is a bit hacky but correctly formats the loaded data file path to work with
    // Lua. Might be some better way to do it
    Dictionary loadedData;
    loadedData.setValue("path", currentDataFile().string());
    global::scriptEngine->queueScript(std::format(
        "openspace.setPropertyValueSingle('{}', ({}).path)",
        "Modules.ExoplanetExplorer.LoadedDataFile",
        formatLua(loadedData)
    ));

    return true;
}

void DataViewer::initializeGL() {
    _glyphHandler.initializeRenderables();
    _spatialSelectionHandler.initializeRenderables();

    initializeCallbacks();

    _isGLInitialized = true;
    if (_colorMappingView) {
        _colorMappingView->initializeGL();
    }
}

void DataViewer::hideSelectionVolume() {
    if (_spatialSelectionView) {
        _spatialSelectionView->endLassoSession();
    }
    _spatialSelectionHandler.hideSelectionVolume();
}

bool DataViewer::beginLassoGlyphVisibility() {
    return _glyphHandler.beginTemporaryVisibility();
}

void DataViewer::setLassoGlyphVisibility(bool visible) {
    _glyphHandler.setTemporaryVisibility(visible);
}

void DataViewer::endLassoGlyphVisibility() {
    _glyphHandler.endTemporaryVisibility();
}

std::filesystem::path DataViewer::currentDataFile() const {
    return _dataSettings.dataFile;
}

std::variant<const char*, float> DataViewer::columnValue(const ColumnKey& key,
                                                         const ExoplanetItem& item) const
{
    if (auto it = _computedColumns.find(key); it != _computedColumns.end()) {
        return it->second.values.at(static_cast<size_t>(item.id));
    }

    const std::variant<std::string, float>& value = item.dataColumns.at(key);

    if (std::holds_alternative<std::string>(value)) {
        return std::get<std::string>(value).c_str();
    }
    return std::get<float>(value);
}

std::variant<const char*, float> DataViewer::columnValue(const ColumnKey& key,
                                                         size_t rowIndex) const
{
    if (auto it = _computedColumns.find(key); it != _computedColumns.end()) {
        return it->second.values.at(rowIndex);
    }
    return columnValue(key, _data.at(rowIndex));
}

bool DataViewer::isNumericColumn(size_t index) const {
    return  isNumericColumn(_columns[index]);
}

bool DataViewer::isNumericColumn(const ColumnKey& key) const {
    if (_computedColumns.contains(key)) {
        return true;
    }
    assert_msg(_data.size() > 0, "Data size cannot be zero");
    // Test type using the first data point
    std::variant<const char*, float> aValue = columnValue(key, _data.front());
    return std::holds_alternative<float>(aValue);
}

bool DataViewer::hasColumn(const ColumnKey& key) const {
    return std::find(_columns.begin(), _columns.end(), key) != _columns.end();
}

size_t DataViewer::columnIndex(const ColumnKey& key) const {
    for (size_t i = 0; i < _columns.size(); ++i) {
        if (_columns[i] == key) {
            return i;
        }
    }
    LWARNING(std::format(
        "Tried to get index of non-selected column: '{}'", key
    ));
    return 0;
}

const char* DataViewer::columnName(const ColumnKey& key) const {
    if (_computedColumns.contains(key)) {
        return key.c_str();
    }
    return _dataSettings.columnName(key);
}

const char* DataViewer::columnName(size_t columnIndex) const {
    // TODO: validate index
    return columnName(_columns[columnIndex]);
}

bool DataViewer::isNameColumn(const ColumnKey& key) const {
    return key == _dataSettings.nameColumn();
}

std::optional<float> DataViewer::meanValue(const ColumnKey& key) const {
    if (_meanColumnValues.contains(key)) {
        return _meanColumnValues.at(key);
    }
    return std::nullopt;
}

bool DataViewer::hasColumnDescription(const ColumnKey& key) const {
    if (auto it = _computedColumns.find(key); it != _computedColumns.end()) {
        return !it->second.description.empty();
    }
    return _dataSettings.hasDescription(key);
}

const char* DataViewer::columnDescription(const ColumnKey& key) const {
    assert_msg(hasColumnDescription(key), "Must have a description");
    if (auto it = _computedColumns.find(key); it != _computedColumns.end()) {
        return it->second.description.c_str();
    }
    return _dataSettings.description(key).c_str();
}

const std::vector<ExoplanetItem>& DataViewer::data() const {
    return _data;
}

const std::vector<size_t>& DataViewer::currentFiltering() const {
    return _filteredData;
}

const std::vector<ColumnKey>& DataViewer::columns() const {
    return _columns;
}

const std::map<ColumnKey, ComputedColumn>& DataViewer::computedColumns() const {
    return _computedColumns;
}

bool DataViewer::addComputedColumn(ColumnKey key, std::string expression,
                                   std::string description, std::vector<float> values)
{
    if (key.empty() || values.size() != _data.size() ||
        _computedColumns.contains(key) ||
        std::find(_columns.begin(), _columns.end(), key) != _columns.end())
    {
        return false;
    }

    _columns.push_back(std::move(key));
    _computedColumns.emplace(
        _columns.back(),
        ComputedColumn{
            std::move(expression),
            std::move(description),
            std::move(values)
        }
    );
    computeMeanForColumn(_columns.back());
    _columnSelectionView.updateComputedColumns(_computedColumns);
    _tableView->updateColumns(_columnSelectionView.orderedSelectedColumns());
    _filterChanged = true;
    return true;
}

bool DataViewer::removeComputedColumn(const ColumnKey& key) {
    if (!_computedColumns.erase(key)) {
        return false;
    }

    std::erase(_columns, key);
    _meanColumnValues.erase(key);
    _columnSelectionView.updateComputedColumns(_computedColumns);
    _tableView->updateColumns(_columnSelectionView.orderedSelectedColumns());
    _colormapWasChanged = true;
    _filterChanged = true;
    return true;
}

const DataSettings::DataMapping& DataViewer::dataMapping() const {
    return _dataSettings.dataMapping;
}

const DataSettings& DataViewer::dataSettings() const {
    return _dataSettings;
}

bool DataViewer::filterChanged() const {
    return _filterChanged;
}

bool DataViewer::colormapChanged() const {
    return _colormapWasChanged;
}

size_t DataViewer::dataVersion() const {
    return _dataVersion;
}

ColorMappingView* DataViewer::colorMappingView() {
    return _colorMappingView.get();
}

SystemViewer* DataViewer::systemViewer() {
    return _systemViewer.get();
}

TableView* DataViewer::tableView() {
    return _tableView.get();
}

SpatialSelectionView* DataViewer::spatialSelectionView() {
    return _spatialSelectionView.get();
}

void DataViewer::applyCurrentSpatialQueryAsFilter() {
    if (_spatialSelectionView->currentSpatialQuery().has_value()) {
        _filterChanged |= _filteringView->useCurrentSpatialQueryAsFilter();
    }
}

void DataViewer::disableSpatialFiltering() {
    _filterChanged |= _filteringView->disableSpatialFiltering();
}

bool DataViewer::isUsingSpatialFiltering() const {
    return _filteringView->isUsingSpatialFiltering();
}

std::string DataViewer::spatialFilterDescription() const {
    return _filteringView->spatialFilterDescription(*_spatialSelectionView);
}

SpatialSelectionHandler& DataViewer::spatialSelectionHandler() {
    return _spatialSelectionHandler;
}

const SpatialSelectionHandler& DataViewer::spatialSelectionHandler() const {
    return _spatialSelectionHandler;
}

std::vector<size_t> DataViewer::planetsForHost(const std::string& hostIdentifier) const {
    if (!_hostIdToPlanetsMap.contains(hostIdentifier)) {
        return {};
    }
    return _hostIdToPlanetsMap.at(hostIdentifier);
}

const std::unordered_map<std::string, std::vector<size_t>>&
DataViewer::hostPlanetGroups() const
{
    return _hostIdToPlanetsMap;
}

size_t DataViewer::externalSelectionSize() const {
    return _externalSelection.value().size();
}

const std::string& DataViewer::lastExternalSelectionTimestamp() const {
    return _lastExternalSelectionTimeStamp;
}

void DataViewer::clearExternalSelection() {
    // TODO: This should be done though Lua to be synced across all nodes
    _externalSelection = {};
    LINFO("Cleared external selection");
};

const std::vector<size_t>& DataViewer::selection() const {
    return _selection;
}

void DataViewer::setSelection(const std::vector<size_t>& indices) {
    _selection = indices;
    _selectionChanged = true;
}

bool DataViewer::compareColumnValues(const ColumnKey& key, const ExoplanetItem& left,
                                     const ExoplanetItem& right) const
{
    std::variant<const char*, float> leftValue = columnValue(key, left);
    std::variant<const char*, float> rightValue = columnValue(key, right);

    // TODO: make sure they are the same type

    if (std::holds_alternative<const char*>(leftValue) &&
        std::holds_alternative<const char*>(rightValue))
    {
        return !data::caseInsensitiveLessThan(
            std::get<const char*>(leftValue),
            std::get<const char*>(rightValue)
        );
    }
    else if (std::holds_alternative<float>(leftValue) &&
        std::holds_alternative<float>(rightValue))
    {
        return data::compareValuesWithNan(std::get<float>(leftValue), std::get<float>(rightValue));
    }
    else {
        LERROR("Trying to compare mismatching column types");
        return false;
    }
}

void DataViewer::renderStartupInfo() {
    // Always center this window when appearing
    ImVec2 center = ImGui::GetMainViewport()->GetCenter();
    ImGui::SetNextWindowPos(center, ImGuiCond_Always, ImVec2(0.5f, 0.5f));

    ImGuiWindowFlags flags = ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_HorizontalScrollbar;

    ImGui::OpenPopup("We need your help!");
    if (ImGui::BeginPopupModal("We need your help!", NULL, flags)) {
        ImGui::Text("Welcome to the Exoplanet Explorer");
        ImGui::Spacing();
        ImGui::Text(AboutTheTool.data());
        ImGui::Spacing();

        if (ImGui::Button("Get in touch!")) {
            system(std::format("start {}", GetInTouchLink).c_str());
        }
        ImGui::SameLine();
        ImGui::TextDisabled("(opens a webpage in your browser)");
        ImGui::Spacing();
        ImGui::Spacing();

        ImGui::Separator();

        // Ok
        if (ImGui::Button("Continue", ImVec2(120, 0)) ||
            ImGui::IsKeyPressed(ImGuiKey_Enter))
        {
            ImGui::CloseCurrentPopup();
            _shouldOpenInfoWindow = false;
        }
        ImGui::SetItemDefaultFocus();

        ImGui::EndPopup();
    }
}

void DataViewer::initializeCallbacks() {
    Property* anchorProperty =
        global::navigationHandler->orbitalNavigator().property("Anchor");

    if (!anchorProperty) {
        return;
    }

    anchorProperty->onChange([this]() {
        const SceneGraphNode* node =
            global::navigationHandler->orbitalNavigator().anchorNode();

        std::optional<std::string> system = std::nullopt;

        if (hasTag(node, "exoplanet_system")) {
            // Target is an expolanet system => show top menu
            system = node->identifier();
        }
        else if (hasTag(node, "exoplanet_planet")) {
            // The system is the parent
            system = node->parent()->identifier();
        }

        // The system variable contains the identifier of the currently targetted system.
        // To get more matches with the host star names, undo the whitespace to
        // underscore transformation in the identifier
        if (system.has_value()) {
            std::replace((*system).begin(), (*system).end(), '_', ' ');
        }

        _currentlyTargettedSystem = system;
    });
}

void DataViewer::render() {
    static bool showHelpers = false;

    auto mod = global::moduleEngine->module<ExoplanetExplorerModule>();
    if (mod->showInfoWindowAtStartup() && _shouldOpenInfoWindow) {
        renderStartupInfo();
        return;
    }

    if (!_isInitialized) {
        if (ImGui::BeginMainMenuBar()) {
            renderFileMenu();
            ImGui::EndMainMenuBar();
        }
        renderPendingDataMappings();
        ImGui::SetNextWindowSize(ImVec2(360.f, 0.f), ImGuiCond_Always);
        if (ImGui::Begin("No dataset loaded", nullptr, ImGuiWindowFlags_AlwaysAutoResize)) {
            ImGui::TextWrapped("No dataset is loaded.");
            if (!_pendingDataError.empty()) {
                ImGui::TextColored(
                    view::helper::toImVec4(view::colors::Error),
                    "%s",
                    _pendingDataError.c_str()
                );
            }
            if (ImGui::Button("Open CSV")) {
                _showOpenCsvModal = true;
            }
        }
        ImGui::End();
        return;
    }

    // Tooltip for hovered planets. Only do the (potentially expensive, since it may
    // trigger GPU picking) hover computation when the mouse is not currently captured
    // by an ImGui widget/window. This avoids doing unnecessary picking work every
    // frame, which was especially noticeable (and costly) while holding CTRL, since
    // that is when the picking-based hovering is actually enabled in the renderables.
    ImGuiIO& mainIo = ImGui::GetIO();
    int hoveredIndex = mainIo.WantCaptureMouse ? -1 : _glyphHandler.getHoveredPlanetIndex();
    _glyphHandler.updateHoverLabel(hoveredIndex);
    renderPlanetTooltip(hoveredIndex);
    handleDoubleClickHoveredPlanet(hoveredIndex);

    std::string_view uri = "Modules.ExoplanetExplorer.HoveredIndex";
    global::scriptEngine->queueScript(
        std::format("openspace.setPropertyValueSingle('{}', {})", uri, hoveredIndex),
        ScriptEngine::ShouldBeLogged::No
    );

    // Add vertical spacing before the menus, to account for main OpenSpace UI
    float offset = 20.f; //px
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(0.f, offset));

    if (ImGui::BeginMainMenuBar()) {
        ImGui::PopStyleVar(); // We don't want the padding to affect the other menus below, so pop here

        ImGui::SetCursorPosY(ImGui::GetCursorPosY() + 0.8f * offset);
        ImGui::TextDisabled("ExoplanetExplorer:");

        renderFileMenu();

        if (ImGui::BeginMenu("Views")) {
            ImGui::MenuItem("Table / Search", NULL, &_showTable);
            ImGui::MenuItem("Filters", NULL, &_showFilterSettingsWindow);
            ImGui::MenuItem("Color mapping", NULL, &_showColormapWindow);
            ImGui::MenuItem("Compute data columns", NULL, &_showComputeColumnsWindow);
            ImGui::MenuItem("Spatial selection", NULL, &_showSpatialSelectionWindow);
            if (mod->showInfoWindowAtStartup()) {
                ImGui::Separator();
                ImGui::MenuItem("Start-up info", NULL, &_shouldOpenInfoWindow);
            }

#ifdef SHOW_IMGUI_HELPERS
            ImGui::MenuItem("ImGui Helpers", NULL, &showHelpers);
#endif
            ImGui::Separator();
            if (ImGui::MenuItem("Reset window positions")) {
                const ImGuiViewport* viewport = ImGui::GetMainViewport();
                const char* windows[] = {
                    "Table",
                    "Filters",
                    "Color mapping",
                    "Compute data columns",
                    "Spatial Selection",
                    "Available numeric columns",
                    "Available numeric constants",
                    "Set table columns"
                };

                const float step = std::min(
                    25.f,
                    0.05f * std::min(viewport->WorkSize.x, viewport->WorkSize.y)
                );
                float windowOffset = step;
                for (const char* name : windows) {
                    ImGui::SetWindowPos(
                        name,
                        ImVec2(
                            viewport->WorkPos.x + windowOffset,
                            viewport->WorkPos.y + windowOffset
                        ),
                        ImGuiCond_Always
                    );
                    windowOffset += step;
                }
            }
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "Reset the position of all windows to a default location. This is useful "
                "if the windows are off-screen or hard to find."
            );

            ImGui::EndMenu();
        }

        renderSettingsMenu();

        if (ImGui::BeginMenu("Navigation")) {
            if (ImGui::Button("Refocus on Earth")) {
                refocusView();
            }
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "Reset the camera to focus on Earth. Useful for example when you have "
                "focused on another planet system, or just moved the camera around."
            );
            if (ImGui::Button("Zoom to overview")) {
                flyToOverview();
            }
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "Fly to an overview of the exoplanets. This means viewing the planets "
                "from the ouside in, from a position far out in our galaxy"
            );
            if (ImGui::Button("Zoom to inside view")) {
                flyToInsideView();
            }
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "Fly to a view close to our solar system. The planets will be placed "
                "on their position on the night sky"
            );

            ImGui::Text("Tips for manual navigation");
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "Hold CTRL while rotating to change where the camera is focusing. "
                "Reset using the \"Refocus on Earth\" button. \n"
                "\n"
                "You can also rotate the view using the middle mouse button. Give it a try!"
            );

            ImGui::Separator();

            if (ImGui::BeginMenu("Added systems")) {
                const std::vector<std::string>& addedSystems = _systemViewer->addedHostStars();
                if (addedSystems.empty()) {
                    ImGui::TextDisabled("No systems added");
                }
                else {
                    std::string systemToRemove;
                    for (const std::string& host : addedSystems) {
                        const std::string hostIdentifier = makeIdentifier(host);
                        const bool nodeExists = sceneGraphNode(hostIdentifier) != nullptr;

                        if (!nodeExists) {
                            ImGui::PushStyleColor(
                                ImGuiCol_Text,
                                view::helper::toImVec4(view::colors::Error)
                            );
                        }

                        const bool menuOpen = ImGui::BeginMenu(host.c_str());

                        if (!nodeExists) {
                            ImGui::PopStyleColor();
                            if (ImGui::IsItemHovered()) {
                                ImGui::SetTooltip("Scene graph node does not exist in the scene");
                            }
                        }

                        if (menuOpen) {
                            if (ImGui::MenuItem("Zoom to star", nullptr, false, nodeExists)) {
                                _systemViewer->flyToStar(hostIdentifier);
                            }
                            if (!nodeExists && ImGui::IsItemHovered(ImGuiHoveredFlags_AllowWhenDisabled)) {
                                ImGui::SetTooltip("Cannot zoom to star: Scene graph node does not exist in the scene");
                            }

                            if (ImGui::MenuItem("Show system view")) {
                                _systemViewer->showSystemView(host);
                            }
                            if (ImGui::MenuItem("Remove system")) {
                                systemToRemove = host;
                            }
                            ImGui::EndMenu();
                        }
                    }

                    if (!systemToRemove.empty()) {
                        _systemViewer->removeExoplanetSystem(systemToRemove);
                    }

                    ImGui::Separator();
                    if (ImGui::MenuItem("Remove all added systems")) {
                        _systemViewer->removeAllExoplanetSystems();
                    }
                }
                ImGui::EndMenu();
            }

            ImGui::EndMenu();
        }

        if (ImGui::BeginMenu("Webpage")) {
            ImGui::TextLinkOpenURL(WebpageLink);

            ImGui::TextWrapped(
                "Opens an interactive webpage for further interaction and "
                "visualization of the dataset. \n \n"
                "The webpage can be used to control the selection, as well "
                "as visualizing the current planet selection. \n \n"
                "To use the selection from the webpage, click the send to "
                "OpenSpace button on the page and enable external filters in "
                "the Filters window."
            );

            ImGui::EndMenu();
        }

        if (_currentlyTargettedSystem.has_value()) {
            std::string system = (*_currentlyTargettedSystem);
            if (ImGui::BeginMenu(std::format("System: {}", system.c_str()).c_str())) {
                _systemViewer->showSystemView(system);
                ImGui::EndMenu();
            }
        }

        ImGui::SameLine(0.f, 30.f);
        ImGui::TextDisabled(std::format(
            "Showing {} / {} planets", _filteredData.size(), _data.size()
        ).c_str());

        ImGui::SameLine(0.f, 30.f);

        // Filters info
        {
            std::string label = std::format(
                "Filters: {}", _filteringView->activeFilters()
            );
            ImVec2 text_size = ImGui::CalcTextSize(label.c_str());
            if (ImGui::Selectable(label.c_str(), false, ImGuiSelectableFlags_None, text_size)) {
                _showFilterSettingsWindow = true;
            }

            if (ImGui::IsItemHovered()) {
                ImGui::BeginTooltip();
                view::helper::renderDescriptiveText(("Click to open filters view"));
                ImGui::Separator();
                _filteringView->renderAppliedColumnFilters();
                ImGui::EndTooltip();
            }

            if (_filteringView->isUsingRowFiltering()) {
                ImGui::SameLine();
                ImGui::TextColored(ImVec4(0.f, 1.f, 1.f, 1.f), "+ row limit");
                if (ImGui::IsItemHovered()) {
                    ImGui::SetTooltip(_filteringView->rowLimitDescription().c_str());
                }
            }

            if (_filteringView->isUsingSpatialFiltering()) {
                ImGui::SameLine();
                ImGui::TextColored(ImVec4(1.f, 0.75f, 0.f, 1.f), "+ spatial");
                if (ImGui::IsItemHovered()) {
                    ImGui::SetTooltip(
                        _filteringView->spatialFilterDescription(
                            *_spatialSelectionView
                        ).c_str()
                    );
                }
            }

            if (_externalSelection.value().size() > 0 && _filteringView->isUsingExternalFiltering()) {
                ImGui::SameLine();
                ImGui::TextColored(ImVec4(1.f, 0.3f, 1.f, 1.f), "+ external"); // TODO: add timestamp here?
                if (ImGui::IsItemHovered()) {
                    ImGui::BeginTooltip();
                    ImGui::TextUnformatted(std::format(
                        "External selection: {} planets", _externalSelection.value().size()
                    ).c_str());
                    view::helper::renderDescriptiveText(std::format(
                        "Last updated {}", _lastExternalSelectionTimeStamp
                    ).c_str());

                    ImGui::EndTooltip();
                }
            }
        }

        // Coloring (only show first column)
        {
            ImGui::SameLine(0, 30);

            float totalWidth = 0.f;

            const std::vector<ColorMappingView::ColorMappedVariable>& cmappedVariables =
                _colorMappingView->colorMapperVariables();

            const ColorMappingView::ColorMappedVariable& firstCmap = cmappedVariables.front();
            const bool isNumeric = isNumericColumn(firstCmap.column);

            const char* column = columnName(firstCmap.column);
            totalWidth += ImGui::CalcTextSize(column).x;

            std::string min = "";
            std::string max = "";
            if (isNumeric) {
                min = std::format("{:.2f}", firstCmap.colorScaleMin);
                max = std::format("{:.2f}", firstCmap.colorScaleMax);
                totalWidth += ImGui::CalcTextSize(min.c_str()).x;
                totalWidth += ImGui::CalcTextSize(max.c_str()).x;
                totalWidth += 2.f * ImGui::GetStyle().ItemSpacing.x;
            }
            else {
                std::string catCount = std::format("({} categories)", firstCmap.categories.size());
                totalWidth += ImGui::CalcTextSize(catCount.c_str()).x;
                totalWidth += ImGui::GetStyle().ItemSpacing.x;
            }

            int cmap = ImPlot::GetColormapIndex(
                _colorMappingView->colormapFromIndex(firstCmap.colormapIndex)
            );
            float startY = ImGui::GetCursorPosY();               // already correctly offset for the bar
            float buttonHeight = ImGui::GetFrameHeight();
            ImVec2 buttonPadding = ImGui::GetStyle().FramePadding;
            totalWidth += buttonPadding.x;

            const char* label = "Color:";
            totalWidth += ImGui::CalcTextSize(label).x;

            // Some extra padding to the right;
            totalWidth += ImGui::GetStyle().ItemSpacing.x * 2.f;

            std::string logScale = (isNumeric && firstCmap.useLogScale) ? " (log)" : "";
            if (!logScale.empty()) {
                totalWidth += ImGui::CalcTextSize(logScale.c_str()).x;
                totalWidth += ImGui::GetStyle().ItemSpacing.x;
            }

            std::string cmapCount;
            if (cmappedVariables.size() > 1) {
                cmapCount = std::format(" 1/{}", cmappedVariables.size());
                totalWidth += ImGui::CalcTextSize(cmapCount.c_str()).x;
                totalWidth += ImGui::GetStyle().ItemSpacing.x;
            }

            // Right-align icon + selectable in current content region
            const float currentX = ImGui::GetCursorPosX();
            const float rightAlignedX = currentX + ImGui::GetContentRegionAvail().x - totalWidth;
            if (rightAlignedX > currentX) {
                ImGui::SetCursorPosX(rightAlignedX);
            }

            ImVec2 text_size = ImGui::CalcTextSize(label);
            if (ImGui::Selectable(label, false, ImGuiSelectableFlags_None, text_size)) {
                _showColormapWindow = true;
            }
            if (ImGui::IsItemHovered()) {
                ImGui::BeginTooltip();
                view::helper::renderDescriptiveText(("Click to open color mapping view"));
                ImGui::EndTooltip();
            }

            if (isNumeric) {
                ImGui::SameLine();
                ImGui::TextUnformatted(min.c_str());
                ImGui::SameLine();

                ImGui::SetCursorPosY(startY + 0.5f * buttonHeight + 2.f * buttonPadding.y);
                if (ImPlot::ColormapButton(column, ImVec2(0, buttonHeight), cmap)) {
                    _showColormapOverviewWindow = !_showColormapOverviewWindow;
                }

                ImGui::SameLine();
                ImGui::TextUnformatted(max.c_str());

                if (!logScale.empty()) {
                    ImGui::SameLine();
                    view::helper::renderDescriptiveText(logScale.c_str());

                    if (ImGui::IsItemHovered()) {
                        ImGui::SetTooltip("Using logarithmic scale");
                    }
                }
            }
            else {
                ImGui::SameLine();
                ImGui::SetCursorPosY(startY + 0.5f * buttonHeight + 2.f * buttonPadding.y);
                std::string catSummary = std::format("{} categories", firstCmap.categories.size());
                if (ImGui::Button(std::format("{} ({})", column, catSummary).c_str())) {
                    _showColormapOverviewWindow = !_showColormapOverviewWindow;
                }
            }

            if (!cmapCount.empty()) {
                ImGui::SameLine();
                view::helper::renderDescriptiveText(cmapCount.c_str());

                if (ImGui::IsItemHovered()) {
                    ImGui::SetTooltip(std::format(
                        "First of {} color mappings", cmappedVariables.size()
                    ).c_str());
                }
            }
        }

        ImGui::EndMainMenuBar();
    }

    renderPendingDataMappings();

    // Windows

    bool spatialSelectionChanged = false;
    if (_spatialSelectionView) {
        spatialSelectionChanged = _spatialSelectionView->render(
            &_showSpatialSelectionWindow
        );
    }

    // If we're showing the spatial selection view, also update the rendered selection
    // volume. If not, hide it
    if (_showSpatialSelectionWindow && _spatialSelectionView) {
        const std::optional<SpatialSelectionQuery> query =
            _spatialSelectionView->currentSpatialQuery();

        if (query.has_value()) {
            _spatialSelectionHandler.updateSelectionVolume(&query.value());
        }
        else {
            _spatialSelectionHandler.updateSelectionVolume(nullptr);
        }
    }
    else {
        _spatialSelectionHandler.updateSelectionVolume(nullptr);
    }

    if (_showFilterSettingsWindow) {
        _filterChanged |= _filteringView->render(
            &_showFilterSettingsWindow,
            *_spatialSelectionView
        );
    }

    _filterChanged = _filterChanged || _externalSelectionChanged;
    _filterChanged = _filterChanged ||
        (_filteringView->isUsingSpatialFiltering() && spatialSelectionChanged);

    // Update the filtered data right away
    if (_filterChanged) {
        _filteredData = _filteringView->applyFiltering(
            _data,
            _externalSelection.value(),
            *_spatialSelectionView,
            _filteredDataWithoutExternalSelection
        );

        const bool hasActiveFilters = _filteringView->activeFilters() > 0 ||
            _filteringView->isUsingRowFiltering() ||
            _filteringView->isUsingSpatialFiltering();

        global::scriptEngine->queueScript(
            std::format(
                "openspace.setPropertyValueSingle('{}', {})",
                "Modules.ExoplanetExplorer.HasActiveFilters",
                hasActiveFilters
            ),
            ScriptEngine::ShouldBeLogged::No
        );

        updateFilteredRowsProperty();

        // Clear selection
        _selection.clear();
        _selectionChanged = true;
    }

    _externalSelectionChanged = false;

    if (_showColormapWindow) {
        _colormapWasChanged |= _colorMappingView->render(&_showColormapWindow);
    }

    if (_showColormapOverviewWindow) {
        renderColormapOverviewWindow(&_showColormapOverviewWindow);
    }

    if (_showTable) {
        _tableView->render(&_showTable, _filteredData);
    }

    if (_showComputeColumnsWindow) {
        _computeColumnsView->render(&_showComputeColumnsWindow);
    }

    _systemViewer->renderAllSystemViews();

#ifdef SHOW_IMGUI_HELPERS
    if (showHelpers) {
        ImGui::Begin("Style Editor");
        ImGui::ShowStyleEditor();
        ImGui::End();

        ImGui::ShowDemoWindow();
        ImGui::ShowMetricsWindow();
        ImPlot::ShowDemoWindow();
    }
#endif

    // Update linked views, if needed

    if (_filterChanged || _colormapWasChanged) {
        updateGlyphRenderData();
        updateColormapPreviewData();
        _colormapWasChanged = false;
        _filterChanged = false;
        _dataVersion++;
    }

    if (_selectionChanged) {
        _glyphHandler.updateSelectionInRenderable(_selection);
        _selectionChanged = false;
    }
}

void DataViewer::openColumnSelectionView() {
    _showColumnSelectionView = true;
}

void DataViewer::updateColormapPreviewData() {
    using PreviewData = ExoplanetExplorerModule::ColormapPreviewData;
    PreviewData preview;
    preview.noValueColor = _colorMappingView->noValueColor();

    using MappedVariable = ColorMappingView::ColorMappedVariable;
    for (const MappedVariable& variable : _colorMappingView->colorMapperVariables()) {
        PreviewData::Variable entry;
        entry.name = columnName(variable.column);
        entry.isNumeric = isNumericColumn(variable.column);
        entry.useLogScale = variable.useLogScale;
        entry.min = variable.colorScaleMin;
        entry.max = variable.colorScaleMax;

        if (entry.isNumeric) {
            constexpr int NSamples = 256;
            entry.colors.reserve(NSamples);
            ImPlot::PushColormap(_colorMappingView->colormapFromIndex(
                static_cast<size_t>(variable.colormapIndex)
            ));
            for (int i = 0; i < NSamples; ++i) {
                const float position = (static_cast<float>(i) + 0.5f) / NSamples;
                const ImVec4 color = ImPlot::SampleColormap(position);
                entry.colors.emplace_back(color.x, color.y, color.z, color.w);
            }
            ImPlot::PopColormap();
        }
        else {
            for (const auto& [name, info] : variable.categories) {
                glm::vec4 color = info.color;
                color.a *= variable.opacity;
                entry.categories.push_back({ name, color });
            }
        }

        preview.variables.push_back(std::move(entry));
    }

    auto* module = global::moduleEngine->module<ExoplanetExplorerModule>();
    module->updateColormapPreviewData(std::move(preview));
}

void DataViewer::renderColormapOverviewWindow(bool* open) {
    const ImGuiViewport* viewport = ImGui::GetMainViewport();
    const float posPadding = 10.f;
    ImGui::SetNextWindowPos(
        ImVec2(viewport->WorkPos.x + viewport->WorkSize.x - posPadding, viewport->WorkPos.y + posPadding),
        ImGuiCond_Always,
        ImVec2(1.f, 0.f)
    );

    if (ImGui::Begin("Colors", open, ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_NoCollapse)) {
        _colorMappingView->renderActiveColormapOverview();
        ImGui::Spacing();
        if (ImGui::Button("Edit")) {
            _showColormapWindow = true;
        }
    }
    ImGui::End();
}

void DataViewer::renderColumnDescriptionTooltip(size_t index) const {
    const ColumnKey& key = _columns[index];
    if (hasColumnDescription(key)) {
        ImGui::SameLine();
        view::helper::renderHelpMarker(columnDescription(key));
    }
}

void DataViewer::renderColumnValue(const ColumnKey& key, const ExoplanetItem& item) const {
    std::optional<const char*> format;

    if (_dataSettings.columnInfo.contains(key)) {
        const DataSettings::ColumnInfo& colInfo =
            _dataSettings.columnInfo.at(key);

        if (!colInfo.format.empty()) {
            format = colInfo.format.c_str();
        }
    }

    std::variant<const char*, float> value = columnValue(key, item);

    if (std::holds_alternative<float>(value)) {
        float v = std::get<float>(value);
        if (std::isnan(v)) {
            ImGui::TextUnformatted("");
        }
        else {
            ImGui::Text(format.value_or("%.2f"), v);
            renderUncertaintyTooltip(key, item, v);
        }
    }
    else if (std::holds_alternative<const char*>(value)) {
        ImGui::Text("%s", std::get<const char*>(value));
    }
}

std::optional<glm::vec2> DataViewer::uncertaintyErrors(const ColumnKey& key,
                                                       const ExoplanetItem& item) const
{
    // The asymmetrical uncertainty values are stored in columns with the same name,
    // ending with "err1" (upper) and "err2" (lower)
    auto upperIt = item.dataColumns.find(key + "err1");
    auto lowerIt = item.dataColumns.find(key + "err2");
    if (upperIt == item.dataColumns.end() || lowerIt == item.dataColumns.end()) {
        return std::nullopt;
    }
    if (!std::holds_alternative<float>(upperIt->second) ||
        !std::holds_alternative<float>(lowerIt->second))
    {
        return std::nullopt;
    }

    const float errorUpper = std::get<float>(upperIt->second);
    const float errorLower = std::get<float>(lowerIt->second);
    if (std::isnan(errorUpper) && std::isnan(errorLower)) {
        return std::nullopt;
    }
    return glm::vec2(errorUpper, errorLower);
}

std::optional<float> DataViewer::uncertaintyPercent(const ColumnKey& key,
                                                    const ExoplanetItem& item,
                                                    float value) const
{
    const std::optional<glm::vec2> errors = uncertaintyErrors(key, item);
    if (!errors.has_value() || value == 0.f || std::isnan(value) ||
        std::isnan(errors->x) || std::isnan(errors->y))
    {
        return std::nullopt;
    }
    return std::abs((errors->x - errors->y) / value) * 100.f;
}

void DataViewer::renderUncertaintyIndicator(const ColumnKey& key,
                                            const ExoplanetItem& item) const
{
    const std::variant<const char*, float> value = columnValue(key, item);
    if (!std::holds_alternative<float>(value)) {
        return;
    }
    const float v = std::get<float>(value);
    const std::optional<float> percent = uncertaintyPercent(key, item, v);
    if (!percent.has_value()) {
        return;
    }

    ImGui::SameLine(0.f, 0.5f * ImGui::GetStyle().ItemSpacing.x);

    const float lineHeight = ImGui::GetTextLineHeight();
    const float boxSize = 0.45f * lineHeight;
    const ImVec2 pos = ImGui::GetCursorScreenPos();
    const ImVec2 min = ImVec2(pos.x, pos.y + 0.5f * (lineHeight - boxSize));
    const ImVec2 max = ImVec2(min.x + boxSize, min.y + boxSize);
    ImGui::GetWindowDrawList()->AddRectFilled(
        min,
        max,
        ImGui::GetColorU32(
            view::helper::toImVec4(view::helper::uncertaintyIndicatorColor(*percent))
        ),
        0.2f * boxSize
    );
    // Reserve the layout space, so the box can be hovered
    ImGui::Dummy(ImVec2(boxSize, lineHeight));
    renderUncertaintyTooltip(key, item, v);
}

void DataViewer::renderUncertaintyTooltip(const ColumnKey& key,
                                          const ExoplanetItem& item,
                                          float value) const
{
    const std::optional<glm::vec2> errors = uncertaintyErrors(key, item);
    if (!errors.has_value()) {
        return;
    }
    const float errorUpper = errors->x;
    const float errorLower = errors->y;

    if (ImGui::IsItemHovered()) {
        ImGui::BeginTooltip();
        // Treat as symmetrical if the difference is not visible at 2 decimals
        if (std::abs(errorUpper - std::abs(errorLower)) < 0.005f) {
            ImGui::Text("+/- %.2f", errorUpper);
        }
        else {
            ImGui::Text(
                "+%s",
                std::isnan(errorUpper) ? "N/A" : std::format("{:.2f}", errorUpper).c_str()
            );
            ImGui::Text(
                "%s",
                std::isnan(errorLower) ? "N/A" : std::format("{:.2f}", errorLower).c_str()
            );
        }

        if (std::optional<float> percent = uncertaintyPercent(key, item, value)) {
            ImGui::TextColored(
                view::helper::toImVec4(view::helper::uncertaintyColor(*percent)),
                "(%.1f%%)",
                *percent
            );
        }
        ImGui::EndTooltip();
    }
}

void DataViewer::renderPlanetTooltip(int index) const {
    if (index < 0) {
        return; // no planet hovered
    }

    // Show tooltip window on mouse position
    ImVec2 pos = ImGui::GetIO().MousePos;
    ImGui::SetNextWindowPos(pos, ImGuiCond_Appearing, ImVec2(-0.01f, 1.f));
    ImGui::SetNextWindowBgAlpha(0.35f); // Transparent background
    ImGuiWindowFlags flags = ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_NoDecoration |
        ImGuiWindowFlags_NoInputs | ImGuiWindowFlags_NoFocusOnAppearing;

    const ExoplanetItem& item = _data[index];

    if (ImGui::Begin("##planetToolTip", NULL, flags)) {
        ImGui::Text(item.name.c_str());

        ImGui::Separator();

        // Render the colormapped values
        using Cmap = ColorMappingView::ColorMappedVariable;
        for (const Cmap& cmap : _colorMappingView->colorMapperVariables()) {
            const ColumnKey& key = cmap.column;
            std::variant<const char*, float> value = columnValue(key, item);

            const float lineHeight = ImGui::GetTextLineHeight();
            const float buttonSize = 10.f;
            ImGui::ColorButton(
                "##NoValuecolor",
                view::helper::toImVec4(_colorMappingView->colorFromColormap(item, cmap)),
                ImGuiColorEditFlags_NoInputs | ImGuiColorEditFlags_NoTooltip,
                ImVec2(buttonSize, lineHeight)
            );

            ImGui::SameLine();

            ImGui::Text("%s:", columnName(key));
            ImGui::SameLine();
            if (std::holds_alternative<float>(value)) {
                ImGui::Text("%.2f", std::get<float>(value));
            }
            else {
                ImGui::Text("%s", std::get<const char*>(value));
            }
        }
    }
    ImGui::End();
}

void DataViewer::handleDoubleClickHoveredPlanet(int index) {
    // Do nothing if user is not holding CTRL. Note that this is a little ugly, since the
    // index is only set if CTRL is hold and this is handled in the renderable...
    // Also note that we don't want to handle these clicks if ImGui is caring about the mouse input!
    ImGuiIO& io = ImGui::GetIO();
    if (!_holdingCtrl || io.WantCaptureMouse) {
        return;
    }

    if (index < 0) {
        // No planet hovered. Clear selection if double click
        if (ImGui::IsMouseDoubleClicked(0) && _selection.size() > 0) {
            _selection.clear();
            _selectionChanged = true;
        }

        return;
    }

    const ExoplanetItem& item = _data[index];

    if (ImGui::IsMouseDoubleClicked(0)) {
        if (!_dataSettings.dataMapping.hostName.empty() && !item.hostName.empty()) {
            _systemViewer->showSystemView(item.hostName);
        }
        else {
            _systemViewer->showObjectView(static_cast<size_t>(index));
        }

        // Select planet, if not already selected
        auto found = std::find(_selection.begin(), _selection.end(), index);
        const bool itemIsSelected = found != _selection.end();

        if (!itemIsSelected) {
            _selection.push_back(index);
        }
        else {
            _selection.erase(found);
        }
        _selectionChanged = true;
    }
}

void DataViewer::updateFilteredRowsProperty(std::optional<std::vector<size_t>> customIndices) {
    auto mod = global::moduleEngine->module<ExoplanetExplorerModule>();
    Property* filteredRowsProperty = mod->property("FilteredDataRows");
    if (filteredRowsProperty) {
        std::vector<std::string> indices;

        if (customIndices.has_value()) {
            std::transform(
                customIndices.value().begin(), customIndices.value().end(), std::back_inserter(indices),
                [](size_t i) { return std::to_string(static_cast<int>(i)); }
            );
        }
        else {
            indices.reserve(_filteredDataWithoutExternalSelection.size());
            std::transform(
                _filteredDataWithoutExternalSelection.begin(),
                _filteredDataWithoutExternalSelection.end(), std::back_inserter(indices),
                [](size_t i) { return std::to_string(static_cast<int>(i)); }
            );
        }

        global::scriptEngine->queueScript(
            std::format(
                "openspace.setPropertyValueSingle('{}', {{{}}})",
                filteredRowsProperty->uri(),
                join(indices, ",")
            ),
            ScriptEngine::ShouldBeLogged::No
        );
    }
}

void DataViewer::renderFileMenu() {
    static bool showSaveCsvModal = false;
    static bool useLoadedSettingsJson = false;
    static char csvPath[1024] = "";
    static char settingsJsonPath[1024] = "";
    static char settingsOnlyJsonPath[1024] = "";
    static std::string openCsvError;
    static std::vector<std::filesystem::path> csvFiles;
    static std::string csvDirectoryError;
    static std::string saveCsvError;
    static std::filesystem::path pendingOverwritePath;

    // Menu
    if (ImGui::BeginMenu("File")) {
        if (ImGui::MenuItem("New", NULL, false, false)) {
            // TODO: Create a settings.json file
        }
        if (ImGui::MenuItem("Open CSV")) {
            _showOpenCsvModal = true;
            openCsvError.clear();
        }
        if (_isInitialized) {
            ImGui::MenuItem("Save CSV", NULL, &showSaveCsvModal);
            ImGui::SameLine();
            view::helper::renderHelpMarker("Save the current filtered data items as a CSV file");
        }
        if (ImGui::MenuItem("Save filters", NULL, false, false)) {
            // TODO: Menu to save the current set of filters.
            // To a settings .json file? Or a completely new file format?
        }

        ImGui::Separator();
        ImGui::Text("Current data file:");
        ImGui::Text(currentDataFile().filename().string().c_str());
        if (ImGui::IsItemHovered()) {
            ImGui::SetTooltip("%s", currentDataFile().string().c_str());
        }
        ImGui::EndMenu();
    }

    // Modals for view
    ImVec2 center = ImGui::GetMainViewport()->GetCenter();
    ImGui::SetNextWindowPos(center, ImGuiCond_Appearing, ImVec2(0.5f, 0.5f));
    ImGuiWindowFlags flags = ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_HorizontalScrollbar;

    if (_showOpenCsvModal) {
        ImGui::OpenPopup("Open CSV");
        if (ImGui::BeginPopupModal("Open CSV", NULL, flags)) {
            if (ImGui::IsWindowAppearing()) {
                csvFiles.clear();
                csvDirectoryError.clear();
                openCsvError.clear();
                try {
                    const std::filesystem::path directory = absPath(
                        "${MODULE_EXOPLANETEXPLORER}/data"
                    );
                    const std::filesystem::directory_iterator entries(directory);
                    for (const auto& entry : entries) {
                        if (entry.is_regular_file() &&
                            toLowerCase(entry.path().extension().string()) == ".csv")
                        {
                            csvFiles.push_back(entry.path());
                        }
                    }
                    std::sort(csvFiles.begin(), csvFiles.end());
                }
                catch (const std::exception& e) {
                    csvFiles.clear();
                    csvDirectoryError = e.what();
                }
            }

            static bool settingsOnlyTabActive = false;
            bool settingsOnlyTabSelected = false;

            if (ImGui::BeginTabBar("OpenCsvTabs")) {
                if (ImGui::BeginTabItem("CSV file")) {
                    view::helper::renderDescriptiveText(
                        "Open a dataset from a CSV file. Either select a file from the data folder or specify the path manually."
                    );
                    view::helper::renderDescriptiveText(
                        "If you do not specify a settings file, you will be asked to manually configure the minimal settings in the next step."
                    );
                    std::string preview = csvFiles.empty() ?
                        "No CSV files in data folder" : "Select a CSV";

                    for (const std::filesystem::path& file : csvFiles) {
                        if (file.string() == csvPath) {
                            preview = file.filename().string();
                            break;
                        }
                    }
                    ImGui::SetNextItemWidth(520.f);
                    ImGui::BeginDisabled(csvFiles.empty());
                    if (ImGui::BeginCombo("Data folder", preview.c_str())) {
                        for (const std::filesystem::path& file : csvFiles) {
                            const std::string path = file.string();
                            const bool selected = path == csvPath;
                            const std::string label = file.filename().string();
                            if (ImGui::Selectable(label.c_str(), selected)) {
                                if (path.size() < IM_ARRAYSIZE(csvPath)) {
                                    std::copy(path.begin(), path.end(), csvPath);
                                    csvPath[path.size()] = '\0';
                                    openCsvError.clear();
                                }
                                else {
                                    openCsvError =
                                        "The selected path exceeds 1023 bytes.";
                                }
                            }
                            if (selected) {
                                ImGui::SetItemDefaultFocus();
                            }
                        }
                        ImGui::EndCombo();
                    }
                    ImGui::EndDisabled();
                    if (!csvDirectoryError.empty()) {
                        ImGui::TextWrapped("%s", csvDirectoryError.c_str());
                    }
                    ImGui::SetNextItemWidth(520.f);
                    ImGui::InputText("CSV path", csvPath, IM_ARRAYSIZE(csvPath));
                    ImGui::SetNextItemWidth(520.f);

                    if (_settingsJsonPath.empty()) {
                        useLoadedSettingsJson = false;
                    }
                    if (useLoadedSettingsJson) {
                        const std::string path = _settingsJsonPath.string();
                        const size_t pathLength = std::min(
                            path.size(),
                            static_cast<size_t>(IM_ARRAYSIZE(settingsJsonPath) - 1)
                        );
                        std::copy_n(path.begin(), pathLength, settingsJsonPath);
                        settingsJsonPath[pathLength] = '\0';
                    }
                    ImGui::InputText(
                        "Settings JSON (optional)",
                        settingsJsonPath,
                        IM_ARRAYSIZE(settingsJsonPath),
                        useLoadedSettingsJson ?
                            ImGuiInputTextFlags_ReadOnly : ImGuiInputTextFlags_None
                    );
                    ImGui::BeginDisabled(_settingsJsonPath.empty());
                    ImGui::Checkbox(
                        "Use currently loaded settings JSON",
                        &useLoadedSettingsJson
                    );
                    ImGui::EndDisabled();
                    ImGui::EndTabItem();
                }
                if (ImGui::BeginTabItem("Settings file")) {
                    settingsOnlyTabSelected = true;
                    view::helper::renderDescriptiveText(
                        "Open a dataset from a settings JSON file. The file must "
                        "specify which data file (.csv) to load."
                    );
                    ImGui::SetNextItemWidth(520.f);
                    ImGui::InputText(
                        "Settings JSON",
                        settingsOnlyJsonPath,
                        IM_ARRAYSIZE(settingsOnlyJsonPath)
                    );
                    ImGui::EndTabItem();
                }
                ImGui::EndTabBar();
            }
            if (settingsOnlyTabSelected != settingsOnlyTabActive) {
                settingsOnlyTabActive = settingsOnlyTabSelected;
                openCsvError.clear();
            }

            if (!openCsvError.empty()) {
                ImGui::TextColored(
                    view::helper::toImVec4(view::colors::Error),
                    "%s",
                    openCsvError.c_str()
                );
            }

            if (ImGui::Button("Cancel") || ImGui::IsKeyPressed(ImGuiKey_Escape)) {
                ImGui::CloseCurrentPopup();
                _showOpenCsvModal = false;
                openCsvError.clear();
            }
            ImGui::SameLine();
            if (ImGui::Button("Open") || ImGui::IsKeyPressed(ImGuiKey_Enter)) {
                try {
                    DataSettings settings;
                    std::filesystem::path settingsJsonSource;
                    bool showMappingPrompt = false;
                    if (settingsOnlyTabActive) {
                        const std::string settingsFilePath =
                            stripSurroundingQuotes(settingsOnlyJsonPath);
                        if (settingsFilePath.empty()) {
                            throw std::invalid_argument(
                                "No settings file was selected"
                            );
                        }
                        settingsJsonSource = absPath(settingsFilePath);
                        settings = DataLoader::loadDataSettingsFromJson(
                            settingsJsonSource
                        );
                        if (settings.dataFile.empty()) {
                            throw std::runtime_error(
                                "The settings file does not specify a datafile"
                            );
                        }
                    }
                    else {
                        const std::string csvFilePath =
                            stripSurroundingQuotes(csvPath);
                        const std::string settingsFilePath =
                            stripSurroundingQuotes(settingsJsonPath);

                        if (useLoadedSettingsJson) {
                            settings = _dataSettings;
                            settingsJsonSource = _settingsJsonPath;
                        }
                        else if (!settingsFilePath.empty()) {
                            settingsJsonSource = absPath(settingsFilePath);
                            settings = DataLoader::loadDataSettingsFromJson(
                                settingsJsonSource
                            );
                        }
                        settings.dataFile = std::filesystem::path(csvFilePath);
                        showMappingPrompt = settingsJsonSource.empty();
                    }
                    const bool prepared = prepareDataLoad(
                        std::move(settings),
                        showMappingPrompt,
                        std::move(settingsJsonSource)
                    );
                    if (prepared || _pendingDataSettings.has_value()) {
                        csvPath[0] = '\0';
                        settingsJsonPath[0] = '\0';
                        settingsOnlyJsonPath[0] = '\0';
                        ImGui::CloseCurrentPopup();
                        _showOpenCsvModal = false;
                        openCsvError.clear();
                    }
                    else {
                        openCsvError = _pendingDataError.empty() ?
                            "Could not load the CSV file" : _pendingDataError;
                    }
                }
                catch (const std::exception& e) {
                    openCsvError = e.what();
                }
            }
            ImGui::SetItemDefaultFocus();
            ImGui::EndPopup();
        }
    }

    if (showSaveCsvModal) {
        ImGui::OpenPopup("Save CSV");
        if (ImGui::BeginPopupModal("Save CSV", NULL, flags)) {
            if (ImGui::IsWindowAppearing()) {
                saveCsvError.clear();
                pendingOverwritePath.clear();
            }
            ImGui::Text("Save the currently selected filtering to a CSV file.");

            static char name[128] = "";
            ImGui::InputText(
                "Filename (.csv)",
                name,
                IM_ARRAYSIZE(name)
            );

            const std::string defaultDir = absPath(
                "${MODULE_EXOPLANETEXPLORER}/data"
            ).string();

            const float dirTextWidth = ImGui::CalcTextSize(defaultDir.c_str()).x;
            ImGui::SetNextItemWidth(dirTextWidth * 1.3f);

            static char dir[256] = "";
            ImGui::InputTextWithHint(
                "Directory",
                defaultDir.c_str(),
                dir,
                IM_ARRAYSIZE(dir)
            );

            static bool includeComputedColumns = false;
            ImGui::Checkbox("Include computed columns", &includeComputedColumns);
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "If checked, include all computed columns in the saved file."
            );

            static bool includeAllColumns = true;
            ImGui::Checkbox("Include all columns", &includeAllColumns);
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "If checked, include all data columns in the original data file. "
                "Otherwise, only include the selected columns (shown in table)."
            );

            static bool savePosition = true;
            ImGui::Checkbox("Save computed XYZ position", &savePosition);
            ImGui::SameLine();
            view::helper::renderHelpMarker(
                "If checked, the computed x, y and z position of the system will also be "
                "saved, even if it was not included in the dataset from the beginning."
            );

            static bool useParsec = true;
            ImGui::Checkbox("Use Parsec for position", &useParsec);
            ImGui::SameLine();
            view::helper::renderHelpMarker("Otherwise, the position is saved in meters.");

            std::vector<ColumnKey> columnsToSave;
            if (!includeAllColumns) {
                for (const ColumnKey& key : _columnSelectionView.orderedSelectedColumns()) {
                    if (!_computedColumns.contains(key)) {
                        columnsToSave.push_back(key);
                    }
                }
            }

            const size_t numberOfColumns =
                (includeAllColumns ? _data.front().dataColumns.size() :
                    columnsToSave.size()) +
                (includeComputedColumns ? _computedColumns.size() : 0);

            view::helper::renderDescriptiveText(std::format(
                "Will save {} rows with {} columns",
                _filteredData.size(),
                numberOfColumns
            ).c_str());

            ImGui::Separator();

            auto saveCsv = [&](const std::filesystem::path& path) {
                try {
                    const DataSettings configured =
                        DataLoader::loadDataSettingsFromJson();
                    DataLoader::validateSaveTarget(path, configured.dataFile);
                    DataLoader::saveData(
                        path,
                        _data,
                        _filteredData,
                        columnsToSave,
                        _computedColumns,
                        includeComputedColumns,
                        savePosition,
                        useParsec
                    );
                    saveCsvError.clear();
                    showSaveCsvModal = false;
                }
                catch (const std::exception& e) {
                    saveCsvError = e.what();
                }
            };

            if (!saveCsvError.empty()) {
                ImGui::PushStyleColor(
                    ImGuiCol_Text,
                    view::helper::toImVec4(view::colors::Error)
                );
                ImGui::PushTextWrapPos(ImGui::GetCursorPosX() + 520.f);
                ImGui::TextUnformatted(saveCsvError.c_str());
                ImGui::PopTextWrapPos();
                ImGui::PopStyleColor();
            }

            const bool confirmingOverwrite = !pendingOverwritePath.empty();

            // Cancel
            if (ImGui::Button("Cancel") ||
                (!confirmingOverwrite && ImGui::IsKeyPressed(ImGuiKey_Escape)))
            {
                ImGui::CloseCurrentPopup();
                showSaveCsvModal = false;
                saveCsvError.clear();
                pendingOverwritePath.clear();
            }
            ImGui::SameLine();

            // Save
            std::string trimmedName = std::string(name);
            trimWhitespace(trimmedName);
            bool saveDisabled = trimmedName.empty();

            if (saveDisabled) {
                ImGui::BeginDisabled();
            }

            const bool savePressed = ImGui::Button("Save");
            if (!saveDisabled && (savePressed ||
                (!confirmingOverwrite && ImGui::IsKeyPressed(ImGuiKey_Enter))))
            {
                try {
                    std::filesystem::path fileName(trimmedName);
                    const std::filesystem::path directory = dir[0] == '\0' ?
                        std::filesystem::path(defaultDir) : std::filesystem::path(dir);
                    if (!fileName.has_extension()) {
                        fileName.replace_extension("csv");
                    }
                    const std::filesystem::path path = absPath(
                        (directory / fileName).string()
                    );
                    const DataSettings configured =
                        DataLoader::loadDataSettingsFromJson();
                    saveCsvError.clear();
                    if (DataLoader::validateSaveTarget(path, configured.dataFile)) {
                        pendingOverwritePath = path;
                        ImGui::OpenPopup("Overwrite CSV?");
                    }
                    else {
                        saveCsv(path);
                    }
                }
                catch (const std::exception& e) {
                    saveCsvError = e.what();
                }
            }
            if (saveDisabled) {
                ImGui::SetItemTooltip("Enter a file name");
                ImGui::EndDisabled();
            }

            ImGui::SetItemDefaultFocus();

            ImGui::SetNextWindowSize(ImVec2(540.f, 0.f), ImGuiCond_Appearing);
            if (ImGui::BeginPopupModal("Overwrite CSV?", nullptr,
                                      ImGuiWindowFlags_AlwaysAutoResize))
            {
                ImGui::TextUnformatted("Replace the existing file?");
                ImGui::TextWrapped("%s", pendingOverwritePath.string().c_str());
                if (ImGui::Button("Cancel") || ImGui::IsKeyPressed(ImGuiKey_Escape)) {
                    pendingOverwritePath.clear();
                    ImGui::CloseCurrentPopup();
                }
                ImGui::SetItemDefaultFocus();
                ImGui::SameLine();
                if (ImGui::Button("Overwrite")) {
                    saveCsv(pendingOverwritePath);
                    pendingOverwritePath.clear();
                    ImGui::CloseCurrentPopup();
                }
                ImGui::EndPopup();
            }
            if (!showSaveCsvModal) {
                ImGui::CloseCurrentPopup();
            }
            ImGui::EndPopup();
        }
    }
}

void DataViewer::renderSettingsMenu() {
    // OBS! These should match the default settings for the SGNs
    static bool showKepler = true;
    static bool showMilkyWayLine = true;

    // Column selection is rendered in a separate window, so do this before the menu
    if (_showColumnSelectionView) {
        // Always center this window when appearing
        ImVec2 center = ImGui::GetMainViewport()->GetCenter();
        ImGui::SetNextWindowPos(center, ImGuiCond_Appearing, ImVec2(0.5f, 0.5f));

        ImGuiWindowFlags flags = ImGuiWindowFlags_NoSavedSettings;
        ImGui::SetNextWindowSize(ImVec2(800, 600), ImGuiCond_FirstUseEver);
        if (ImGui::Begin("Set table columns", &_showColumnSelectionView, flags)) {
            if (_columnSelectionView.renderColumnSettingsView(_dataSettings)) {
                _tableView->updateColumns(_columnSelectionView.orderedSelectedColumns());
            }
            ImGui::End();
        }
    }

    if (!ImGui::BeginMenu("Settings")) {
        return;
    }

    if (ImGui::Button("Set up table columns...")) {
        _showColumnSelectionView = true;
    }

    ImGui::Separator();

    if (ImGui::Checkbox("Show Kepler FOV cue", &showKepler)) {
        global::scriptEngine->queueScript(std::format(
            "openspace.setPropertyValueSingle('{}', {})",
            "Scene.KeplerPrism.Renderable.Enabled",
            showKepler
        ));
    }

    if (ImGui::Checkbox("Show line to Milky Way center", &showMilkyWayLine)) {
        global::scriptEngine->queueScript(std::format(
            "openspace.setPropertyValueSingle('{}', {})",
            "Scene.MilkyWayEarthLine.Renderable.Enabled",
            showMilkyWayLine
        ));
    }

    ImGui::Separator();

    const char* items[] = { "Rings", "Inclination", "Star", "Inclination and Star" };
    static int item_current = 0;
    ImGui::SetNextItemWidth(120);
    if (ImGui::Combo("Glyph mode", &item_current, items, IM_ARRAYSIZE(items))) {
        _glyphHandler.setGlyphMode(static_cast<GlyphHandler::GlyphMode>(item_current));
    };

    _glyphHandler.renderModeSpecificSettings();

    ImGui::Separator();

    // Font size
    ImGuiIO& io = ImGui::GetIO();
    float dragWidth = 60.f * io.FontGlobalScale;
    {
        constexpr float MIN_GUI_SCALE = 0.3f;
        constexpr float MAX_GUI_SCALE = 2.0f;
        ImGui::SetNextItemWidth(dragWidth);
        ImGui::DragFloat(
            "GUI font scale", &io.FontGlobalScale, 0.005f,
            MIN_GUI_SCALE, MAX_GUI_SCALE, "%.2f", ImGuiSliderFlags_AlwaysClamp
        );
    }

    {
        constexpr float MIN_GLYPH_SCALE = 0.3f;
        constexpr float MAX_GLYPH_SCALE = 2.0f;
        static float glyphSizeScale = GlyphHandler::DefaultGlyphScale;
        ImGui::SetNextItemWidth(dragWidth);
        bool changed = ImGui::DragFloat(
            "Glyph scale", &glyphSizeScale, 0.005f,
            MIN_GLYPH_SCALE, MAX_GLYPH_SCALE, "%.2f", ImGuiSliderFlags_AlwaysClamp
        );

        if (changed) {
            _glyphHandler.setGlyphScale(glyphSizeScale);
        }
    }

    ImGui::EndMenu();
}

void DataViewer::updateGlyphRenderData() {
    LDEBUG("Updating glyph render data");

    // For now, only write the filtered data. Later on we might want to render the
    // filtered out points somehow and then we should write out the full dataset

    using GlyphRenderData = ExoplanetExplorerModule::GlyphRenderData;

    std::vector<GlyphRenderData::Item> data;
    data.reserve(_filteredData.size());

    for (size_t index : _filteredData) {
        const ExoplanetItem& item = _data[index];
        if (!item.position.has_value()) {
            // Skip items without position, since they can't be rendered
            continue;
        }

        GlyphRenderData::Item renderItem;
        renderItem.index = index;
        renderItem.position = *item.position;
        renderItem.component = static_cast<size_t>(item.indexInSystem + 1);

        size_t nVariables = _colorMappingView->colorMapperVariables().size();

        for (int i = 0; i < nVariables; ++i) {
            const ImVec4 color = view::helper::toImVec4(
                _colorMappingView->colorFromColormap(
                    item,
                    _colorMappingView->colorMapperVariables()[i]
                )
            );
            renderItem.colors.push_back(
                _colorMappingView->colorFromColormap(
                    item,
                    _colorMappingView->colorMapperVariables()[i]
                )
            );
        }

        auto floatValue = [&item](const ColumnKey& key) {
            const auto it = item.dataColumns.find(key);
            if (it != item.dataColumns.end() &&
                std::holds_alternative<float>(it->second))
            {
                return std::get<float>(it->second);
            }
            return std::numeric_limits<float>::quiet_NaN();
        };

        const DataSettings::DataMapping& mapping = _dataSettings.dataMapping;
        renderItem.inclination = floatValue(mapping.inclination);
        renderItem.stellarInclination = floatValue(mapping.stellarInclination);

        data.push_back(renderItem);
    }
    data.shrink_to_fit();

    auto mod = global::moduleEngine->module<ExoplanetExplorerModule>();
    mod->updateGlyphRenderData(std::move(data));
}

void DataViewer::refocusView() const {
    global::scriptEngine->queueScript(
        "openspace.setPropertyValueSingle('NavigationHandler.OrbitalNavigator.Anchor', 'Earth');"
        "openspace.setPropertyValueSingle('NavigationHandler.OrbitalNavigator.Aim', '');"
        "openspace.setPropertyValueSingle('NavigationHandler.OrbitalNavigator.RetargetAnchor', nil);"
    );
}

void DataViewer::flyToOverview() const {
    // Create a linear path to Earth
    global::scriptEngine->queueScript(
        "openspace.pathnavigation.createPath({"
            "TargetType = 'Node', "
            "Target = 'Earth', "
            "Height = 5e+19, " // distance is what matters
            "Duration = 4, "
            "PathType = 'Linear'"
        "});"
    );
}

void DataViewer::flyToInsideView() const {
    // Create a linear path to Earth
    global::scriptEngine->queueScript(
        "openspace.pathnavigation.createPath({"
            "TargetType = 'Node', "
            "Target = 'Earth', "
            "Height = 5e+13, " // distance is what matters
            "Duration = 4, "
            "PathType = 'Linear'"
        "});"
    );
}

void DataViewer::computeMeanForColumn(const ColumnKey& key) {
    int count = 0;
    float sum = 0.f;
    for (size_t rowIndex = 0; rowIndex < _data.size(); ++rowIndex) {
        const std::variant<const char*, float> value = columnValue(key, rowIndex);
        if (!std::holds_alternative<float>(value)) {
            LERROR(std::format(
                "Trying to compute mean value for non-numeric column: {}. Skipping. "
                "OBS! This is a sign that the column is wrongly classified as numeric",
                key
            ));
            return;
        }
        const float v = std::get<float>(value);
        if (!std::isnan(v)) {
            sum += v;
            count++;
        }
    }

    _meanColumnValues[key] = sum / static_cast<float>(count);
}

} // namespace openspace::exoplanets
