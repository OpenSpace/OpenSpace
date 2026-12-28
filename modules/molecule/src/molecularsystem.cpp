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

#include <modules/molecule/src/molecularsystem.h>

#include <openspace/glm.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/util/threadpool.h>
#include <core/md_allocator.h>
#include <core/md_geom.h>
#include <md_attributes.h>
#include <md_dssp.h>
#include <md_infer.h>
#include <md_io.h>
#include <algorithm>
#include <array>
#include <format>
#include <map>
#include <string>
#include <string_view>
#include <tuple>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "MolecularSystem";

    // The frames of a trajectory are kept in memory as long as they do not use more than
    // this, but at least `MinCachedFrames` of them always are
    constexpr size_t MaxCacheSize = 64 * 1024 * 1024;
    constexpr size_t MinCachedFrames = 32;

    // The kernels in mdlib work on this many atoms at a time
    constexpr size_t AtomAlignment = 16;

    // The name under which the trajectory is stored in the system
    constexpr std::string_view RunName = "run/trajectory";

    md_str_t toMdString(std::string_view str) {
        return md_str_t { str.data(), str.size() };
    }

    // mdlib expects UTF-8 on all operating systems
    std::string toUtf8(const std::filesystem::path& path) {
        const std::u8string str = path.u8string();
        return std::string(str.begin(), str.end());
    }

    // Formats are identified by their extension and, if that is ambiguous, their contents
    const md_io_format_info_t& fileFormat(const std::string& path) {
        return *md_io_format_info(md_io_format_from_file(toMdString(path)));
    }
} // namespace

namespace molecule {

std::shared_ptr<MolecularSystem> MolecularSystem::load(
                                               const std::filesystem::path& structureFile,
                       const std::optional<std::filesystem::path>& trajectoryFile,
                                                                ApplyPbc applyPbc)
{
    using Key = std::tuple<std::filesystem::path, std::filesystem::path, bool>;
    static std::map<Key, std::weak_ptr<MolecularSystem>> loadedSystems;
    static std::mutex mutex;

    const std::scoped_lock lock(mutex);
    std::erase_if(loadedSystems, [](const auto& e) { return e.second.expired(); });

    const Key key = {
        structureFile,
        trajectoryFile.value_or(std::filesystem::path()),
        applyPbc == ApplyPbc::Yes
    };
    std::shared_ptr<MolecularSystem> system = loadedSystems[key].lock();
    if (!system) {
        system = std::make_shared<MolecularSystem>(
            structureFile,
            trajectoryFile,
            applyPbc
        );
        loadedSystems[key] = system;
    }
    return system;
}

MolecularSystem::MolecularSystem(const std::filesystem::path& structureFile,
                           const std::optional<std::filesystem::path>& trajectoryFile,
                                 ApplyPbc applyPbc)
    : _applyPbc(applyPbc)
{
    ZoneScoped;

    _system.alloc = md_get_heap_allocator();
    _initialState.alloc = md_get_heap_allocator();
    // The destructor is not called if the constructor throws
    bool isSuccess = false;
    defer {
        if (!isSuccess) {
            md_system_state_free(&_initialState);
            md_system_free(&_system);
        }
    };

    LDEBUG(std::format("Loading molecule file '{}'", structureFile));
    const std::string structurePath = toUtf8(structureFile);
    const md_io_format_t format = md_io_format_from_file(toMdString(structurePath));
    const md_io_format_info_t& structure = *md_io_format_info(format);
    if (!structure.system_init) {
        throw RuntimeError(
            std::format("Unsupported format of molecule file '{}'", structureFile),
            "MolecularSystem"
        );
    }
    const md_load_desc_t description = {};
    const bool hasLoaded = structure.system_init(
        &_system,
        &_initialState,
        toMdString(structurePath),
        &description
    );
    if (!hasLoaded || _system.atom.count == 0) {
        throw RuntimeError(
            std::format("Failed to load molecule file '{}'", structureFile),
            "MolecularSystem"
        );
    }

    _hasCrystalCell = !trajectoryFile.has_value() && _initialState.unitcell.flags != 0 &&
        (format == MD_IO_FORMAT_PDB || format == MD_IO_FORMAT_MMCIF);

    // Bonds, molecules, chains, and backbones are in general not part of the file
    if (!md_system_infer(&_system, &_initialState, nullptr)) {
        LWARNING(std::format("Could not find any bonds in '{}'", structureFile));
    }
    md_system_infer_type_colors(&_system);

    md_secondary_structure_t* secondaryStructure =
        md_system_state_secondary_structure_write(&_initialState, &_system);
    if (secondaryStructure) {
        md_dssp_compute(
            secondaryStructure,
            _system.protein_backbone.segment.count,
            _initialState.xyz,
            &_initialState.unitcell,
            &_system.protein_backbone
        );
    }

    if (trajectoryFile.has_value()) {
        LDEBUG(std::format("Loading trajectory file '{}'", *trajectoryFile));
        const std::string trajectoryPath = toUtf8(*trajectoryFile);
        const md_io_format_info_t& trajectory = fileFormat(trajectoryPath);
        if (!trajectory.publish_run) {
            throw RuntimeError(
                std::format("Unsupported format of trajectory '{}'", *trajectoryFile),
                "MolecularSystem"
            );
        }

        const bool hasRun = trajectory.publish_run(
            &_system,
            toMdString(trajectoryPath),
            toMdString(RunName),
            MD_RUN_FLAG_NONE
        );
        const md_attribute_t* positions = md_attributes_find_in(
            &_system.attributes,
            toMdString(RunName),
            MD_STR_LIT("atom/position")
        );
        if (!hasRun || !positions || positions->format.rank < 2) {
            throw RuntimeError(
                std::format("Failed to load trajectory file '{}'", *trajectoryFile),
                "MolecularSystem"
            );
        }

        const size_t numAtoms = positions->format.shape[1];
        if (numAtoms != _system.atom.count) {
            throw RuntimeError(
                std::format(
                    "The trajectory '{}' has {} atoms, but the molecule '{}' has {}",
                    *trajectoryFile, numAtoms, structureFile, _system.atom.count
                ),
                "MolecularSystem"
            );
        }

        _numFrames = positions->format.shape[0];
        _maxCachedFrames = std::max(
            MinCachedFrames,
            MaxCacheSize / (numAtoms * sizeof(md_float3_t))
        );
    }

    isSuccess = true;
}

MolecularSystem::~MolecularSystem() {
    // The readers use the files that are owned by the system
    for (md_system_extract_t* reader : _idleReaders) {
        md_system_extract_end(reader);
    }
    md_system_state_free(&_initialState);
    md_system_free(&_system);
}

const md_system_t& MolecularSystem::system() const {
    return _system;
}

const md_system_state_t& MolecularSystem::initialState() const {
    return _initialState;
}

int64_t MolecularSystem::numFrames() const {
    return _numFrames;
}

bool MolecularSystem::hasCrystalCell() const {
    return _hasCrystalCell;
}

void MolecularSystem::applyPeriodicBoundary(md_system_state_t& state) const {
    ZoneScoped;

    if (state.unitcell.flags == 0) {
        return;
    }

    md_geom_pbc(&state.xyz->x, 0, nullptr, state.num_atoms, &state.unitcell);
    md_system_unwrap(&state, &_system);

    // Making a molecule whole can move most of it out of the cell
    const size_t numMolecules = md_system_molecule_count(&_system);
    for (size_t i = 0; i < numMolecules; i++) {
        const md_molecule_t molecule = md_system_molecule(&_system, i);
        if (molecule.count < 2) {
            continue;
        }

        md_float3_t* positions = state.xyz + molecule.base;
        glm::dvec3 sum = glm::dvec3(0.0);
        for (size_t j = 0; j < molecule.count; j++) {
            const md_float3_t& p = positions[molecule.atom[j]];
            sum += glm::dvec3(p.x, p.y, p.z);
        }
        const glm::vec3 center = glm::vec3(sum / static_cast<double>(molecule.count));
        glm::vec3 wrapped = center;
        md_geom_pbc(glm::value_ptr(wrapped), 0, nullptr, 1, &state.unitcell);

        // The distance is either zero or at least the size of the cell
        const glm::vec3 offset = wrapped - center;
        if (glm::length(offset) < 0.01f) {
            continue;
        }
        for (size_t j = 0; j < molecule.count; j++) {
            md_float3_t& p = positions[molecule.atom[j]];
            p.x += offset.x;
            p.y += offset.y;
            p.z += offset.z;
        }
    }
}

std::shared_ptr<const MolecularSystem::Frame> MolecularSystem::frame(int64_t index) {
    assert_msg(index >= 0 && index < _numFrames, "Invalid frame index");

    // If a prefetch is currently reading this frame we wait for that. If it is only
    // waiting in the queue of the thread pool, we read the frame here instead
    const std::shared_ptr<CacheEntry> entry = cacheEntry(index);
    const std::scoped_lock lock(entry->mutex);
    if (!entry->isLoaded) {
        entry->frame = readFrame(index);
        entry->isLoaded = true;
    }
    return entry->frame;
}

void MolecularSystem::prefetchFrames(std::span<const int64_t> indices, ThreadPool& pool) {
    for (const int64_t index : indices) {
        {
            const std::scoped_lock lock(_cacheMutex);
            if (_cache.contains(index)) {
                continue;
            }
        }
        // Adding the entry already here prevents the frame from being enqueued repeatedly
        cacheEntry(index);
        pool.enqueue([weak = weak_from_this(), index]() {
            const std::shared_ptr<MolecularSystem> system = weak.lock();
            if (!system) {
                return;
            }
            {
                // The frame is outdated if newer ones have replaced it in the meantime.
                // Reading it anyway would remove a frame that is still in use
                const std::scoped_lock lock(system->_cacheMutex);
                if (!system->_cache.contains(index)) {
                    return;
                }
            }
            system->frame(index);
        });
    }
}

std::shared_ptr<MolecularSystem::CacheEntry> MolecularSystem::cacheEntry(int64_t index) {
    const std::scoped_lock lock(_cacheMutex);

    const auto it = _cache.find(index);
    if (it != _cache.end()) {
        _cacheUsage.splice(_cacheUsage.begin(), _cacheUsage, it->second->usage);
        return it->second;
    }

    if (_cache.size() >= _maxCachedFrames) {
        _cache.erase(_cacheUsage.back());
        _cacheUsage.pop_back();
    }
    _cacheUsage.push_front(index);
    auto entry = std::make_shared<CacheEntry>();
    entry->usage = _cacheUsage.begin();
    _cache[index] = entry;
    return entry;
}

std::shared_ptr<const MolecularSystem::Frame> MolecularSystem::readFrame(int64_t index) {
    ZoneScoped;

    md_system_extract_t* reader = nullptr;
    {
        const std::scoped_lock lock(_readerMutex);
        if (!_idleReaders.empty()) {
            reader = _idleReaders.back();
            _idleReaders.pop_back();
        }
    }
    if (!reader) {
        const std::array<md_str_t, 2> paths = {
            MD_STR_LIT("atom/position"),
            MD_STR_LIT("unitcell")
        };
        reader = md_system_extract_begin(
            &_system,
            toMdString(RunName),
            paths.data(),
            paths.size(),
            md_get_heap_allocator()
        );
    }

    auto frame = std::make_shared<Frame>();
    const size_t numAtoms = _system.atom.count;
    const size_t numBlocks = (numAtoms + AtomAlignment - 1) / AtomAlignment;
    frame->positions.resize(numBlocks * AtomAlignment);

    md_system_state_t state = {};
    state.num_atoms = numAtoms;
    state.xyz = frame->positions.data();
    const bool isSuccess = reader && md_system_extract_frame(reader, index, &state);

    if (reader) {
        const std::scoped_lock lock(_readerMutex);
        _idleReaders.push_back(reader);
    }
    if (!isSuccess) {
        LERROR(std::format("Failed to read frame {} of the trajectory", index));
        return nullptr;
    }

    if (_applyPbc) {
        applyPeriodicBoundary(state);
    }
    frame->cell = state.unitcell;

    const size_t numSegments = _system.protein_backbone.segment.count;
    if (numSegments > 0) {
        frame->secondaryStructure.resize(numSegments, MD_SECONDARY_STRUCTURE_COIL);
        md_dssp_compute(
            frame->secondaryStructure.data(),
            numSegments,
            state.xyz,
            &state.unitcell,
            &_system.protein_backbone
        );
    }
    return frame;
}

} // namespace molecule
