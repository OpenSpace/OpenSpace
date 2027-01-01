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

#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <core/md_allocator.h>
#include <md_attributes.h>
#include <md_dssp.h>
#include <md_infer.h>
#include <md_io.h>
#include <algorithm>
#include <array>
#include <format>
#include <map>
#include <mutex>
#include <string>
#include <string_view>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "MolecularSystem";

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

    void computeSecondaryStructure(const md_system_t& system, md_system_state_t& state) {
        md_secondary_structure_t* structure =
            md_system_state_secondary_structure_write(&state, &system);
        // There is none without a protein
        if (structure) {
            md_dssp_compute(
                structure,
                system.protein_backbone.segment.count,
                state.xyz,
                &state.unitcell,
                &system.protein_backbone
            );
        }
    }
} // namespace

namespace molecule {

std::shared_ptr<MolecularSystem> MolecularSystem::load(
                                               const std::filesystem::path& structureFile,
                       const std::optional<std::filesystem::path>& trajectoryFile)
{
    using Key = std::pair<std::filesystem::path, std::filesystem::path>;
    static std::map<Key, std::weak_ptr<MolecularSystem>> loadedSystems;
    static std::mutex mutex;

    const std::scoped_lock lock(mutex);
    std::erase_if(loadedSystems, [](const auto& e) { return e.second.expired(); });

    const Key key = {
        structureFile,
        trajectoryFile.value_or(std::filesystem::path())
    };
    std::shared_ptr<MolecularSystem> system = loadedSystems[key].lock();
    if (!system) {
        system = std::make_shared<MolecularSystem>(structureFile, trajectoryFile);
        loadedSystems[key] = system;
    }
    return system;
}

MolecularSystem::MolecularSystem(const std::filesystem::path& structureFile,
                           const std::optional<std::filesystem::path>& trajectoryFile)
{
    ZoneScoped;

    _system.alloc = md_get_heap_allocator();
    md_system_state_t state = {};
    state.alloc = md_get_heap_allocator();
    defer { md_system_state_free(&state); };
    // The destructor is not called if the constructor throws
    bool isSuccess = false;
    defer {
        if (!isSuccess) {
            md_system_free(&_system);
        }
    };

    LDEBUG(std::format("Loading molecule file '{}'", structureFile));
    const std::string structurePath = toUtf8(structureFile);
    // Formats are identified by their extension and, if that is ambiguous, their contents
    const md_io_format_info_t& structure = *md_io_format_info(
        md_io_format_from_file(toMdString(structurePath))
    );
    if (!structure.system_init) {
        throw RuntimeError(
            std::format("Unsupported format of molecule file '{}'", structureFile),
            "MolecularSystem"
        );
    }
    const md_load_desc_t description = {};
    const bool hasLoaded = structure.system_init(
        &_system,
        &state,
        toMdString(structurePath),
        &description
    );
    if (!hasLoaded || _system.atom.count == 0) {
        throw RuntimeError(
            std::format("Failed to load molecule file '{}'", structureFile),
            "MolecularSystem"
        );
    }

    if (structure.flags & MD_IO_FLAG_NEEDS_COORDINATES) {
        // A topology, such as PSF, whose atoms start where they are in the first frame
        const bool hasPositions =
            trajectoryFile.has_value() &&
            md_io_state_init_from_file(
                &state,
                toMdString(toUtf8(*trajectoryFile)),
                _system.atom.count,
                &description
            );
        if (!hasPositions) {
            throw RuntimeError(
                std::format(
                    "The molecule file '{}' has no positions and requires a trajectory "
                    "with the same number of atoms",
                    structureFile
                ),
                "MolecularSystem"
            );
        }
    }

    // Bonds, molecules, chains, and backbones are in general not part of the file. The
    // state becomes the reference of the system
    md_system_infer(&_system, &state, nullptr);
    md_system_infer_type_colors(&_system);

    computeSecondaryStructure(_system, _system.reference);

    if (trajectoryFile.has_value()) {
        LDEBUG(std::format("Loading trajectory file '{}'", *trajectoryFile));
        const std::string trajectoryPath = toUtf8(*trajectoryFile);
        const md_io_format_info_t& trajectory = *md_io_format_info(
            md_io_format_from_file(toMdString(trajectoryPath))
        );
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
    }

    isSuccess = true;
}

MolecularSystem::~MolecularSystem() {
    md_system_free(&_system);
}

const md_system_t& MolecularSystem::system() const {
    return _system;
}

int64_t MolecularSystem::numFrames() const {
    return _numFrames;
}

md_system_extract_t* MolecularSystem::createReader() const {
    const std::array<md_str_t, 2> paths = {
        MD_STR_LIT("atom/position"),
        MD_STR_LIT("unitcell")
    };
    return md_system_extract_begin(
        &_system,
        toMdString(RunName),
        paths.data(),
        paths.size(),
        md_get_heap_allocator()
    );
}

bool MolecularSystem::readFrame(md_system_extract_t* reader, int64_t index,
                                md_system_state_t& state) const
{
    ZoneScoped;

    assert_msg(index >= 0 && index < _numFrames, "Invalid frame index");

    if (state.num_atoms == 0) {
        state.alloc = md_get_heap_allocator();
        md_system_state_init(&state, _system.atom.count);
    }
    if (!reader || !md_system_extract_frame(reader, index, &state)) {
        LERROR(std::format("Failed to read frame {} of the trajectory", index));
        return false;
    }

    computeSecondaryStructure(_system, state);
    return true;
}

} // namespace molecule
