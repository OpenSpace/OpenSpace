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

#ifndef __OPENSPACE_MODULE_MOLECULE___MOLECULARSYSTEM___H__
#define __OPENSPACE_MODULE_MOLECULE___MOLECULARSYSTEM___H__

#include <modules/molecule/src/def.h>
#include <md_run.h>
#include <md_system.h>
#include <cstdint>
#include <filesystem>
#include <memory>
#include <optional>
#include <vector>

namespace molecule {

/**
 * A molecular structure, and optionally its trajectory, as they were read from file. This
 * is shared by all renderables that show the same files, and does not change after it was
 * loaded. All functions can be called from any thread.
 */
class MolecularSystem {
public:
    struct Frame {
        /// One position per atom, followed by the padding that mdlib requires
        std::vector<md_float3_t> positions;
        md_unitcell_t cell = {};
        /// One value per segment of the protein backbone
        std::vector<md_secondary_structure_t> secondaryStructure;
    };

    /**
     * Returns the system for the provided files. If it is already in use somewhere else,
     * that instance is returned, otherwise the files are loaded.
     *
     * \param structureFile The file that contains the atoms
     * \param trajectoryFile The file that contains the frames, if there is one
     * \param applyPbc Whether the periodic boundary is applied to each frame of the
     *        trajectory, see applyPeriodicBoundary()
     *
     * \throw RuntimeError If one of the files could not be loaded or if they do not have
     *        the same number of atoms
     */
    static std::shared_ptr<MolecularSystem> load(
        const std::filesystem::path& structureFile,
        const std::optional<std::filesystem::path>& trajectoryFile,
        ApplyPbc applyPbc);

    MolecularSystem(const std::filesystem::path& structureFile,
        const std::optional<std::filesystem::path>& trajectoryFile,
        ApplyPbc applyPbc);
    ~MolecularSystem();

    MolecularSystem(const MolecularSystem&) = delete;
    MolecularSystem& operator=(const MolecularSystem&) = delete;

    const md_system_t& system() const;

    /**
     * Returns the atoms as they are in the structure file.
     */
    const md_system_state_t& initialState() const;

    /**
     * Returns the number of frames in the trajectory, which is 0 if there is none.
     */
    int64_t numFrames() const;

    /**
     * Returns whether the periodic cell of the initialState() is the one of a crystal,
     * which PDB and mmCIF files contain for structures that were determined by
     * crystallography. In contrast to the cell of a simulation, the atoms are not
     * necessarily located inside of it.
     */
    bool hasCrystalCell() const;

    /**
     * Moves every molecule of the \p state such that its center is located inside of the
     * periodic cell. Molecules that are split by the boundary of the cell are made whole.
     * Nothing is changed if the \p state does not have a periodic cell.
     *
     * \param state The positions of all atoms of this system and the cell
     */
    void applyPeriodicBoundary(md_system_state_t& state) const;

    /**
     * Creates an object that reads frames of the trajectory. It keeps the file open and
     * can only be used by one thread at a time. The caller has to release it with
     * `md_system_extract_end` before this system is destroyed.
     */
    md_system_extract_t* createReader() const;

    /**
     * Reads a frame of the trajectory, applies the periodic boundary if that was
     * requested when the system was loaded, and determines the secondary structure.
     *
     * \param reader The object that was returned by #createReader
     * \param index The index of the frame
     * \param frame The frame that is overwritten
     * \return `true` if the frame could be read
     *
     * \pre \p index must be at least 0 and less than #numFrames
     */
    bool readFrame(md_system_extract_t* reader, int64_t index, Frame& frame) const;

private:
    md_system_t _system = {};
    md_system_state_t _initialState = {};
    bool _hasCrystalCell = false;
    int64_t _numFrames = 0;
    const ApplyPbc _applyPbc;
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___MOLECULARSYSTEM___H__
