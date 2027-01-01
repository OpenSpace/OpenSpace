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

#include <modules/molecule/src/animatedmolecule.h>

#include <modules/molecule/src/molecularsystem.h>
#include <openspace/glm.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/profiling.h>
#include <core/md_allocator.h>
#include <core/md_geom.h>
#include <md_backbone.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
#include <span>
#include <utility>

namespace {
    using namespace openspace;

    using FramePtr = const md_system_state_t*;

    // Returns the frames that are needed to interpolate at the position of the frame
    std::array<int64_t, 4> interpolatedFrames(double frame, int64_t numFrames) {
        const int64_t index = static_cast<int64_t>(frame);
        const int64_t last = numFrames - 1;
        return {
            std::clamp<int64_t>(index - 1, 0, last),
            std::clamp<int64_t>(index, 0, last),
            std::clamp<int64_t>(index + 1, 0, last),
            std::clamp<int64_t>(index + 2, 0, last)
        };
    }

    struct Bounds {
        glm::vec3 min = glm::vec3(std::numeric_limits<float>::max());
        glm::vec3 max = glm::vec3(std::numeric_limits<float>::lowest());
        glm::dvec3 center = glm::dvec3(0.0);
    };

    Bounds calculateBounds(const glm::vec3* positions,
                           std::span<const md_atom_idx_t> atoms)
    {
        Bounds result;
        for (const md_atom_idx_t atom : atoms) {
            const glm::vec3& position = positions[atom];
            result.min = glm::min(result.min, position);
            result.max = glm::max(result.max, position);
            result.center += glm::dvec3(position);
        }
        result.center /= static_cast<double>(atoms.size());
        return result;
    }

    bool isLargerThanHalf(const Bounds& bounds, const glm::dmat3& cell) {
        const glm::dvec3 size = glm::dvec3(bounds.max - bounds.min);
        for (int i = 0; i < 3; i++) {
            if (cell[i][i] > 0.0 && size[i] >= 0.5 * cell[i][i]) {
                return true;
            }
        }
        return false;
    }
} // namespace

namespace molecule {

void applyPeriodicBoundary(const md_system_t& system, md_system_state_t& state) {
    ZoneScoped;

    // The columns are the axes of the cell. The ones that are not periodic have no size
    glm::dmat3 cell = glm::dmat3(0.0);
    md_unitcell_A_extract_double(reinterpret_cast<double(*)[3]>(&cell), &state.unitcell);

    const size_t numMolecules = md_system_molecule_count(&system);
    for (size_t i = 0; i < numMolecules; i++) {
        const md_molecule_t molecule = md_system_molecule(&system, i);
        const std::span<const md_atom_idx_t> atoms = std::span(
            molecule.atom,
            molecule.count
        );
        glm::vec3* positions = reinterpret_cast<glm::vec3*>(state.xyz + molecule.base);

        Bounds bounds = calculateBounds(positions, atoms);
        if (isLargerThanHalf(bounds, cell)) {
            // Only these can be split by the boundary of the cell. Almost all molecules
            // are smaller, so checking this first is a lot faster than unwrapping them
            md_geom_unwrap(
                glm::value_ptr(*positions),
                sizeof(glm::vec3),
                molecule.atom,
                molecule.parent,
                molecule.count,
                &state.unitcell
            );
            bounds = calculateBounds(positions, atoms);
        }

        // An axis can also have components along the previous ones, so the last is first
        glm::dvec3 offset = glm::dvec3(0.0);
        for (int j = 2; j >= 0; j--) {
            if (cell[j][j] > 0.0) {
                const double center = bounds.center[j] + offset[j];
                offset -= std::floor(center / cell[j][j]) * cell[j];
            }
        }
        if (offset != glm::dvec3(0.0)) {
            for (const md_atom_idx_t atom : atoms) {
                positions[atom] += glm::vec3(offset);
            }
        }
    }
}

void AnimatedMolecule::initialize(std::shared_ptr<const MolecularSystem> system) {
    _system = std::move(system);
    if (_system->numFrames() > 0) {
        _frames.emplace(_system);
    }
    const md_system_t& sys = _system->system();

    // This also moves the atoms to the reference state of the system
    md_gl_mol_init(&_glMolecule, &sys, md_get_heap_allocator());

    const md_secondary_structure_t* structure =
        md_system_state_secondary_structure(&sys.reference, &sys);
    if (structure && _glMolecule.backbone.count > 0) {
        const md_temp_scope_t memory = md_temp_begin();
        defer { md_temp_end(memory); };

        md_gl_secondary_structure_t* weights = md_temp_alloc_array(
            memory,
            md_gl_secondary_structure_t,
            sys.protein_backbone.segment.count
        );
        md_gl_secondary_structure_weights(
            weights,
            &structure,
            1,
            0.f,
            &sys.protein_backbone,
            nullptr
        );
        md_gl_spline_set_cartoon(&_glMolecule.backbone, weights);
    }
}

void AnimatedMolecule::deinitialize() {
    if (!_system) {
        return;
    }
    md_gl_mol_free(&_glMolecule);
    md_system_state_free(&_state);
    _glMolecule = {};
    _state = {};
    _frames.reset();
    _system = nullptr;
}

void AnimatedMolecule::setFrame(double frame, ApplyPbc applyPbc, ThreadPool& pool) {
    ZoneScoped;

    assert_msg(_system, "Molecule was not initialized");
    assert_msg(_frames, "Molecule does not have a trajectory");

    const int64_t numFrames = _system->numFrames();
    frame = std::clamp(frame, 0.0, static_cast<double>(numFrames - 1));
    const float t = static_cast<float>(frame - std::floor(frame));

    // All of them are read at the same time
    const std::array<int64_t, 4> indices = interpolatedFrames(frame, numFrames);
    _frames->request(indices, pool);

    std::array<FramePtr, 4> frames;
    for (size_t i = 0; i < frames.size(); i++) {
        frames[i] = _frames->frame(indices[i]);
        if (!frames[i]) {
            // The error was already logged when the frame was read
            return;
        }
    }

    // A Catmull-Rom spline, which passes through the positions in each frame
    constexpr float TangentScale = 0.5f;
    std::array<float, 4> weights;
    md_geom_cubic_spline_weights(weights.data(), t, TangentScale);

    const md_system_t& sys = _system->system();
    if (_state.num_atoms == 0) {
        _state.alloc = md_get_heap_allocator();
        md_system_state_init(&_state, sys.atom.count);
    }
    md_system_state_interpolate(&_state, frames.data(), weights.data(), nullptr);
    _state.frame = frame;

    if (applyPbc) {
        applyPeriodicBoundary(sys, _state);
    }

    md_gl_mol_set_xyz(&_glMolecule, _state.xyz, &_state.unitcell, true);

    md_secondary_structure_t* structure =
        md_system_state_secondary_structure_write(&_state, &sys);
    if (structure && _glMolecule.backbone.count > 0) {
        std::array<const md_secondary_structure_t*, 4> structures;
        for (size_t i = 0; i < frames.size(); i++) {
            structures[i] = md_system_state_secondary_structure(frames[i], &sys);
        }
        const size_t numSegments = sys.protein_backbone.segment.count;
        std::copy_n(t < 0.5f ? structures[1] : structures[2], numSegments, structure);

        const md_temp_scope_t memory = md_temp_begin();
        defer { md_temp_end(memory); };

        md_gl_secondary_structure_t* cartoon =
            md_temp_alloc_array(memory, md_gl_secondary_structure_t, numSegments);
        md_gl_secondary_structure_weights(
            cartoon,
            structures.data(),
            structures.size(),
            t,
            &sys.protein_backbone,
            nullptr
        );
        md_gl_spline_set_cartoon(&_glMolecule.backbone, cartoon);
    }
}

void AnimatedMolecule::prefetch(double frame, ThreadPool& pool) {
    assert_msg(_system, "Molecule was not initialized");
    assert_msg(_frames, "Molecule does not have a trajectory");

    _frames->request(interpolatedFrames(frame, _system->numFrames()), pool);
}

const MolecularSystem& AnimatedMolecule::system() const {
    return *_system;
}

const md_system_state_t& AnimatedMolecule::state() const {
    return _state.num_atoms > 0 ? _state : _system->system().reference;
}

md_gl_mol_t& AnimatedMolecule::glMolecule() {
    return _glMolecule;
}

glm::dvec3 AnimatedMolecule::center() const {
    const md_float3_t& lower = _glMolecule.atoms.box[0];
    const md_float3_t& upper = _glMolecule.atoms.box[1];
    return glm::dvec3(lower.x + upper.x, lower.y + upper.y, lower.z + upper.z) * 0.5;
}

double AnimatedMolecule::radius() const {
    const md_float3_t& lower = _glMolecule.atoms.box[0];
    const md_float3_t& upper = _glMolecule.atoms.box[1];
    const glm::dvec3 size =
        glm::dvec3(upper.x, upper.y, upper.z) - glm::dvec3(lower.x, lower.y, lower.z);
    return glm::length(size) * 0.5;
}

double AnimatedMolecule::maxAtomRadius() const {
    return _glMolecule.atoms.max_radius;
}

glm::dvec3 AnimatedMolecule::cellCenter() const {
    if (_system->numFrames() == 0) {
        // This can be the cell of a crystal, which the atoms can be outside of
        return glm::dvec3(0.0);
    }
    const md_unitcell_t& c = state().unitcell;
    return glm::dvec3(c.x + c.xy + c.xz, c.y + c.yz, c.z) * 0.5;
}

} // namespace molecule
