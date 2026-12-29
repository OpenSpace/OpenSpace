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
    using SecondaryStructurePtr = const md_secondary_structure_t*;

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

    bool isSame(const md_gl_secondary_structure_t& a,
                const md_gl_secondary_structure_t& b)
    {
        return a.helix == b.helix && a.sheet == b.sheet;
    }

    // Single segments without a structure in the middle of a helix or a sheet are noise
    // in the classification and would cause the cartoon to flicker
    void fillIsolatedCoils(std::span<md_gl_secondary_structure_t> weights,
                           const md_protein_backbone_data_t& backbone)
    {
        const md_gl_secondary_structure_t coil = {};
        for (size_t i = 0; i < backbone.range.count; i++) {
            const size_t end = backbone.range.offset[i + 1];
            for (size_t j = backbone.range.offset[i] + 1; j + 1 < end; j++) {
                if (isSame(weights[j], coil) && isSame(weights[j - 1], weights[j + 1])) {
                    weights[j] = weights[j - 1];
                }
            }
        }
    }

    // Blends the secondary structure between the two frames in the middle. The outer ones
    // are used to remove changes that only last for a single frame
    void blendSecondaryStructure(std::span<md_gl_secondary_structure_t> weights,
                                 const std::array<SecondaryStructurePtr, 4>& f, float t)
    {
        // Eases in and out of the change
        const float blend = t * t * t * (t * (t * 6.f - 15.f) + 10.f);

        for (size_t i = 0; i < weights.size(); i++) {
            std::array<md_gl_secondary_structure_t, 4> w;
            for (size_t j = 0; j < w.size(); j++) {
                w[j] = md_gl_secondary_structure_convert(f[j][i]);
            }

            const md_gl_secondary_structure_t a = isSame(w[0], w[2]) ? w[0] : w[1];
            const md_gl_secondary_structure_t b = isSame(a, w[3]) ? a : w[2];
            weights[i] = {
                .helix = std::lerp(a.helix, b.helix, blend),
                .sheet = std::lerp(a.sheet, b.sheet, blend)
            };
        }
    }

    md_unitcell_t interpolateCell(const std::array<FramePtr, 4>& f,
                                  const std::array<float, 4>& w)
    {
        std::array<double, 6> p = {};
        for (size_t i = 0; i < f.size(); i++) {
            const md_unitcell_t& cell = f[i]->unitcell;
            const std::array<double, 6> v = {
                cell.x, cell.y, cell.z, cell.xy, cell.xz, cell.yz
            };
            for (size_t j = 0; j < p.size(); j++) {
                p[j] += static_cast<double>(w[i]) * v[j];
            }
        }
        return md_unitcell_from_basis_parameters(p[0], p[1], p[2], p[3], p[4], p[5]);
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

        const size_t numSegments = sys.protein_backbone.segment.count;
        const std::span<md_gl_secondary_structure_t> weights = std::span(
            md_temp_alloc_array(memory, md_gl_secondary_structure_t, numSegments),
            numSegments
        );
        std::transform(
            structure,
            structure + numSegments,
            weights.begin(),
            md_gl_secondary_structure_convert
        );
        fillIsolatedCoils(weights, sys.protein_backbone);
        md_gl_spline_set_cartoon(&_glMolecule.backbone, weights.data());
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

    const std::array<const md_float3_t*, 4> positions = {
        frames[0]->xyz,
        frames[1]->xyz,
        frames[2]->xyz,
        frames[3]->xyz
    };
    const md_system_t& sys = _system->system();
    if (_state.num_atoms == 0) {
        _state.alloc = md_get_heap_allocator();
        md_system_state_init(&_state, sys.atom.count);
    }
    _state.unitcell = interpolateCell(frames, weights);
    _state.frame = frame;
    md_geom_interpolate_cubic_weighted(
        _state.xyz,
        positions.data(),
        _state.num_atoms,
        &_state.unitcell,
        weights.data()
    );

    if (applyPbc) {
        applyPeriodicBoundary(sys, _state);
    }

    md_gl_mol_set_xyz(&_glMolecule, _state.xyz, &_state.unitcell, true);

    md_secondary_structure_t* structure =
        md_system_state_secondary_structure_write(&_state, &sys);
    if (structure && _glMolecule.backbone.count > 0) {
        std::array<SecondaryStructurePtr, 4> structures;
        for (size_t i = 0; i < frames.size(); i++) {
            structures[i] = md_system_state_secondary_structure(frames[i], &sys);
        }
        const size_t numSegments = sys.protein_backbone.segment.count;
        std::copy_n(t < 0.5f ? structures[1] : structures[2], numSegments, structure);

        const md_temp_scope_t memory = md_temp_begin();
        defer { md_temp_end(memory); };

        const std::span<md_gl_secondary_structure_t> cartoon = std::span(
            md_temp_alloc_array(memory, md_gl_secondary_structure_t, numSegments),
            numSegments
        );
        blendSecondaryStructure(cartoon, structures, t);
        fillIsolatedCoils(cartoon, sys.protein_backbone);
        md_gl_spline_set_cartoon(&_glMolecule.backbone, cartoon.data());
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
