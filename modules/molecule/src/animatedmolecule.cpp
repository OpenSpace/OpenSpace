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
#include <openspace/misc/assert.h>
#include <openspace/misc/profiling.h>
#include <core/md_allocator.h>
#include <core/md_geom.h>
#include <md_backbone.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <span>
#include <vector>

namespace {
    using namespace openspace;

    using Weights = std::vector<md_gl_secondary_structure_t>;
    using FramePtr = std::shared_ptr<const molecule::MolecularSystem::Frame>;

    bool isSame(const md_gl_secondary_structure_t& a,
                const md_gl_secondary_structure_t& b)
    {
        return a.helix == b.helix && a.sheet == b.sheet;
    }

    // Single segments without a structure in the middle of a helix or a sheet are noise
    // in the classification and would cause the cartoon to flicker
    void fillIsolatedCoils(Weights& weights, const md_protein_backbone_data_t& backbone) {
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

    Weights convertSecondaryStructure(std::span<const md_secondary_structure_t> values) {
        Weights result;
        result.reserve(values.size());
        for (const md_secondary_structure_t value : values) {
            result.push_back(md_gl_secondary_structure_convert(value));
        }
        return result;
    }

    // Blends the secondary structure between the two frames in the middle. The outer ones
    // are used to remove changes that only last for a single frame
    Weights blendSecondaryStructure(const std::array<FramePtr, 4>& f, float t) {
        const std::array<Weights, 4> w = {
            convertSecondaryStructure(f[0]->secondaryStructure),
            convertSecondaryStructure(f[1]->secondaryStructure),
            convertSecondaryStructure(f[2]->secondaryStructure),
            convertSecondaryStructure(f[3]->secondaryStructure)
        };

        // Eases in and out of the change
        const float blend = t * t * t * (t * (t * 6.f - 15.f) + 10.f);

        Weights result;
        result.reserve(w[0].size());
        for (size_t i = 0; i < w[0].size(); i++) {
            const md_gl_secondary_structure_t a =
                isSame(w[0][i], w[2][i]) ? w[0][i] : w[1][i];
            const md_gl_secondary_structure_t b = isSame(a, w[3][i]) ? a : w[2][i];
            result.push_back({
                .helix = std::lerp(a.helix, b.helix, blend),
                .sheet = std::lerp(a.sheet, b.sheet, blend)
            });
        }
        return result;
    }

    md_unitcell_t interpolateCell(const std::array<FramePtr, 4>& f,
                                  const std::array<float, 4>& w)
    {
        std::array<double, 6> p = {};
        for (size_t i = 0; i < f.size(); i++) {
            const md_unitcell_t& cell = f[i]->cell;
            const std::array<double, 6> v = {
                cell.x, cell.y, cell.z, cell.xy, cell.xz, cell.yz
            };
            for (size_t j = 0; j < p.size(); j++) {
                p[j] += static_cast<double>(w[i]) * v[j];
            }
        }
        return md_unitcell_from_basis_parameters(p[0], p[1], p[2], p[3], p[4], p[5]);
    }
} // namespace

namespace molecule {

void AnimatedMolecule::initialize(std::shared_ptr<MolecularSystem> system) {
    _system = std::move(system);
    const md_system_t& sys = _system->system();
    const md_system_state_t& initialState = _system->initialState();

    md_gl_mol_init(&_glMolecule, &sys, md_get_heap_allocator());
    md_gl_mol_set_xyz(&_glMolecule, initialState.xyz, nullptr);

    const md_secondary_structure_t* structure =
        md_system_state_secondary_structure(&initialState, &sys);
    if (structure && _glMolecule.backbone.count > 0) {
        Weights weights = convertSecondaryStructure(
            std::span(structure, sys.protein_backbone.segment.count)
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
    _system = nullptr;
}

void AnimatedMolecule::setFrame(double frame, ApplyPbc applyPbc) {
    ZoneScoped;

    assert_msg(_system, "Molecule was not initialized");
    assert_msg(_system->numFrames() > 0, "Molecule does not have a trajectory");

    const int64_t last = _system->numFrames() - 1;
    frame = std::clamp(frame, 0.0, static_cast<double>(last));
    const int64_t index = static_cast<int64_t>(frame);
    const float t = static_cast<float>(frame - static_cast<double>(index));

    const std::array<FramePtr, 4> frames = {
        _system->frame(std::max<int64_t>(index - 1, 0)),
        _system->frame(index),
        _system->frame(std::min(index + 1, last)),
        _system->frame(std::min(index + 2, last))
    };
    const bool hasFrames = std::all_of(
        frames.begin(),
        frames.end(),
        [](const FramePtr& f) { return f != nullptr; }
    );
    if (!hasFrames) {
        // The error was already logged when the frame was read
        return;
    }

    // A Catmull-Rom spline, which passes through the positions in each frame
    constexpr float TangentScale = 0.5f;
    std::array<float, 4> weights;
    md_geom_cubic_spline_weights(weights.data(), t, TangentScale);

    const std::array<const md_float3_t*, 4> positions = {
        frames[0]->positions.data(),
        frames[1]->positions.data(),
        frames[2]->positions.data(),
        frames[3]->positions.data()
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
        _system->applyPeriodicBoundary(_state);
    }
    md_gl_mol_set_xyz(&_glMolecule, _state.xyz, nullptr);

    md_secondary_structure_t* structure =
        md_system_state_secondary_structure_write(&_state, &sys);
    if (structure && _glMolecule.backbone.count > 0) {
        const std::vector<md_secondary_structure_t>& nearest =
            t < 0.5f ? frames[1]->secondaryStructure : frames[2]->secondaryStructure;
        std::copy(nearest.begin(), nearest.end(), structure);

        Weights blended = blendSecondaryStructure(frames, t);
        fillIsolatedCoils(blended, sys.protein_backbone);
        md_gl_spline_set_cartoon(&_glMolecule.backbone, blended.data());
    }
}

const MolecularSystem& AnimatedMolecule::system() const {
    return *_system;
}

MolecularSystem& AnimatedMolecule::system() {
    return *_system;
}

const md_system_state_t& AnimatedMolecule::state() const {
    return _state.num_atoms > 0 ? _state : _system->initialState();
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
    if (_system->hasCrystalCell()) {
        return glm::dvec3(0.0);
    }
    const md_unitcell_t& c = state().unitcell;
    return glm::dvec3(c.x + c.xy + c.xz, c.y + c.yz, c.z) * 0.5;
}

} // namespace molecule
