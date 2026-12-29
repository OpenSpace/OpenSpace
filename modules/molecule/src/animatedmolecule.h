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

#ifndef __OPENSPACE_MODULE_MOLECULE___ANIMATEDMOLECULE___H__
#define __OPENSPACE_MODULE_MOLECULE___ANIMATEDMOLECULE___H__

#include <modules/molecule/src/def.h>
#include <modules/molecule/src/framecache.h>
#include <openspace/glm.h>
#include <md_gl_mol.h>
#include <md_system_state.h>
#include <memory>
#include <optional>

namespace openspace { class ThreadPool; }

namespace molecule {

/**
 * Moves every molecule of the \p state such that its center is located inside of the
 * periodic cell. Molecules that are split by the boundary of the cell are made whole.
 * Nothing is changed if the \p state does not have a periodic cell.
 *
 * \param system The system to which the atoms belong
 * \param state The positions of all atoms of the \p system and the cell
 */
void applyPeriodicBoundary(const md_system_t& system, md_system_state_t& state);

/**
 * The atoms of a MolecularSystem at one point in time and the OpenGL buffers from which
 * they are drawn.
 */
class AnimatedMolecule {
public:
    /**
     * Shows the initial state of the \p system. Requires an active OpenGL context.
     *
     * \param system The system that is shown
     */
    void initialize(std::shared_ptr<const MolecularSystem> system);

    /**
     * Releases all resources. Requires an active OpenGL context.
     */
    void deinitialize();

    /**
     * Moves the atoms to where they are in the trajectory, interpolated between the
     * frames around \p frame. Until the next call, the atoms are rendered as moving away
     * from where they were before. Requires an active OpenGL context.
     *
     * \param frame The frame, whose fractional part is the position between two frames
     * \param applyPbc Whether the periodic boundary is applied to the interpolated
     *        positions, see applyPeriodicBoundary()
     * \param pool The thread pool that reads what was not prefetched
     *
     * \pre The molecule must be initialized and its system must have a trajectory
     */
    void setFrame(double frame, ApplyPbc applyPbc, openspace::ThreadPool& pool);

    /**
     * Starts to read what is needed to show \p frame, without waiting for it. This only
     * has an effect on how long the setFrame() for that frame takes.
     *
     * \param frame The frame that is probably shown next
     * \param pool The thread pool that reads the trajectory
     *
     * \pre The molecule must be initialized and its system must have a trajectory
     */
    void prefetch(double frame, openspace::ThreadPool& pool);

    const MolecularSystem& system() const;

    /**
     * Returns the state that is currently shown. This is the initial state, which is
     * shared by all molecules of the same system, until the first call to setFrame().
     */
    const md_system_state_t& state() const;
    md_gl_mol_t& glMolecule();

    /**
     * Returns the center of the box around all atoms in ångström.
     */
    glm::dvec3 center() const;

    /**
     * Returns the radius of the sphere around the center() that contains the centers of
     * all atoms in ångström.
     */
    double radius() const;

    /**
     * Returns the largest radius of all atoms in ångström.
     */
    double maxAtomRadius() const;

    /**
     * Returns the center of the periodic cell in ångström, or the origin if there is
     * none or if the system does not have a trajectory.
     */
    glm::dvec3 cellCenter() const;

private:
    std::shared_ptr<const MolecularSystem> _system;
    /// Only exists if the system has a trajectory
    std::optional<FrameCache> _frames;
    /// The interpolated frame of the trajectory. Empty until the first one is shown
    md_system_state_t _state = {};
    md_gl_mol_t _glMolecule = {};
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___ANIMATEDMOLECULE___H__
