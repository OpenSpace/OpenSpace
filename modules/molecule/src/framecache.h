/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2027                                                               *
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

#ifndef __OPENSPACE_MODULE_MOLECULE___FRAMECACHE___H__
#define __OPENSPACE_MODULE_MOLECULE___FRAMECACHE___H__

#include <modules/molecule/src/molecularsystem.h>
#include <core/md_common.h>
#include <core/md_lru_cache.inl>
#include <array>
#include <cstdint>
#include <memory>
#include <span>

namespace openspace { class ThreadPool; }

namespace molecule {

/**
 * Reads the frames of a trajectory in the background and keeps the ones that were used
 * most recently in memory. All functions have to be called from the same thread.
 */
class FrameCache {
public:
    /// Drawing a molecule requires four frames. The other half is for the next image
    static constexpr size_t NumSlots = 8;

    /**
     * \param system The system that contains the trajectory
     */
    explicit FrameCache(std::shared_ptr<const MolecularSystem> system);

    /**
     * Starts to read those of the frames that are not in memory yet. These replace the
     * ones that have not been used for the longest time.
     *
     * \param indices The indices of the frames
     * \param pool The thread pool that reads the frames
     *
     * \pre All \p indices must be at least 0 and less than the number of frames
     */
    void request(std::span<const int64_t> indices, openspace::ThreadPool& pool);

    /**
     * Returns a frame that was requested before and waits until it has been read if
     * necessary. It can be used until #NumSlots other frames have been requested.
     *
     * \param index The index of the frame
     * \return The frame, or `nullptr` if it could not be read, was not requested, or was
     *         replaced by others since then
     */
    const md_system_state_t* frame(int64_t index) const;

private:
    struct Slot;

    /// The thread pool also owns a slot while it is reading a frame into it
    std::array<std::shared_ptr<Slot>, NumSlots> _slots;
    md_lru_cache8_t _usage = 0;
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___FRAMECACHE___H__
