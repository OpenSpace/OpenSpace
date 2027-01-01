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

#include <modules/molecule/src/framecache.h>

#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/profiling.h>
#include <openspace/util/threadpool.h>
#include <algorithm>
#include <atomic>

namespace {
    using namespace openspace;
} // namespace

namespace molecule {

struct FrameCache::Slot {
    ~Slot() {
        // The reader uses the files that are owned by the system
        md_system_extract_end(reader);
        md_system_state_free(&frame);
    }

    std::shared_ptr<const MolecularSystem> system;
    /// Keeps the trajectory file open and is created when the slot is used first
    md_system_extract_t* reader = nullptr;

    int64_t index = -1;
    md_system_state_t frame = {};
    bool isValid = false;
    /// The thread pool owns the reader, the frame, and its validity until this is set
    std::atomic<bool> isReady = true;
};

FrameCache::FrameCache(std::shared_ptr<const MolecularSystem> system) {
    for (std::shared_ptr<Slot>& s : _slots) {
        s = std::make_shared<Slot>();
        s->system = system;
    }
    md_lru_cache8_init(&_usage);
}

void FrameCache::request(std::span<const int64_t> indices, ThreadPool& pool) {
    for (const int64_t index : indices) {
        assert_msg(
            index >= 0 && index < _slots.front()->system->numFrames(),
            "Invalid frame index"
        );

        const auto it = std::ranges::find_if(
            _slots,
            [index](const std::shared_ptr<Slot>& s) { return s->index == index; }
        );
        if (it != _slots.end()) {
            md_lru_cache8_set_mru(&_usage, static_cast<int>(it - _slots.begin()));
            continue;
        }

        const int oldest = md_lru_cache8_get_lru(_usage);
        md_lru_cache8_set_mru(&_usage, oldest);
        const std::shared_ptr<Slot>& slot = _slots[oldest];
        // This frame can still be in the process of being read after a jump in time
        slot->isReady.wait(false);
        slot->index = index;
        slot->isReady = false;
        pool.enqueue([weak = std::weak_ptr(slot)]() {
            // There is no need to read the frame if the cache was destroyed in the
            // meantime
            const std::shared_ptr<Slot> s = weak.lock();
            if (!s) {
                return;
            }
            defer {
                s->isReady = true;
                s->isReady.notify_all();
            };

            s->isValid = false;
            if (!s->reader) {
                s->reader = s->system->createReader();
            }
            s->isValid = s->system->readFrame(s->reader, s->index, s->frame);
        });
    }
}

const md_system_state_t* FrameCache::frame(int64_t index) const {
    ZoneScoped;

    const auto it = std::ranges::find_if(
        _slots,
        [index](const std::shared_ptr<Slot>& s) { return s->index == index; }
    );
    if (it == _slots.end()) {
        return nullptr;
    }

    const Slot& s = **it;
    s.isReady.wait(false);
    return s.isValid ? &s.frame : nullptr;
}

} // namespace molecule
