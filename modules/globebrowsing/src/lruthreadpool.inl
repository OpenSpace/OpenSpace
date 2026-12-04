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

#include <modules/globebrowsing/src/lruthreadpool.h>
#include <utility>

namespace openspace {

template <typename KeyType>
LRUThreadPoolWorker<KeyType>::LRUThreadPoolWorker(LRUThreadPool<KeyType>& pool)
    : _pool(pool)
{}

template <typename KeyType>
void LRUThreadPoolWorker<KeyType>::operator()(std::stop_token stopToken) {
    std::function<void()> task;
    while (true) {
        // Acquire lock
        {
            std::unique_lock lock(_pool._queueMutex);

            // Wait for a work item or until the pool is stopped
            _pool._condition.wait(
                lock,
                stopToken,
                [this]() { return !_pool._queuedTasks.isEmpty(); }
            );

            if (stopToken.stop_requested()) {
                // Exit if the pool is stopped
                return;
            }

            // Get the task from the queue
            task = _pool._queuedTasks.popMRU().second;
        }

        task();
    }
}

template <typename KeyType>
LRUThreadPool<KeyType>::LRUThreadPool(size_t numThreads, size_t queueSize)
    : _queuedTasks(queueSize)
{
    for (size_t i = 0; i < numThreads; i++) {
        _workers.emplace_back(LRUThreadPoolWorker<KeyType>(*this));
    }
}

template <typename KeyType>
LRUThreadPool<KeyType>::LRUThreadPool(const LRUThreadPool& toCopy)
    : LRUThreadPool(toCopy._workers.size(), toCopy._queuedTasks.maximumCacheSize())
{}

template <typename KeyType>
LRUThreadPool<KeyType>::~LRUThreadPool() {
    // Request all threads to stop first so that they can finish in parallel. Destroying
    // the `std::jthread` objects afterwards joins them
    for (std::jthread& w : _workers) {
        w.request_stop();
    }
}

// Add new work item to the pool
template <typename KeyType>
void LRUThreadPool<KeyType>::enqueue(std::function<void()> f, KeyType key) {
    {
        const std::unique_lock lock(_queueMutex);

        // Add the task
        //_queuedTasks.put(key, f);
        const std::vector<std::pair<KeyType, std::function<void()>>>& unfinishedTasks =
            _queuedTasks.putAndFetchPopped(key, f);
        for (const std::pair<KeyType, std::function<void()>>& unfinishedTask :
             unfinishedTasks)
        {
            _unqueuedTasks.push_back(unfinishedTask.first);
        }
    }

    // Wake up one thread
    _condition.notify_one();
}

template <typename KeyType>
bool LRUThreadPool<KeyType>::touch(KeyType key) {
    const std::unique_lock lock(_queueMutex);
    return _queuedTasks.touch(key);
}

template <typename KeyType>
std::vector<KeyType> LRUThreadPool<KeyType>::getUnqueuedTasksKeys() {
    std::vector<KeyType> toReturn = _unqueuedTasks;
    {
        const std::unique_lock lock(_queueMutex);
        _unqueuedTasks.clear();
    }
    return toReturn;
}

template <typename KeyType>
std::vector<KeyType> LRUThreadPool<KeyType>::getQueuedTasksKeys() {
    std::vector<KeyType> queuedTasks;
    {
        const std::unique_lock lock(_queueMutex);
        while (!_queuedTasks.isEmpty()) {
            queuedTasks.push_back(_queuedTasks.popMRU().first);
        }
    }
    return queuedTasks;
}

template <typename KeyType>
void LRUThreadPool<KeyType>::clearEnqueuedTasks() {
    const std::unique_lock lock(_queueMutex);
    _queuedTasks.clear();
}

} // namespace openspace
