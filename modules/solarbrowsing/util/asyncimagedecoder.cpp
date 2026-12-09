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

#include <modules/solarbrowsing/util/asyncimagedecoder.h>

#include <modules/solarbrowsing/util/j2kcodec.h>
#include <utility>

namespace openspace {

AsyncImageDecoder::AsyncImageDecoder(size_t numThreads, bool verbose)
    : _isVerbose(verbose)
{
    _workers.reserve(numThreads);
    for (size_t i = 0; i < numThreads; i++) {
        _workers.emplace_back([this](std::stop_token stopToken) {
            workerThread(std::move(stopToken));
        });
    }
}

AsyncImageDecoder::~AsyncImageDecoder() {
    // Request all threads to stop first so that they can finish in parallel. Destroying
    // the `std::jthread` objects afterwards joins them
    for (std::jthread& worker : _workers) {
        worker.request_stop();
    }
}

void AsyncImageDecoder::requestDecode(DecodeRequest request) {
    {
        std::scoped_lock lock(_queueMutex);
        const std::string key = std::format(
            "{}_ds_{}", request.metadata.filePath, request.downsamplingLevel
        );
        if (_activeRequests.contains(key)) {
            // Request is already being processed
            return;
        }

        _activeRequests[key] = true;
        _requestQueue.push(std::move(request));
    }

    _queueCV.notify_one();
}

void AsyncImageDecoder::workerThread(std::stop_token stopToken) {
    while (!stopToken.stop_requested()) {
        DecodeRequest request;
        {
            // Acquire lock
            std::unique_lock lock(_queueMutex);

            // Wait for work or stop signal
            _queueCV.wait(lock, stopToken, [this]() { return !_requestQueue.empty(); });

            // Exit working if the async decoder is stopped
            if (stopToken.stop_requested()) {
                break;
            }

            if (_requestQueue.empty()) {
                continue;
            }

            request = _requestQueue.front();
            _requestQueue.pop();
        }

        // Decode request
        decodeRequest(request);
    }
}

void AsyncImageDecoder::decodeRequest(const DecodeRequest& request) {
    const unsigned int imageSize = static_cast<unsigned int>(
        request.metadata.fullResolution /
        std::pow(2, request.downsamplingLevel)
    );
    DecodedImageData decodedData = {
        .buffer = std::vector<uint8_t>(imageSize * imageSize * sizeof(ImagePrecision)),
        .metadata = request.metadata,
        .imageSize = imageSize
    };

    J2kCodec j2c(_isVerbose);
    j2c.decodeIntoBuffer(
        request.metadata.filePath,
        decodedData.buffer.data(),
        request.downsamplingLevel
    );

    // Invoke callback and pass the image data back to caller thread
    request.callback(std::move(decodedData));

    // Once the callback is finished we're done with the request and can remove it
    {
        std::scoped_lock lock(_queueMutex);
        const std::string key = std::format(
            "{}_ds_{}", request.metadata.filePath, request.downsamplingLevel
        );
        _activeRequests.erase(key);
    }
}

void AsyncImageDecoder::setVerboseFlag(bool verbose) {
    _isVerbose = verbose;
}

} // namespace openspace
