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

#include <modules/sync/syncs/httpsynchronization.h>

#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/stringhelper.h>
#include <openspace/util/downloadeventengine.h>
#include <openspace/util/httprequest.h>
#include <zip/zip.h>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <fstream>
#include <istream>
#include <mutex>
#include <sstream>
#include <string_view>
#include <system_error>
#include <unordered_map>
#include <utility>

namespace {
    constexpr std::string_view _loggerCat = "HttpSynchronization";

    constexpr int ApplicationVersion = 1;

    constexpr std::string_view OssyncVersionNumber = "1.0";
    constexpr std::string_view SynchronizationToken = "Synchronized";

    struct [[codegen::Dictionary(HttpSynchronization)]] Parameters {
        // The unique identifier for this resource that is used to request a set of files
        // from the synchronization servers.
        std::string identifier [[codegen::identifier()]];

        // The version of this resource that should be requested.
        int version [[codegen::greaterequal(0)]];

        // Determines whether .zip files that are downloaded should automatically be
        // unzipped. If this value is not specified, no unzipping is performed.
        std::optional<bool> unzipFiles;

        // The destination for the unzipping. If this value is specified, all zip files
        // contained in the synchronization will be unzipped into the same specified
        // folder. If this value is specified, but 'unzipFiles' is false, no extraction
        // will be performed.
        std::optional<std::string> unzipFilesDestination;
    };
} // namespace
#include "httpsynchronization_codegen.cpp"

namespace openspace {

Documentation HttpSynchronization::Documentation() {
    return codegen::doc<Parameters>("sync_synchronization_http");
}

HttpSynchronization::HttpSynchronization(const Dictionary& dict,
                                         std::filesystem::path synchronizationRoot,
                                      std::vector<std::string> synchronizationRepositories
)
    : ResourceSynchronization(std::move(synchronizationRoot))
    , _syncRepositories(std::move(synchronizationRepositories))
{
    const Parameters p = codegen::bake<Parameters>(dict);

    _identifier = p.identifier;
    _version = p.version;
    _shouldUnzipFiles = p.unzipFiles.value_or(_shouldUnzipFiles);
    if (p.unzipFilesDestination.has_value()) {
        _unzipFilesDestination = *p.unzipFilesDestination;
    }
}

HttpSynchronization::~HttpSynchronization() {
    if (_syncThread.joinable()) {
        cancel();
        _syncThread.join();
    }
}

std::filesystem::path HttpSynchronization::directory() const {
    return _synchronizationRoot / "http" / _identifier / std::to_string(_version);
}

void HttpSynchronization::start() {
    if (isSyncing() || isRejected()) {
        return;
    }

    _state = State::Syncing;

    const bool isSynced = isEachFileDownloaded();
    if (isSynced) {
        _state = State::Resolved;
        return;
    }


    const std::string query = std::format(
        "?identifier={}&file_version={}&application_version={}",
        _identifier, _version, ApplicationVersion
    );

    _syncThread = std::thread(
        [this](const std::string& q) {
            for (const std::string& url : _syncRepositories) {
                const SynchronizationState syncState = trySyncFromUrl(url + q);

                // Could not get this sync repository list of files
                if (syncState == SynchronizationState::ListDownloadFail) {
                    continue;
                }

                if (syncState == SynchronizationState::Success) {
                    _state = State::Resolved;
                    createSyncFile(true);
                }
                else if (syncState == SynchronizationState::FileDownloadFail) {
                    // If it was not successful we should add any files that were
                    // potentially downloaded to avoid downloading from other repositories
                    _existingSyncedFiles.insert(
                        _existingSyncedFiles.end(),
                        _newSyncedFiles.begin(),
                        _newSyncedFiles.end()
                    );
                    _newSyncedFiles.clear();
                    createSyncFile(false);
                }
                break;
            }

            if (!isResolved() && !_shouldCancel) {
                _state = State::Rejected;
            }
        },
        query
    );
}

void HttpSynchronization::cancel() {
    _shouldCancel = true;
    _state = State::Unsynced;
}

std::string HttpSynchronization::generateUid() {
    return std::format("{}/{}", _identifier, _version);
}

void HttpSynchronization::createSyncFile(bool isFullySynchronized) const {
    std::filesystem::path dir = directory();
    std::filesystem::create_directories(dir);

    dir.replace_extension("ossync");
    std::ofstream syncFile = std::ofstream(dir, std::ofstream::out);

    syncFile << std::format(
        "{}\n{}\n",
        OssyncVersionNumber,
        (isFullySynchronized ? SynchronizationToken : "Partial Synchronized")
    );

    if (isFullySynchronized) {
        // All files successfully downloaded, no need to write anything else to file
        return;
    }

    // Store all files that successfully downloaded
    for (const std::string& fileURL : _existingSyncedFiles) {
        syncFile << fileURL << '\n';
    }
}

bool HttpSynchronization::isEachFileDownloaded() {
    std::filesystem::path path = directory();
    path.replace_extension("ossync");
    // Check if file exists at all
    if (!std::filesystem::is_regular_file(path)) {
        return false;
    }

    // Read contents of file
    std::ifstream file = std::ifstream(path);
    std::string line;

    file >> line;
    // Ossync files that does not have a version number are already resolved
    if (line == SynchronizationToken) {
        return true;
    }

    std::string ossyncVersion = line;

    // Format of 1.0 ossync:
    // Version number: E.g., 1.0
    // Synchronization status: Synchronized or Partial Synchronized
    // Optionally list of already synched files

    if (ossyncVersion == OssyncVersionNumber) {
        openspace::getline(file >> std::ws, line);
        if (line == SynchronizationToken) {
            return true;
        }
        // File is only partially synchronized: store file URLS that are already synced
        while (file >> line) {
            if (line.empty() || line[0] == '#') {
                // Skip all empty lines and commented out lines
                continue;
            }
            _existingSyncedFiles.push_back(line);
        }
    }
    else {
        LERROR(std::format(
            "{}: Unknown ossync version number read."
            "Got {} while {} and below are valid.",
            _identifier, ossyncVersion, OssyncVersionNumber
        ));
        _state = State::Rejected;
    }
    return false;
}

HttpSynchronization::SynchronizationState
HttpSynchronization::trySyncFromUrl(std::string url) {
    HttpMemoryDownload fileListDownload = HttpMemoryDownload(std::move(url));
    fileListDownload.onProgress([&c = _shouldCancel](int64_t, std::optional<int64_t>) {
        return !c;
    });
    fileListDownload.start();
    const bool success = fileListDownload.wait();

    const std::vector<char>& buffer = fileListDownload.downloadedData();
    if (!success) {
        LERRORC("HttpSynchronization", std::string(buffer.begin(), buffer.end()));
        return SynchronizationState::ListDownloadFail;
    }

    _nSynchronizedBytes = 0;
    _nTotalBytes = 0;
    _nTotalBytesKnown = false;

    std::istringstream fileList(std::string(buffer.begin(), buffer.end()));

    struct SizeData {
        int64_t downloadedBytes = 0;
        std::optional<int64_t> totalBytes;
    };

    std::unordered_map<std::string, SizeData> sizeData;
    std::mutex mutex;

    std::atomic_bool startedAllDownloads = false;

    // Yes, it should be possible to store this in a std::vector<HttpFileDownload> but C++
    // really doesn't like that even though all of the move constructors, move assignments
    // and everything is automatically constructed
    std::vector<std::unique_ptr<HttpFileDownload>> downloads;

    std::string line;
    while (fileList >> line) {
        if (line.empty() || line[0] == '#') {
            // Skip all empty lines and commented out lines
            continue;
        }

        const std::string filename = std::filesystem::path(line).filename().string();
        const std::filesystem::path destination = directory() / (filename + ".tmp");

        if (sizeData.find(line) != sizeData.end()) {
            LWARNING(std::format("{}: Duplicate entry for {}", _identifier, line));
            continue;
        }

        // If the file is among the stored files in ossync we ignore that download
        auto it = std::find(
            _existingSyncedFiles.begin(),
            _existingSyncedFiles.end(),
            line
        );

        if (it != _existingSyncedFiles.end()) {
            // File has already been synced
            continue;
        }

        auto download = std::make_unique<HttpFileDownload>(
            line,
            destination,
            HttpFileDownload::Overwrite::Yes
        );
        HttpFileDownload* dl = download.get();
        downloads.push_back(std::move(download));

        sizeData[line] = SizeData();

        dl->onProgress(
            [this, line, &sizeData, &mutex, &startedAllDownloads](int64_t downloadedBytes,
                                                        std::optional<int64_t> totalBytes)
        {
            if (!totalBytes.has_value() || !startedAllDownloads) {
                return !_shouldCancel;
            }

            const std::unique_lock lock(mutex);

            sizeData[line] = {
                .downloadedBytes = downloadedBytes,
                .totalBytes = totalBytes
            };

            _nTotalBytesKnown = true;
            _nTotalBytes = 0;
            _nSynchronizedBytes = 0;
            for (const std::pair<const std::string, SizeData>& sd : sizeData) {
                _nTotalBytesKnown = _nTotalBytesKnown && sd.second.totalBytes.has_value();
                _nTotalBytes += sd.second.totalBytes.value_or(0);
                _nSynchronizedBytes += sd.second.downloadedBytes;
            }

            DownloadEventEngine::DownloadEvent event = {
                .type = DownloadEventEngine::DownloadEvent::Type::Progress,
                .id = line,
                .downloadedBytes = downloadedBytes,
                .totalBytes = totalBytes
            };
            global::downloadEventEngine->publish(event);

            return !_shouldCancel;
        });
    }
    // All entries of `sizeData` exist at this point, so the progress callbacks can safely
    // access it from the download threads
    startedAllDownloads = true;

    // Starting all downloads at once would create one thread and one connection for every
    // file, so only a limited number of downloads are running at the same time
    constexpr size_t MaxConcurrentDownloads = 8;
    for (size_t i = 0; i < downloads.size(); i++) {
        HttpFileDownload& dl = *downloads[i];
        if (_shouldCancel) {
            // A download that was never started has to be cancelled, as waiting for it
            // below would never return otherwise
            dl.cancel();
            continue;
        }

        if (i >= MaxConcurrentDownloads) {
            // Wait for the oldest running download before starting the next one
            downloads[i - MaxConcurrentDownloads]->wait();
        }

        DownloadEventEngine::DownloadEvent event = {
            .type = DownloadEventEngine::DownloadEvent::Type::Started,
            .id = dl.url(),
            .downloadedBytes = 0
        };
        global::downloadEventEngine->publish(event);
        LDEBUG(std::format("Started downloading '{}'", dl.url()));

        dl.start();
    }

    constexpr int MaxDownloadRetries = 5;
    int downloadTry = 0;
    // If a download has failed try to restart it
    while (downloadTry < MaxDownloadRetries) {
        bool downloadSucceeded = true;

        for (const std::unique_ptr<HttpFileDownload>& d : downloads) {
            d->wait();

            // If the user exits the program we don't want to start new downloads
            if (_shouldCancel) {
                break;
            }

            if (d->hasFailed()) {
                d->start();
                downloadSucceeded = false;
            }
        }
        if (downloadSucceeded || _shouldCancel) {
            break;
        }
        else {
            downloadTry++;
            std::this_thread::sleep_for(std::chrono::seconds(1));
        }
    }

    bool failed = false;
    // Downloads that succeeded but whose files could not be put in place. These must not
    // be stored as synchronized files so that they are retried the next time
    std::vector<const HttpFileDownload*> unprocessedDownloads;
    for (const std::unique_ptr<HttpFileDownload>& d : downloads) {
        d->wait();
        if (!d->hasSucceeded()) {
            LERROR(std::format("Error downloading file from URL '{}'", d->url()));
            failed = true;

            global::downloadEventEngine->publish(
                d->url(),
                DownloadEventEngine::DownloadEvent::Type::Failed
            );
            LERROR(std::format("Failed to download '{}'", d->url()));
            continue;
        }

        // If we are forcing the override, we download to a temporary file first, so when
        // we are done here, we need to rename the file to the original name

        std::filesystem::path tempName = d->destination();
        std::filesystem::path originalName = tempName;
        // Remove the .tmp extension
        originalName.replace_extension("");

        if (std::filesystem::is_regular_file(originalName)) {
            std::filesystem::remove(originalName);
        }
        std::error_code ec;
        std::filesystem::rename(tempName, originalName, ec);
        if (ec) {
            LERROR(std::format("Error renaming '{}' to '{}'", tempName, originalName));
            failed = true;
            unprocessedDownloads.push_back(d.get());
        }

        if (_shouldUnzipFiles && originalName.extension() == ".zip") {
            std::string source = originalName.string();
            const std::string dest =
                _unzipFilesDestination.has_value() ?
                (originalName.parent_path() / *_unzipFilesDestination).string() :
                originalName.replace_extension().string();

            // The zip library requires the destination folder to exist
            std::filesystem::create_directories(dest, ec);

            struct zip_t* z = zip_open(source.c_str(), 0, 'r');
            const bool is64 = zip_is64(z) == 1;
            zip_close(z);

            if (is64) {
                LERROR(std::format(
                    "Error while unzipping '{}': Zip64 archives are not supported", source
                ));
                failed = true;
                unprocessedDownloads.push_back(d.get());
                continue;
            }

            int ret = zip_extract(source.c_str(), dest.c_str(), nullptr, nullptr);
            if (ret != 0) {
                LERROR(std::format("Error '{}' while unzipping '{}'", ret, source));
                failed = true;
                unprocessedDownloads.push_back(d.get());
                continue;
            }

            std::filesystem::remove(source);
        }
    }

    for (const std::unique_ptr<HttpFileDownload>& d : downloads) {
        if (failed) {
            // At least one download failed, (some downloads may have succeeded)
            const bool isProcessed = std::find(
                unprocessedDownloads.begin(),
                unprocessedDownloads.end(),
                d.get()
            ) == unprocessedDownloads.end();
            if (d->hasSucceeded() && isProcessed) {
                _newSyncedFiles.push_back(d->url());
                global::downloadEventEngine->publish(
                    d->url(),
                    DownloadEventEngine::DownloadEvent::Type::Finished
                );
                LDEBUG(std::format("Finished downloading '{}'", d->url()));
            }
            else {
                global::downloadEventEngine->publish(
                    d->url(),
                    DownloadEventEngine::DownloadEvent::Type::Failed
                );
                LERROR(std::format("Failed to synchronize '{}'", d->url()));
            }
        }
        else {
            // All downloads are successful
            global::downloadEventEngine->publish(
                d->url(),
                DownloadEventEngine::DownloadEvent::Type::Finished
            );
            LDEBUG(std::format("Finished downloading '{}'", d->url()));
        }

    }

    return
        failed ? SynchronizationState::FileDownloadFail : SynchronizationState::Success;
}

} // namespace openspace
