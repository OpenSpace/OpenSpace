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
#include <nlohmann/json.hpp>
#include <picosha2.h>
#include <zip/zip.h>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <filesystem>
#include <fstream>
#include <istream>
#include <mutex>
#include <string_view>
#include <system_error>
#include <unordered_map>
#include <utility>

namespace {
    constexpr std::string_view _loggerCat = "HttpSynchronization";

    constexpr int ApplicationVersion = 2;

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

    // Returns whether the file at the provided `path` has the provided `size` and the
    // SHA-256 `hash` (as lowercase hex characters)
    bool hasContent(const std::filesystem::path& path, size_t size, std::string_view hash)
    {
        std::error_code ec;
        const uintmax_t fileSize = std::filesystem::file_size(path, ec);
        if (ec || fileSize != size) {
            return false;
        }

        // The files can be several gigabytes large, so they are hashed in chunks
        constexpr size_t BufferSize = 1024 * 1024;
        std::vector<char> buffer = std::vector<char>(BufferSize);
        std::ifstream file = std::ifstream(path, std::ifstream::binary);
        picosha2::hash256_one_by_one hasher;
        while (file) {
            file.read(buffer.data(), static_cast<std::streamsize>(buffer.size()));
            hasher.process(buffer.begin(), buffer.begin() + file.gcount());
        }
        hasher.finish();
        return picosha2::get_hash_hex_string(hasher) == hash;
    }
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
    return _synchronizationRoot / "http" / _identifier / std::format("{}", _version);
}

void HttpSynchronization::start() {
    if (isSyncing()) {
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

    _syncThread = std::jthread(
        [this](std::stop_token stopToken, const std::string& q) {
            for (const std::string& url : _syncRepositories) {
                const SynchronizationState syncState = trySyncFromUrl(url + q, stopToken);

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

            if (!isResolved() && !stopToken.stop_requested()) {
                _state = State::Rejected;
            }
        },
        query
    );
}

void HttpSynchronization::cancel() {
    _syncThread.request_stop();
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
        // File is only partially synchronized: store file URLS that are already synced.
        // The file is the complete list of synced files, so we replace the current list
        // rather than appending to it. Otherwise a retry would add duplicate entries
        _existingSyncedFiles.clear();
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
HttpSynchronization::trySyncFromUrl(std::string url, std::stop_token stopToken) {
    HttpMemoryDownload fileListDownload = HttpMemoryDownload(std::move(url));
    fileListDownload.onProgress([stopToken](int64_t, std::optional<int64_t>) {
        return !stopToken.stop_requested();
    });
    fileListDownload.start();
    const bool success = fileListDownload.wait();

    const std::vector<char>& buffer = fileListDownload.downloadedData();
    if (!success) {
        // Errors are reported as a JSON object that contains a readable message, but
        // servers that do not support application version 2 respond with plain text
        const nlohmann::json error = nlohmann::json::parse(buffer, nullptr, false);
        const nlohmann::json::json_pointer message =
            nlohmann::json::json_pointer("/error/message");
        if (error.contains(message) && error.at(message).is_string()) {
            LERROR(std::format(
                "{}: {}", _identifier, error.at(message).get<std::string>()
            ));
        }
        else {
            LERROR(std::format(
                "{}: {}", _identifier, std::string(buffer.begin(), buffer.end())
            ));
        }
        return SynchronizationState::ListDownloadFail;
    }

    struct FileEntry {
        std::string url;
        size_t size = 0;
        std::string hash;
        std::optional<size_t> unpackedSize;
    };
    std::vector<FileEntry> files;
    try {
        const nlohmann::json response = nlohmann::json::parse(buffer);
        for (const nlohmann::json& file : response.at("files")) {
            FileEntry entry = {
                .url = file.at("url").get<std::string>(),
                .size = file.at("size").get<size_t>(),
                .hash = file.at("hash").get<std::string>()
            };
            if (file.contains("unpackedSize")) {
                entry.unpackedSize = file.at("unpackedSize").get<size_t>();
            }
            files.push_back(std::move(entry));
        }
    }
    catch (const nlohmann::json::exception& e) {
        LERROR(std::format(
            "{}: Invalid response from '{}': {}",
            _identifier, fileListDownload.url(), e.what()
        ));
        return SynchronizationState::ListDownloadFail;
    }

    struct FileDownload {
        // Yes, it should be possible to store a HttpFileDownload directly but C++ really
        // doesn't like that even though all of the move constructors, move assignments
        // and everything is automatically constructed
        std::unique_ptr<HttpFileDownload> download;
        size_t size = 0;
        std::string hash;
        // Whether the downloaded file matches the size and hash provided by the server
        // and could be moved into place (and unzipped, if requested)
        bool isComplete = false;
    };
    std::vector<FileDownload> downloads;

    std::unordered_map<std::string, int64_t> downloadedBytes;
    std::mutex mutex;

    std::atomic_bool startedAllDownloads = false;

    _nSynchronizedBytes = 0;
    _nTotalBytes = 0;
    size_t requiredBytes = 0;

    for (const FileEntry& file : files) {
        const std::string filename = std::filesystem::path(file.url).filename().string();
        const std::filesystem::path destination = directory() / (filename + ".tmp");

        if (downloadedBytes.find(file.url) != downloadedBytes.end()) {
            LWARNING(std::format("{}: Duplicate entry for {}", _identifier, file.url));
            continue;
        }

        // If the file is among the stored files in ossync we ignore that download
        auto it = std::ranges::find(_existingSyncedFiles, file.url);

        _nTotalBytes += file.size;

        if (it != _existingSyncedFiles.end()) {
            // File has already been synced in a previous run, so it counts towards the
            // progress as if it had been downloaded already
            downloadedBytes[file.url] = static_cast<int64_t>(file.size);
            _nSynchronizedBytes += file.size;
            continue;
        }

        requiredBytes += file.size;
        if (_shouldUnzipFiles) {
            // The archive is only removed after it has been unzipped, so both have to fit
            // onto the disk at the same time
            requiredBytes += file.unpackedSize.value_or(0);
        }

        auto download = std::make_unique<HttpFileDownload>(
            file.url,
            destination,
            HttpFileDownload::Overwrite::Yes
        );
        HttpFileDownload* dl = download.get();
        downloads.push_back({
            .download = std::move(download),
            .size = file.size,
            .hash = file.hash
        });

        downloadedBytes[file.url] = 0;

        dl->onProgress(
            [this, url = file.url, &downloadedBytes, &mutex, &startedAllDownloads,
             stopToken](int64_t nBytes, std::optional<int64_t> totalBytes)
        {
            if (!startedAllDownloads) {
                return !stopToken.stop_requested();
            }

            const std::scoped_lock lock(mutex);

            downloadedBytes[url] = nBytes;

            _nSynchronizedBytes = 0;
            for (const std::pair<const std::string, int64_t>& db : downloadedBytes) {
                _nSynchronizedBytes += db.second;
            }

            DownloadEventEngine::DownloadEvent event = {
                .type = DownloadEventEngine::DownloadEvent::Type::Progress,
                .id = url,
                .downloadedBytes = nBytes,
                .totalBytes = totalBytes
            };
            global::downloadEventEngine->publish(event);

            return !stopToken.stop_requested();
        });
    }
    // The server provides the sizes of all files
    _nTotalBytesKnown = true;

    // All entries of `downloadedBytes` exist at this point, so the progress callbacks can
    // safely access it from the download threads
    startedAllDownloads = true;

    std::filesystem::create_directories(directory());
    std::error_code ec;
    const std::filesystem::space_info space = std::filesystem::space(directory(), ec);
    if (!ec && space.available < requiredBytes) {
        LERROR(std::format(
            "{}: Not enough disk space. {} bytes are required but only {} are available",
            _identifier, requiredBytes, space.available
        ));
        return SynchronizationState::FileDownloadFail;
    }

    // A file only counts as downloaded if it matches the size and hash of the server
    auto verify = [this](FileDownload& d) {
        if (d.isComplete || !d.download->hasSucceeded()) {
            return d.isComplete;
        }
        d.isComplete = hasContent(d.download->destination(), d.size, d.hash);
        if (!d.isComplete) {
            LWARNING(std::format(
                "{}: File '{}' does not match the size or hash provided by the server",
                _identifier, d.download->url()
            ));
        }
        return d.isComplete;
    };

    // Starting all downloads at once would create one thread and one connection for every
    // file, so only a limited number of downloads are running at the same time
    constexpr size_t MaxConcurrentDownloads = 8;
    for (size_t i = 0; i < downloads.size(); i++) {
        HttpFileDownload& dl = *downloads[i].download;
        if (stopToken.stop_requested()) {
            // A download that was never started has to be cancelled, as waiting for it
            // below would never return otherwise
            dl.cancel();
            continue;
        }

        if (i >= MaxConcurrentDownloads) {
            // Wait for the oldest running download before starting the next one
            downloads[i - MaxConcurrentDownloads].download->wait();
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

        for (FileDownload& d : downloads) {
            d.download->wait();

            // If the user exits the program we don't want to start new downloads
            if (stopToken.stop_requested()) {
                break;
            }

            if (!verify(d)) {
                d.download->start();
                downloadSucceeded = false;
            }
        }
        if (downloadSucceeded || stopToken.stop_requested()) {
            break;
        }
        else {
            downloadTry++;
            std::this_thread::sleep_for(std::chrono::seconds(1));
        }
    }

    bool failed = false;
    for (FileDownload& fd : downloads) {
        HttpFileDownload* d = fd.download.get();
        d->wait();
        if (!verify(fd)) {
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
        std::filesystem::rename(tempName, originalName, ec);
        if (ec) {
            LERROR(std::format("Error renaming '{}' to '{}'", tempName, originalName));
            // The file is not usable under its temporary name, so it has to be downloaded
            // again the next time
            fd.isComplete = false;
            failed = true;
            continue;
        }

        if (_shouldUnzipFiles && originalName.extension() == ".zip") {
            std::string source = originalName.string();
            const std::string dest =
                _unzipFilesDestination.has_value() ?
                (originalName.parent_path() / *_unzipFilesDestination).string() :
                originalName.replace_extension().string();

            struct zip_t* z = zip_open(source.c_str(), 0, 'r');
            const bool is64 = zip_is64(z) == 1;
            zip_close(z);

            if (is64) {
                LERROR(std::format(
                    "Error while unzipping '{}': Zip64 archives are not supported", source
                ));
                fd.isComplete = false;
                failed = true;
                continue;
            }

            int ret = zip_extract(source.c_str(), dest.c_str(), nullptr, nullptr);
            if (ret != 0) {
                LERROR(std::format("Error '{}' while unzipping '{}'", ret, source));
                fd.isComplete = false;
                failed = true;
                continue;
            }

            std::filesystem::remove(source);
        }
    }

    for (const FileDownload& fd : downloads) {
        const HttpFileDownload* d = fd.download.get();
        if (failed) {
            // At least one download failed, (some downloads may have succeeded)
            if (fd.isComplete) {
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
                LERROR(std::format("Failed to download '{}'", d->url()));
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
