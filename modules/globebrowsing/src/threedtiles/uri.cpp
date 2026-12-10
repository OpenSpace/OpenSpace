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

#include <modules/globebrowsing/src/threedtiles/uri.h>

#include <openspace/misc/base64.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/stringhelper.h>
#include <algorithm>
#include <cctype>
#include <format>

namespace {
    bool startsWithCaseInsensitive(std::string_view str, std::string_view prefix) {
        if (str.size() < prefix.size()) {
            return false;
        }
        for (size_t i = 0; i < prefix.size(); i++) {
            const int a = std::tolower(static_cast<unsigned char>(str[i]));
            const int b = std::tolower(static_cast<unsigned char>(prefix[i]));
            if (a != b) {
                return false;
            }
        }
        return true;
    }

    // Returns whether the reference starts with a URI scheme, such as `https:`
    bool hasScheme(std::string_view uri) {
        const size_t colon = uri.find(':');
        if (colon == std::string_view::npos || colon < 2) {
            // A single letter before the colon is a Windows drive letter
            return false;
        }
        for (size_t i = 0; i < colon; i++) {
            const char c = uri[i];
            const bool isValid = std::isalnum(static_cast<unsigned char>(c)) ||
                c == '+' || c == '-' || c == '.';
            if (!isValid) {
                return false;
            }
        }
        return true;
    }

    bool isAbsolutePath(std::string_view path) {
        if (!path.empty() && (path[0] == '/' || path[0] == '\\')) {
            return true;
        }
        return path.size() >= 2 && std::isalpha(static_cast<unsigned char>(path[0])) &&
            path[1] == ':';
    }

    // Removes the query string and fragment from the \p uri
    std::string_view stripQueryAndFragment(std::string_view uri) {
        const size_t end = uri.find_first_of("?#");
        return end == std::string_view::npos ? uri : uri.substr(0, end);
    }

    std::string percentDecode(std::string_view str) {
        std::string result;
        result.reserve(str.size());
        for (size_t i = 0; i < str.size(); i++) {
            if (str[i] == '%' && i + 2 < str.size() &&
                std::isxdigit(static_cast<unsigned char>(str[i + 1])) &&
                std::isxdigit(static_cast<unsigned char>(str[i + 2])))
            {
                const std::string hex = std::string(str.substr(i + 1, 2));
                result.push_back(static_cast<char>(std::stoi(hex, nullptr, 16)));
                i += 2;
            }
            else {
                result.push_back(str[i]);
            }
        }
        return result;
    }

    // Collapses `.` and `..` segments in a `/`-separated path. A leading `/` and a
    // leading Windows drive letter are preserved
    std::string normalizePath(std::string_view path) {
        const bool hasLeadingSlash = !path.empty() && path[0] == '/';
        std::vector<std::string_view> segments;
        size_t start = 0;
        while (start <= path.size()) {
            size_t end = path.find('/', start);
            if (end == std::string_view::npos) {
                end = path.size();
            }
            const std::string_view segment = path.substr(start, end - start);
            if (segment == "..") {
                const bool canPop = !segments.empty() && segments.back() != ".." &&
                    !(segments.size() == 1 && segments.back().ends_with(':'));
                if (canPop) {
                    segments.pop_back();
                }
                else if (!hasLeadingSlash) {
                    segments.push_back(segment);
                }
            }
            else if (!segment.empty() && segment != ".") {
                segments.push_back(segment);
            }
            start = end + 1;
        }

        std::string result = hasLeadingSlash ? "/" : "";
        for (size_t i = 0; i < segments.size(); i++) {
            if (i > 0) {
                result += '/';
            }
            result += segments[i];
        }
        if (path.ends_with('/') && !result.ends_with('/')) {
            result += '/';
        }
        return result;
    }

    struct QueryParameter {
        std::string key;
        std::string value;
        bool hasValue = false;
    };

    std::vector<QueryParameter> parseQuery(std::string_view query) {
        std::vector<QueryParameter> result;
        size_t start = 0;
        while (start < query.size()) {
            size_t end = query.find('&', start);
            if (end == std::string_view::npos) {
                end = query.size();
            }
            const std::string_view pair = query.substr(start, end - start);
            if (!pair.empty()) {
                const size_t eq = pair.find('=');
                if (eq == std::string_view::npos) {
                    result.emplace_back(std::string(pair), "", false);
                }
                else {
                    result.emplace_back(
                        std::string(pair.substr(0, eq)),
                        std::string(pair.substr(eq + 1)),
                        true
                    );
                }
            }
            start = end + 1;
        }
        return result;
    }

    struct SplitUrl {
        std::string_view origin; // scheme + authority, e.g. "https://example.com"
        std::string_view path;
        std::string_view query; // without the '?'
    };

    SplitUrl splitUrl(std::string_view url) {
        SplitUrl result;
        const size_t schemeEnd = url.find("://");
        const size_t authorityStart =
            schemeEnd == std::string_view::npos ? 0 : schemeEnd + 3;
        const size_t pathStart = url.find_first_of("/?#", authorityStart);
        if (pathStart == std::string_view::npos) {
            result.origin = url;
            return result;
        }
        result.origin = url.substr(0, pathStart);
        const std::string_view rest = url.substr(pathStart);
        const size_t fragment = rest.find('#');
        const std::string_view noFragment =
            fragment == std::string_view::npos ? rest : rest.substr(0, fragment);
        const size_t queryStart = noFragment.find('?');
        if (queryStart == std::string_view::npos) {
            result.path = noFragment;
        }
        else {
            result.path = noFragment.substr(0, queryStart);
            result.query = noFragment.substr(queryStart + 1);
        }
        return result;
    }

    std::string resolveRemote(std::string_view base, std::string_view reference) {
        const SplitUrl b = splitUrl(base);

        std::string resolved;
        if (reference.starts_with("//")) {
            const size_t schemeEnd = base.find("://");
            resolved = std::format("{}:{}", base.substr(0, schemeEnd), reference);
        }
        else if (hasScheme(reference)) {
            resolved = std::string(reference);
        }
        else if (reference.starts_with('/')) {
            resolved = std::format("{}{}", b.origin, reference);
        }
        else if (reference.starts_with('?')) {
            resolved = std::format("{}{}{}", b.origin, b.path, reference);
        }
        else {
            const size_t lastSlash = b.path.rfind('/');
            const std::string_view directory =
                lastSlash == std::string_view::npos ?
                "/" :
                b.path.substr(0, lastSlash + 1);
            const size_t refQuery = reference.find_first_of("?#");
            const std::string_view refPath = reference.substr(0, refQuery);
            const std::string_view refRest =
                refQuery == std::string_view::npos ? "" : reference.substr(refQuery);
            const std::string path =
                normalizePath(std::format("{}{}", directory, refPath));
            resolved = std::format("{}{}{}", b.origin, path, refRest);
        }

        // Forward query parameters from the base that the reference does not specify
        if (b.query.empty()) {
            return resolved;
        }
        const SplitUrl r = splitUrl(resolved);
        const std::vector<QueryParameter> refParams = parseQuery(r.query);
        std::string extra;
        for (const QueryParameter& param : parseQuery(b.query)) {
            const bool isPresent = std::any_of(
                refParams.begin(),
                refParams.end(),
                [&param](const QueryParameter& p) { return p.key == param.key; }
            );
            if (isPresent) {
                continue;
            }
            if (!extra.empty()) {
                extra += '&';
            }
            extra += param.hasValue ?
                std::format("{}={}", param.key, param.value) :
                param.key;
        }
        if (extra.empty()) {
            return resolved;
        }
        return std::format(
            "{}{}?{}{}{}",
            r.origin,
            r.path,
            r.query,
            r.query.empty() ? "" : "&",
            extra
        );
    }
} // namespace

namespace openspace::threedtiles {

bool isRemoteUri(std::string_view uri) {
    return startsWithCaseInsensitive(uri, "http://") ||
        startsWithCaseInsensitive(uri, "https://");
}

bool isDataUri(std::string_view uri) {
    return startsWithCaseInsensitive(uri, "data:");
}

std::string resolveUri(std::string_view base, std::string_view reference) {
    if (reference.empty()) {
        return std::string(base);
    }
    if (isDataUri(reference)) {
        return std::string(reference);
    }
    if (isRemoteUri(base)) {
        return resolveRemote(base, reference);
    }
    if (hasScheme(reference)) {
        if (startsWithCaseInsensitive(reference, "file://")) {
            return percentDecode(stripQueryAndFragment(reference.substr(7)));
        }
        return std::string(reference);
    }

    std::string referencePath = percentDecode(stripQueryAndFragment(reference));
    std::replace(referencePath.begin(), referencePath.end(), '\\', '/');
    if (isAbsolutePath(referencePath)) {
        return normalizePath(referencePath);
    }

    std::string basePath = std::string(base);
    std::replace(basePath.begin(), basePath.end(), '\\', '/');
    const size_t lastSlash = basePath.rfind('/');
    const std::string directory =
        lastSlash == std::string::npos ? "" : basePath.substr(0, lastSlash + 1);
    return normalizePath(std::format("{}{}", directory, referencePath));
}

std::vector<uint8_t> decodeDataUri(std::string_view uri) {
    if (!isDataUri(uri)) {
        throw RuntimeError(std::format("'{}' is not a data URI", uri), "ThreedTiles");
    }
    const size_t comma = uri.find(',');
    if (comma == std::string_view::npos) {
        throw RuntimeError("Malformed data URI without payload", "ThreedTiles");
    }
    const std::string_view header = uri.substr(0, comma);
    if (!header.ends_with(";base64")) {
        throw RuntimeError("Only base64-encoded data URIs are supported", "ThreedTiles");
    }
    return decodeBase64(uri.substr(comma + 1));
}

std::string dataUriMediaType(std::string_view uri) {
    if (!isDataUri(uri)) {
        return "";
    }
    const size_t end = uri.find_first_of(";,", 5);
    if (end == std::string_view::npos) {
        return "";
    }
    return std::string(uri.substr(5, end - 5));
}

std::string uriExtension(std::string_view uri) {
    const std::string_view path = stripQueryAndFragment(uri);
    const size_t lastSlash = path.find_last_of("/\\");
    const size_t dot = path.rfind('.');
    if (dot == std::string_view::npos ||
        (lastSlash != std::string_view::npos && dot < lastSlash))
    {
        return "";
    }
    return toLowerCase(std::string(path.substr(dot + 1)));
}

} // namespace openspace::threedtiles
