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

#include <modules/globebrowsing/src/threedtiles/dracodecoder.h>

#include <openspace/misc/exception.h>
#include <draco/compression/decode.h>
#include <format>
#include <memory>

namespace {
} // namespace

namespace openspace::threedtiles {

DracoGeometry decodeDraco(std::span<const uint8_t> data) {
    draco::DecoderBuffer buffer;
    buffer.Init(reinterpret_cast<const char*>(data.data()), data.size());

    draco::StatusOr<draco::EncodedGeometryType> type =
        draco::Decoder::GetEncodedGeometryType(&buffer);
    if (!type.ok()) {
        throw RuntimeError(
            std::format("Invalid Draco data: {}", type.status().error_msg()),
            "ThreedTiles"
        );
    }

    draco::Decoder decoder;
    std::unique_ptr<draco::PointCloud> pointCloud;
    DracoGeometry result;
    if (type.value() == draco::TRIANGULAR_MESH) {
        draco::StatusOr<std::unique_ptr<draco::Mesh>> mesh =
            decoder.DecodeMeshFromBuffer(&buffer);
        if (!mesh.ok()) {
            throw RuntimeError(
                std::format("Failed to decode Draco mesh: {}", mesh.status().error_msg()),
                "ThreedTiles"
            );
        }
        std::unique_ptr<draco::Mesh> m = std::move(mesh).value();
        result.indices.reserve(static_cast<size_t>(m->num_faces()) * 3);
        for (draco::FaceIndex f(0); f < m->num_faces(); f++) {
            const draco::Mesh::Face& face = m->face(f);
            result.indices.push_back(face[0].value());
            result.indices.push_back(face[1].value());
            result.indices.push_back(face[2].value());
        }
        pointCloud = std::move(m);
    }
    else if (type.value() == draco::POINT_CLOUD) {
        draco::StatusOr<std::unique_ptr<draco::PointCloud>> pc =
            decoder.DecodePointCloudFromBuffer(&buffer);
        if (!pc.ok()) {
            throw RuntimeError(
                std::format(
                    "Failed to decode Draco point cloud: {}", pc.status().error_msg()
                ),
                "ThreedTiles"
            );
        }
        pointCloud = std::move(pc).value();
    }
    else {
        throw RuntimeError("Unsupported Draco geometry type", "ThreedTiles");
    }

    result.numberOfPoints = pointCloud->num_points();
    for (int i = 0; i < pointCloud->num_attributes(); i++) {
        const draco::PointAttribute* attribute = pointCloud->attribute(i);
        const int nComponents = attribute->num_components();
        DracoGeometry::Attribute decoded;
        decoded.numberOfComponents = nComponents;
        decoded.values.resize(result.numberOfPoints * nComponents);
        for (draco::PointIndex p(0); p < pointCloud->num_points(); p++) {
            const bool success = attribute->ConvertValue<float>(
                attribute->mapped_index(p),
                static_cast<int8_t>(nComponents),
                &decoded.values[static_cast<size_t>(p.value()) * nComponents]
            );
            if (!success) {
                throw RuntimeError("Failed to convert a Draco attribute", "ThreedTiles");
            }
        }
        result.attributes[static_cast<int>(attribute->unique_id())] = std::move(decoded);
    }
    return result;
}

} // namespace openspace::threedtiles
