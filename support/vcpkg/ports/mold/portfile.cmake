# Overlay port, as mdlib ("mold") has no port in the vcpkg registry
vcpkg_from_github(
    OUT_SOURCE_PATH SOURCE_PATH
    REPO scanberg/mdlib
    REF f961d497117f16b59359d40e3c8d224e343f05a3
    SHA512 c1163c3a06697054aba9ad9732f944580a1dcee283ad31fa9cde6f187accf49736e95aa79d80deb6b4c152950ccab62e4742f6489f841ed35e4c9949038c1a1b
    HEAD_REF master
)

# MD_LINK_STDLIB_STATIC defaults to ON, which forces mdlib's MSVC_RUNTIME_LIBRARY to the
# static CRT and adds -static-libgcc/-static-libstdc++ on GCC, regardless of what the
# triplet asked for. Drive it from the triplet's CRT linkage instead.
if (VCPKG_CRT_LINKAGE STREQUAL "static")
    set(LINK_STDLIB_STATIC ON)
else ()
    set(LINK_STDLIB_STATIC OFF)
endif ()

# The same instruction set as for the rest of OpenSpace, see support/cmake/platforms. mdlib
# would otherwise use what the build machine has, which includes AVX-512
if (VCPKG_TARGET_ARCHITECTURE STREQUAL "x64")
    set(ENABLE_AVX2 ON)
else ()
    set(ENABLE_AVX2 OFF)
endif ()

# mdlib writes the shaders it embeds into its source directory when it is configured, which
# the debug and the release configuration share, so these cannot be configured in parallel.
vcpkg_cmake_configure(
    SOURCE_PATH "${SOURCE_PATH}"
    DISABLE_PARALLEL_CONFIGURE
    OPTIONS
        -DMD_UNITTEST=OFF
        -DMD_BENCHMARK=OFF
        # The GPU backend is for compute in Vulkan, which OpenSpace does not use. The
        # rendering in OpenGL is always part of the library
        -DMD_ENABLE_GPU=OFF
        -DMD_ENABLE_HDF5=OFF
        -DMD_ENABLE_AVX2=${ENABLE_AVX2}
        -DMD_ENABLE_AVX512=OFF
        -DMD_LINK_STDLIB_STATIC=${LINK_STDLIB_STATIC}
)

vcpkg_cmake_install()
vcpkg_copy_pdbs()
vcpkg_cmake_config_fixup(PACKAGE_NAME mdlib CONFIG_PATH lib/cmake/mdlib)

file(REMOVE_RECURSE
    "${CURRENT_PACKAGES_DIR}/debug/include"
    "${CURRENT_PACKAGES_DIR}/debug/share"
)

vcpkg_install_copyright(FILE_LIST "${SOURCE_PATH}/LICENSE")
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/usage"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
