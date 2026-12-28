# Overlay port. mdlib ("mold") has no registry port, and upstream (scanberg/mdlib) ships no
# install rules, so find_package(mold CONFIG REQUIRED) cannot succeed against it as-is.
# add-install-rules.patch adds them, producing a mold::mdlib target and matching the
# find_package(<pkg> CONFIG REQUIRED) + namespaced-target pattern used by every other
# dependency of this project.
vcpkg_from_github(
    OUT_SOURCE_PATH SOURCE_PATH
    REPO scanberg/mdlib
    REF d7b8bdfa4f61b9f7f45bb10041cfb5dfaf403003
    SHA512 350413f86254f6d0936e2036655e025bdeb36049eb51021661fa4cedb1757ea80166248d68f2acbe08ec8d708683f5d568ddc85a293cc529d6692b0a0f59237b
    HEAD_REF master
    PATCHES
        add-install-rules.patch
)

# MD_LINK_STDLIB_STATIC defaults to ON, which forces mdlib's MSVC_RUNTIME_LIBRARY to the
# static CRT and adds -static-libgcc/-static-libstdc++ on GCC, regardless of what the
# triplet asked for. Drive it from the triplet's CRT linkage instead.
if (VCPKG_CRT_LINKAGE STREQUAL "static")
    set(LINK_STDLIB_STATIC ON)
else ()
    set(LINK_STDLIB_STATIC OFF)
endif ()

# mdlib picks the instruction set itself: NEON on arm64, and on x64 the AVX extensions that
# the build machine has. Of these only AVX-512 is turned off, as OpenSpace is distributed as
# a binary and many of the machines it runs on do not have it.
#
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
        -DMD_ENABLE_AVX512=OFF
        -DMD_LINK_STDLIB_STATIC=${LINK_STDLIB_STATIC}
)

vcpkg_cmake_install()
vcpkg_copy_pdbs()
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/moldConfig.cmake"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
vcpkg_cmake_config_fixup(CONFIG_PATH share/mold)

file(REMOVE_RECURSE
    "${CURRENT_PACKAGES_DIR}/debug/include"
    "${CURRENT_PACKAGES_DIR}/debug/share"
)

vcpkg_install_copyright(FILE_LIST "${SOURCE_PATH}/LICENSE")
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/usage"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
