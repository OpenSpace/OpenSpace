# Overlay port, as mdlib ("mold") has no port in the vcpkg registry
vcpkg_from_github(
    OUT_SOURCE_PATH SOURCE_PATH
    REPO scanberg/mdlib
    REF 8d8b9e09641f5fb28e683ad438eb7eca1eb13636
    SHA512 688b8f023cfcf1857aa4ea254f0770d8f1c2da1430728cdb705ace005768f5fb5e14ff771b92b44f87dfee30b3fbfce77caff3765024f24f44421a39bc36512d
    HEAD_REF master
)

# The same instruction set as for the rest of OpenSpace, see support/cmake/platforms. mdlib
# would otherwise use what the build machine has, which includes AVX-512
if (VCPKG_TARGET_ARCHITECTURE STREQUAL "x64")
    set(ENABLE_AVX2 ON)
else ()
    set(ENABLE_AVX2 OFF)
endif ()

vcpkg_cmake_configure(
    SOURCE_PATH "${SOURCE_PATH}"
    OPTIONS
        -DMD_UNITTEST=OFF
        -DMD_BENCHMARK=OFF
        # The GPU backend is for compute in Vulkan, which OpenSpace does not use. The
        # rendering in OpenGL is always part of the library
        -DMD_ENABLE_GPU=OFF
        -DMD_ENABLE_HDF5=OFF
        -DMD_ENABLE_AVX2=${ENABLE_AVX2}
        -DMD_ENABLE_AVX512=OFF
)

vcpkg_cmake_install()
vcpkg_copy_pdbs()
vcpkg_cmake_config_fixup(PACKAGE_NAME mdlib CONFIG_PATH lib/cmake/mdlib)

file(REMOVE_RECURSE
    "${CURRENT_PACKAGES_DIR}/debug/include"
    "${CURRENT_PACKAGES_DIR}/debug/share"
)

vcpkg_install_copyright(
    FILE_LIST
        "${SOURCE_PATH}/LICENSE"
        "${SOURCE_PATH}/THIRD_PARTY_NOTICES.md"
)
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/usage"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
