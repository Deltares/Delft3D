set(library_name precice_adapter_common)
get_fortran_source_files(src source_files)
add_library(${library_name} ${source_files})

# Set dependencies
set(oss_dependencies    deltares_common)

target_link_libraries(${library_name} ${oss_dependencies})

# Create the folder structure in vfproj
source_group(TREE ${CMAKE_CURRENT_SOURCE_DIR} FILES ${source_files})
set_target_properties (${library_name} PROPERTIES FOLDER utils_lgpl/precice_adapter_common)

if(BUILD_TESTING)
    add_fortran_gtest(test_precice_capabilities_gtest
        SOURCES test/test_capabilities.f90
        LIBRARIES ${library_name}
        VISUAL_STUDIO_PATH utils_lgpl/precice_adapter_common/test
    )
endif()
