set(library_name precice_adapter_common)
get_fortran_source_files(src source_files)
add_library(${library_name} ${source_files})
add_library(precice_adapter_json_cpp OBJECT src/capabilities_json.cpp)
target_link_libraries(precice_adapter_json_cpp PRIVATE nlohmann_json::nlohmann_json)

# Set dependencies
set(oss_dependencies    deltares_common)

target_link_libraries(${library_name} ${oss_dependencies} precice_adapter_json_cpp)
if(UNIX)
    target_link_libraries(${library_name} stdc++)
endif()

# Create the folder structure in vfproj
source_group(TREE ${CMAKE_CURRENT_SOURCE_DIR} FILES ${source_files})
set_target_properties (${library_name} PROPERTIES FOLDER utils_lgpl/precice_adapter_common)
set_target_properties (precice_adapter_json_cpp PROPERTIES FOLDER utils_lgpl/precice_adapter_common)

configure_file(test/fm_capabilities.json fm_capabilities.json COPYONLY)
add_fortran_gtest(test_precice_capabilities_gtest
    SOURCES test/test_capabilities.f90
    LIBRARIES ${library_name}
    VISUAL_STUDIO_PATH utils_lgpl/precice_adapter_common/test
    PROPERTIES WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
)
