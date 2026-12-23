set(library_name morphology_kernel)

create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src)

# Set dependencies

target_link_libraries(${library_name} PRIVATE
    deltares_common
    deltares_common_c
    deltares_common_mpi
    morphology_data
    morphology_plugins_c
)

include_directories("${CMAKE_CURRENT_SOURCE_DIR}/../../include")

set_target_properties (${library_name} PROPERTIES FOLDER utils_gpl/morphology)

add_subdirectory(test)