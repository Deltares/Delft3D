set(library_name morphology_data)

create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src)

# Set dependencies

target_link_libraries(${library_name} PRIVATE deltares_common)

set_target_properties (${library_name} PROPERTIES FOLDER utils_gpl/morphology)
