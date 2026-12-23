set(library_name trachytopes_io)
create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src)

# Add dependencies

target_link_libraries(${library_name} PRIVATE deltares_common deltares_common_mpi trachytopes_kernel)

set_target_properties (${library_name} PROPERTIES FOLDER utils_gpl/trachytopes)
