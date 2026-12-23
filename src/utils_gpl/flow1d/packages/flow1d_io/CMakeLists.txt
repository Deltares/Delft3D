set(library_name flow1d_io)

create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src)

# Specify dependencies

target_link_libraries(${library_name} PRIVATE deltares_common gridgeom ec_module flow1d_core io_netcdf io_netcdf_data)

set_target_properties (${library_name} PROPERTIES FOLDER utils_gpl/flow1d_library)

add_subdirectory(test)
