set(library_name io_netcdf_data)

create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src recursive)

# Set dependencies

# Create the folder structure in vfproj
set_target_properties (${library_name} PROPERTIES FOLDER utils_lgpl/io_netcdf)

# Set dependencies

target_link_libraries(${library_name} PRIVATE deltares_common)
