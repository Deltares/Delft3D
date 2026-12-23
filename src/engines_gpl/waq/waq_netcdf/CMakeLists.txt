set(library_name waq_netcdf)

create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir .)

# Set dependencies

target_link_libraries(${library_name} PRIVATE waq_utils_f io_netcdf netCDF::netcdff)

# Set additional compilation properties
target_compile_options(${library_name} PRIVATE ${waq_default_flags})
set_target_properties(${library_name} PROPERTIES FOLDER engines_gpl/waq)