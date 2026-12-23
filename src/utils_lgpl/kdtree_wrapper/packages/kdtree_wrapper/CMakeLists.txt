set(library_name kdtree_wrapper)
create_target(${library_name} ${CMAKE_CURRENT_SOURCE_DIR} src_dir src)

target_link_libraries(${library_name} PRIVATE deltares_common kdtree2)

set_target_properties (${library_name} PROPERTIES FOLDER utils_lgpl/kdtree_wrapper)
