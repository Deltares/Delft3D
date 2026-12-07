project(windows_postbuild)

if(WIN32)
   if (NOT TARGET microsoftredist)
      add_subdirectory(${checkout_src_root}/${microsoftredist_module} microsoftredist)
   endif()
endif(WIN32)