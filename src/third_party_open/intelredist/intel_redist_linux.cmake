# MKL dlopens its CPU-specific kernels, so ldd does not find them. Install here
set (mkl_path "${MKL_ROOT}/lib/")
install (DIRECTORY ${mkl_path} DESTINATION lib
  FILES_MATCHING
  PATTERN "libmkl_core.so*"
  PATTERN "libmkl_avx*.so*"
  PATTERN "libmkl_def*.so*"
  PATTERN "libmkl_intel_lp64.so*"
  PATTERN "libmkl_intel_thread.so*"
  PATTERN "libmkl_sequential.so*"
  PATTERN "intel64" EXCLUDE
  PATTERN "cmake" EXCLUDE
  PATTERN "pkgconfig" EXCLUDE
)
