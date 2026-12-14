import os
import textwrap

from conan import ConanFile
from conan.tools.cmake import CMake, CMakeDeps, CMakeToolchain, cmake_layout
from conan.tools.files import apply_conandata_patches, export_conandata_patches, get, copy, rm, rmdir, save

required_conan_version = ">=2.4"


class NetcdfConan(ConanFile):
    name = "netcdf"
    description = (
        "The Unidata network Common Data Form (netCDF) is an interface for "
        "scientific data access and a freely-distributed software library "
        "that provides an implementation of the interface."
    )
    topics = "unidata", "unidata-netcdf", "networking"
    license = "BSD-3-Clause"
    homepage = "https://github.com/Unidata/netcdf-c"
    url = "https://github.com/conan-io/conan-center-index"
    package_type = "library"
    languages = "C"
    implements = ["auto_shared_fpic"]
    settings = "os", "arch", "compiler", "build_type"
    options = {
        "shared": [True, False],
        "fPIC": [True, False],
        "netcdf4": [True, False],
        "with_hdf5": [True, False],
        "cdf5": [True, False],
        "dap": [True, False],
        "byterange": [True, False],
        "parallel4": [True, False],
        "build_utilities": [True, False],
    }
    default_options = {
        "shared": False,
        "fPIC": True,
        "netcdf4": True,
        "with_hdf5": True,
        "cdf5": True,
        "dap": True,
        "byterange": False,
        "parallel4": False,
        "build_utilities": False,
    }

    @property
    def _with_hdf5(self):
        return self.options.with_hdf5 or self.options.netcdf4

    def export_sources(self):
        export_conandata_patches(self)

    def layout(self):
        cmake_layout(self, src_folder="src")

    def requirements(self):
        if self._with_hdf5:
            self.requires("hdf5/1.14.2")
            self.requires("zlib/[>=1.2.11 <2]")

        if self.options.dap or self.options.byterange:
            self.requires("libcurl/[>=7.78.0 <9]")

    def source(self):
        get(self, **self.conan_data["sources"][self.version], strip_root=True)
        apply_conandata_patches(self)

    def generate(self):
        tc = CMakeToolchain(self)
        tc.variables["BUILD_TESTING"] = False
        tc.variables["BUILD_UTILITIES"] = self.options.build_utilities
        tc.variables["ENABLE_TESTS"] = False
        tc.variables["ENABLE_FILTER_TESTING"] = False

        tc.variables["ENABLE_NETCDF_4"] = self.options.netcdf4
        tc.variables["ENABLE_CDF5"] = self.options.cdf5
        tc.variables["ENABLE_DAP"] = self.options.dap
        tc.variables["ENABLE_BYTERANGE"] = self.options.byterange
        tc.variables["USE_HDF5"] = self.options.with_hdf5
        tc.variables["NC_FIND_SHARED_LIBS"] = self.options.with_hdf5 and self.dependencies["hdf5"].options.shared
        tc.variables["ENABLE_PARALLEL4"] = self.options.parallel4
        tc.variables["ENABLE_PARALLEL_TESTS"] = False
        tc.cache_variables["HDF5_HAS_COLL_METADATA_OPS"] = self.options.parallel4
        tc.cache_variables["CMAKE_TRY_COMPILE_CONFIGURATION"] = str(self.settings.build_type)
        tc.generate()

        tc = CMakeDeps(self)
        tc.generate()

    def build(self):
        cmake = CMake(self)
        cmake.configure()
        cmake.build()

    def package(self):
        copy(self, "COPYRIGHT", src=self.source_folder, dst=os.path.join(self.package_folder, "licenses"))
        cmake = CMake(self)
        cmake.install()

        bin_dir = os.path.join(self.package_folder, "bin")
        rm(self, "nc-config", bin_dir)
        rm(self, "*.settings", os.path.join(self.package_folder, "lib"))
        rmdir(self, os.path.join(self.package_folder, "lib", "cmake"))
        rmdir(self, os.path.join(self.package_folder, "lib", "pkgconfig"))
        rmdir(self, os.path.join(self.package_folder, "share"))
        if self.settings.os == "Windows" and self.options.shared:
            for vc_file in ["concrt*.dll", "msvcp*.dll", "vcruntime*.dll"]:
                rm(self, vc_file, bin_dir)
            if not self.options.build_utilities:
                rm(self, "*[!.dll]", bin_dir)
        elif not self.options.build_utilities:
            rmdir(self, bin_dir)

        if self.options.build_utilities:
            # Gives consumers the location of the netcdf tools, without needing a find_program.
            save(self, os.path.join(self.package_folder, "res", "netcdf_tools.cmake"), textwrap.dedent("""\
                set(NETCDF_NCCOPY_PATH "${CMAKE_CURRENT_LIST_DIR}/../bin/nccopy${CMAKE_EXECUTABLE_SUFFIX}")
                set(NETCDF_NCDUMP_PATH "${CMAKE_CURRENT_LIST_DIR}/../bin/ncdump${CMAKE_EXECUTABLE_SUFFIX}")
                set(NETCDF_NCGEN_PATH "${CMAKE_CURRENT_LIST_DIR}/../bin/ncgen${CMAKE_EXECUTABLE_SUFFIX}")
                set(NETCDF_NCGEN3_PATH "${CMAKE_CURRENT_LIST_DIR}/../bin/ncgen3${CMAKE_EXECUTABLE_SUFFIX}")
                """))

    def package_info(self):
        self.cpp_info.set_property("cmake_file_name", "netCDF")
        self.cpp_info.set_property("cmake_target_name", "netCDF::netcdf")
        self.cpp_info.set_property("pkg_config_name", "netcdf")
        if self.options.build_utilities:
            self.cpp_info.set_property("cmake_build_modules", [os.path.join("res", "netcdf_tools.cmake")])
        # Component libnetcdf is deprecated. Keeping it just for backward compatible.
        self.cpp_info.components["libnetcdf"].libs = ["netcdf"]
        if self._with_hdf5:
            self.cpp_info.components["libnetcdf"].requires.append("hdf5::hdf5")
            self.cpp_info.components["libnetcdf"].requires.append("zlib::zlib")
        if self.options.dap or self.options.byterange:
            self.cpp_info.components["libnetcdf"].requires.append("libcurl::libcurl")
        if self.settings.os in ["Linux", "FreeBSD"]:
            self.cpp_info.components["libnetcdf"].system_libs = ["dl", "m"]
        elif self.settings.os == "Windows":
            if self.options.shared:
                self.cpp_info.components["libnetcdf"].defines.append("DLL_NETCDF")
        self.cpp_info.components["libnetcdf"].set_property("cmake_target_name", "netCDF::netcdf")
        self.cpp_info.components["libnetcdf"].set_property("pkg_config_name", "netcdf")
