# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

#[=================================================================================================[
#                                 Basic project definition                                         #
#]=================================================================================================]

cmake_minimum_required(VERSION 3.25...4.1)

list(APPEND CMAKE_MESSAGE_CONTEXT Fortuno)

# The version is stored in the file VERSION
file(READ "${CMAKE_CURRENT_SOURCE_DIR}/VERSION" _fortuno_version)
string(STRIP "${_fortuno_version}" _fortuno_version)
set_property(
  DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/VERSION"
)

project(
  Fortuno
  VERSION ${_fortuno_version}
  DESCRIPTION "Flextensible unit testing framework for Fortran"
  HOMEPAGE_URL "https://github.com/fortuno-repos/fortuno"
  LANGUAGES Fortran
)

list(APPEND CMAKE_MODULE_PATH ${PROJECT_SOURCE_DIR}/cmake)
include(FortunoHelpers)

fortuno_check_source_version()

#[=================================================================================================[
#                           Build configuration options                                            #
#]=================================================================================================]

# Options renamed after version 0.1.0
# TODO: Remove the old names after the next release
fortuno_rename_option(FORTUNO_WITH_TESTS FORTUNO_BUILD_TESTS)
fortuno_rename_option(FORTUNO_WITH_EXAMPLES FORTUNO_BUILD_EXAMPLES)
fortuno_rename_option(FORTUNO_FFLAGS_THREADSAFE FORTUNO_THREADSAFE_FLAGS)
fortuno_rename_option(FORTUNO_LDFLAGS_THREADSAFE FORTUNO_THREADSAFE_FLAGS)

option(
  FORTUNO_BUILD_SHARED_LIBS
  "Fortuno: Whether to build shared libraries"
  ${PROJECT_IS_TOP_LEVEL}
)
option(
  FORTUNO_WITH_SERIAL
  "Fortuno: Whether to build the serial interface (fortuno_serial)"
  ON
)
option(
  FORTUNO_WITH_MPI
  "Fortuno: Whether to build the MPI interface (fortuno_mpi)"
  OFF
)
option(
  FORTUNO_WITH_COARRAY
  "Fortuno: Whether to build the coarray interface (fortuno_coarray)"
  OFF
)
option(
  FORTUNO_BUILD_EXAMPLES
  "Fortuno: Whether to build the examples"
  ${PROJECT_IS_TOP_LEVEL}
)
option(
  FORTUNO_BUILD_TESTS
  "Fortuno: Whether to build the tests"
  ${PROJECT_IS_TOP_LEVEL}
)
option(
  FORTUNO_INSTALL
  "Fortuno: Whether to install the project"
  ${PROJECT_IS_TOP_LEVEL}
)
set(
  FORTUNO_INSTALL_MODULEDIR
  "modules"
  CACHE STRING
  "Fortuno: Sub-directory for installed Fortran module files (relative to CMAKE_INSTALL_LIBDIR)"
)

# Compiler dependent defaults
set(_threadsafe_flags "")
if (CMAKE_Fortran_COMPILER_ID STREQUAL "NAG")
  set(_threadsafe_flags "-thread_safe")
endif ()

set(
  FORTUNO_THREADSAFE_FLAGS
  "${_threadsafe_flags}"
  CACHE STRING
  "Fortuno: Compiler and linker flags needed to build thread-safe code"
)
if (FORTUNO_WITH_COARRAY)
  fortuno_rename_coarray_flags()
endif ()
set(
  FORTUNO_COARRAY_FLAGS
  ""
  CACHE STRING
  "Fortuno: Compiler and linker flags enabling coarrays (no defaults, must be set if needed)"
)
set(
  FORTUNO_COARRAY_LINK_LIBRARIES
  ""
  CACHE STRING
  "Fortuno: Libraries linked into coarray programs after the object files (e.g. coarray runtime)"
)
set(
  FORTUNO_TEST_MPI_NPROCS
  4
  CACHE STRING
  "Fortuno: Number of MPI processes for the tests (only used for the MPI tests, at least 3)"
)
set(
  FORTUNO_TEST_COARRAY_NIMAGES
  4
  CACHE STRING
  "Fortuno: Number of images for the tests (only used for the coarray tests, at least 3)"
)
set(
  FORTUNO_TEST_COARRAY_LAUNCHER
  ""
  CACHE STRING
  "Fortuno: Coarray test launcher, number of images is appended (empty: start tests directly)"
)
set(
  FORTUNO_TEST_COARRAY_ENV_VARS
  "GFORTRAN_NUM_IMAGES;FOR_COARRAY_NUM_IMAGES;NAGFORTRAN_NUM_IMAGES"
  CACHE STRING
  "Fortuno: Environment variables set to the number of images when running the coarray tests"
)

# Settings rarely needed by users (shown only in the advanced view of ccmake and cmake-gui)
mark_as_advanced(
  FORTUNO_INSTALL_MODULEDIR
  FORTUNO_THREADSAFE_FLAGS
  FORTUNO_TEST_MPI_NPROCS
  FORTUNO_TEST_COARRAY_NIMAGES
  FORTUNO_TEST_COARRAY_LAUNCHER
  FORTUNO_TEST_COARRAY_ENV_VARS
)

#[=================================================================================================[
#                            Project configuration                                                 #
#]=================================================================================================]

if (FORTUNO_INSTALL)
  include(CMakePackageConfigHelpers)
  include(GNUInstallDirs)
endif ()

set(BUILD_SHARED_LIBS ${FORTUNO_BUILD_SHARED_LIBS})
# With coarray support, all programs using Fortuno become coarray programs, which may start several
# images per MPI process
if (FORTUNO_WITH_MPI AND FORTUNO_WITH_COARRAY)
  message(FATAL_ERROR
    "FORTUNO_WITH_MPI and FORTUNO_WITH_COARRAY can not be enabled at the same time. Use separate "
    "Fortuno builds for MPI and for coarray projects."
  )
endif ()

# The build type is a global setting, which should not be changed when included in other projects
if (PROJECT_IS_TOP_LEVEL)
  fortuno_setup_build_type("RelWithDebInfo")
endif ()

if (FORTUNO_WITH_MPI)
  find_package(MPI REQUIRED COMPONENTS Fortran)
endif ()

if (FORTUNO_WITH_COARRAY)
  fortuno_setup_coarray_flags()
endif ()

#[=================================================================================================[
#                                 Build definitions                                                #
#]=================================================================================================]

add_subdirectory(include)
add_subdirectory(src)

# Directory containing the Fypp include files (to be passed to Fypp via -I)
set(Fortuno_FYPP_INCLUDE_DIR "${PROJECT_SOURCE_DIR}/include")

# Options needed to compile coarray code, which does not link to Fortuno (e.g. the tested library)
set(Fortuno_COARRAY_COMPILE_OPTIONS "${FORTUNO_COARRAY_COMPILE_OPTIONS}")

# With coarray support, the serial examples are compiled with the coarray flags as well. The NAG
# compiler (tested: 7.2, build 7244) generates invalid C code for the parametrized tests in this case
# (undeclared C variable for a constant module array, if also its size is queried in the module).
set(FORTUNO_SKIP_SERIAL_EXAMPLES FALSE)
if (FORTUNO_WITH_SERIAL AND FORTUNO_WITH_COARRAY AND CMAKE_Fortran_COMPILER_ID STREQUAL "NAG")
  set(FORTUNO_SKIP_SERIAL_EXAMPLES TRUE)
  message(STATUS "Skipping the serial examples due to a bug of the NAG compiler with coarrays")
endif ()

if (FORTUNO_BUILD_EXAMPLES)
  add_subdirectory(example)
endif ()
if (FORTUNO_BUILD_TESTS)
  enable_testing()
  add_subdirectory(test)
endif ()

#[=================================================================================================[
#                                 Install or Export                                                #
#]=================================================================================================]

if (FORTUNO_INSTALL)

  # pkg-config files
  if (FORTUNO_WITH_COARRAY)
    set(FORTUNO_COARRAY_FLAGS_PC "${FORTUNO_COARRAY_FLAGS}")
    set(FORTUNO_COARRAY_LINK_LIBRARIES_PC "${FORTUNO_COARRAY_LINK_LIBRARIES}")
  else ()
    set(FORTUNO_COARRAY_FLAGS_PC "")
    set(FORTUNO_COARRAY_LINK_LIBRARIES_PC "")
  endif ()
  set(pc_names fortuno)
  if (FORTUNO_WITH_SERIAL)
    list(APPEND pc_names fortuno_serial)
  endif ()
  if (FORTUNO_WITH_MPI)
    list(APPEND pc_names fortuno_mpi)
  endif ()
  if (FORTUNO_WITH_COARRAY)
    list(APPEND pc_names fortuno_coarray)
  endif ()
  foreach (pc_name IN LISTS pc_names)
    configure_file(cmake/${pc_name}.pc.in ${pc_name}.pc @ONLY)
    install(
      FILES ${CMAKE_CURRENT_BINARY_DIR}/${pc_name}.pc
      DESTINATION ${CMAKE_INSTALL_LIBDIR}/pkgconfig
      COMPONENT Fortuno_development
    )
  endforeach ()

  # cmake export files
  set(config_install_dir "${CMAKE_INSTALL_LIBDIR}/cmake/Fortuno")
  write_basic_package_version_file(
    ${CMAKE_CURRENT_BINARY_DIR}/fortuno-config-version.cmake
    VERSION ${PROJECT_VERSION}
    # TODO: Switch to SameMajorVersion as soon as project version reaches 1.0.
    COMPATIBILITY SameMinorVersion
  )

  # Config file for the installed package
  set(fypp_include_dir "${CMAKE_INSTALL_INCLUDEDIR}")
  configure_package_config_file(
    cmake/fortuno-config.cmake.in
    ${CMAKE_CURRENT_BINARY_DIR}/install/fortuno-config.cmake
    INSTALL_DESTINATION ${config_install_dir}
    PATH_VARS fypp_include_dir
  )
  install(
    FILES
      ${CMAKE_CURRENT_BINARY_DIR}/fortuno-config-version.cmake
      ${CMAKE_CURRENT_BINARY_DIR}/install/fortuno-config.cmake
    DESTINATION ${config_install_dir}
    COMPONENT Fortuno_development
  )
  install(
    EXPORT FortunoTargets
    FILE fortuno-targets.cmake
    NAMESPACE Fortuno::
    DESTINATION ${config_install_dir}
    COMPONENT Fortuno_development
  )
  fortuno_install_stale_config_check("${config_install_dir}")

  # Config file for using the package directly from the build tree
  set(fypp_include_dir "${Fortuno_FYPP_INCLUDE_DIR}")
  configure_package_config_file(
    cmake/fortuno-config.cmake.in
    ${CMAKE_CURRENT_BINARY_DIR}/fortuno-config.cmake
    INSTALL_DESTINATION ${CMAKE_CURRENT_BINARY_DIR}
    INSTALL_PREFIX ${CMAKE_CURRENT_BINARY_DIR}
    PATH_VARS fypp_include_dir
  )
  export(
    EXPORT FortunoTargets
    FILE fortuno-targets.cmake
    NAMESPACE Fortuno::
  )

endif ()

# Make project available for FetchContent
if (NOT PROJECT_IS_TOP_LEVEL)
  return(
    PROPAGATE
    Fortuno_VERSION
    Fortuno_VERSION_MAJOR
    Fortuno_VERSION_MINOR
    Fortuno_VERSION_PATCH
    Fortuno_VERSION_TWEAK
    Fortuno_FYPP_INCLUDE_DIR
    Fortuno_COARRAY_COMPILE_OPTIONS
  )
endif ()
