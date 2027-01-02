# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Test project including Fortuno as subproject
#
# Variables to pass via -D: FORTUNO_SOURCE_DIR (Fortuno source tree)

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_test_subproject LANGUAGES Fortran)

set(build_type_before "${CMAKE_BUILD_TYPE}")
add_subdirectory("${FORTUNO_SOURCE_DIR}" fortuno)

if (NOT "${CMAKE_BUILD_TYPE}" STREQUAL "${build_type_before}")
  message(FATAL_ERROR "Fortuno changed the build type of the parent project")
endif ()
if (NOT Fortuno_VERSION)
  message(FATAL_ERROR "Fortuno did not propagate its version")
endif ()
if (NOT EXISTS "${Fortuno_FYPP_INCLUDE_DIR}/fortuno_serial.fypp")
  message(FATAL_ERROR "Fortuno did not propagate the directory of the Fypp include files")
endif ()
if (TARGET fortuno_test_unit_testapp OR TARGET example_serial_testapp)
  message(FATAL_ERROR "Fortuno builds its tests or examples as subproject by default")
endif ()

add_executable(testapp testapp.f90)
target_link_libraries(testapp PRIVATE Fortuno::fortuno_serial)
