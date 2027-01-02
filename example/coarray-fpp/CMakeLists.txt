# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

# Example for a project with unit tests using the coarray interface of Fortuno and fpp-style macros
#
# The Fortuno targets carry the coarray flags Fortuno was built with, so they are applied to all
# targets linking to Fortuno automatically.

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_example_coarray_fpp LANGUAGES Fortran)

# Use Fortuno from the enclosing source tree, if available, or find an installed one
if (NOT TARGET Fortuno::fortuno_coarray)
  find_package(Fortuno REQUIRED COMPONENTS coarray)
endif ()

# The library to be tested
add_library(example_coarray_fpp_mylib mylib.f90)
# It does not link to Fortuno, but must be compiled with the same coarray flags
target_compile_options(example_coarray_fpp_mylib PRIVATE ${Fortuno_COARRAY_COMPILE_OPTIONS})

# The app running the unit tests
add_executable(
  example_coarray_fpp_testapp
  testapp.f90
  test_simple_fpp.F90
)
target_link_libraries(
  example_coarray_fpp_testapp PRIVATE example_coarray_fpp_mylib Fortuno::fortuno_coarray
)
if (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  # The expanded macros can exceed the default line length limit
  target_compile_options(example_coarray_fpp_testapp PRIVATE -ffree-line-length-none)
endif ()

# Note: when run with more than two images, some of the tests fail on purpose to demonstrate how
# Fortuno reports failures. The number of images depends on the settings of the coarray runtime.
if (PROJECT_IS_TOP_LEVEL)
  enable_testing()
  add_test(NAME example_coarray_fpp COMMAND example_coarray_fpp_testapp)
endif ()
