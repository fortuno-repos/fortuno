# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

# Example for a project with unit tests using the serial interface of Fortuno and pure Fortran

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_example_serial LANGUAGES Fortran)

# Use Fortuno from the enclosing source tree, if available, or find an installed one
if (NOT TARGET Fortuno::fortuno_serial)
  find_package(Fortuno REQUIRED COMPONENTS serial)
endif ()

# The library to be tested
add_library(example_serial_mylib mylib.f90)

# The app running the unit tests
add_executable(
  example_serial_testapp
  testapp.f90
  test_fixtured.f90
  test_fixtured_module.f90
  test_fixtured_suite.f90
  test_parametrized.f90
  test_simple.f90
)
target_link_libraries(example_serial_testapp PRIVATE example_serial_mylib Fortuno::fortuno_serial)

# Note: some of the tests fail on purpose to demonstrate how Fortuno reports failures
if (PROJECT_IS_TOP_LEVEL)
  enable_testing()
  add_test(NAME example_serial COMMAND example_serial_testapp)
endif ()
