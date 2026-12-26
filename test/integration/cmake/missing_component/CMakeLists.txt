# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Test project checking the lookup of an installed Fortuno without the requested component
#
# The lookup must fail without defining any targets, so that projects can fall back to building
# Fortuno themselves (e.g. via FetchContent).

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_test_missing_component LANGUAGES Fortran)

find_package(Fortuno QUIET COMPONENTS nonexistent)
if (Fortuno_FOUND)
  message(FATAL_ERROR "Fortuno was found despite of the missing component")
endif ()
if (NOT Fortuno_NOT_FOUND_MESSAGE MATCHES "nonexistent")
  message(FATAL_ERROR "Fortuno was not found or did not report the missing component")
endif ()
if (TARGET Fortuno::fortuno)
  message(FATAL_ERROR "Fortuno defined its targets despite of the missing component")
endif ()

# The same installation must be usable, if no unavailable components are requested
find_package(Fortuno REQUIRED)
if (NOT TARGET Fortuno::fortuno)
  message(FATAL_ERROR "Fortuno did not define its targets")
endif ()
