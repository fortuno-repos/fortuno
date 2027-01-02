# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

list(APPEND CMAKE_MESSAGE_CONTEXT Test)

# Sets the variable <env_var> to the environment settings (list) selecting <nimages> images in the
# coarray runtimes, using the environment variables listed in FORTUNO_TEST_COARRAY_ENV_VARS
function (fortuno_get_coarray_env env_var nimages)
  set(${env_var} "${FORTUNO_TEST_COARRAY_ENV_VARS}")
  list(TRANSFORM ${env_var} APPEND "=${nimages}")
  return(PROPAGATE ${env_var})
endfunction ()

# Runs the given tests with a single image in coarray enabled builds, where all programs using
# Fortuno are coarray programs (the coarray runtimes start one image per core by default otherwise).
function (fortuno_set_single_image)
  if (FORTUNO_WITH_COARRAY)
    fortuno_get_coarray_env(env 1)
    set_tests_properties(${ARGN} PROPERTIES ENVIRONMENT "${env}")
  endif ()
endfunction ()

# The unit tests use the serial interface
if (FORTUNO_WITH_SERIAL)
  add_subdirectory(unit)
else ()
  message(STATUS "Serial interface disabled, skipping the unit tests")
endif ()

# Tests of the examples as standalone projects (require the installation rules)
if (FORTUNO_INSTALL)
  add_subdirectory(integration/cmake)
endif ()
