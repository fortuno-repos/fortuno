# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

list(APPEND CMAKE_MESSAGE_CONTEXT Test)

# Sets the variable <env_var> to the environment settings (list) selecting <nimages> images in the
# coarray runtimes of the different compilers (gfortran, Intel, NAG)
function (fortuno_get_coarray_env env_var nimages)
  set(${env_var}
    GFORTRAN_NUM_IMAGES=${nimages}
    FOR_COARRAY_NUM_IMAGES=${nimages}
    NAGFORTRAN_NUM_IMAGES=${nimages}
  )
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
