# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Installs Fortuno from a build tree into a freshly created prefix
#
# Variables to pass via -D: BINARY_DIR (Fortuno build tree), PREFIX (installation prefix),
# CONFIG (build configuration, may be empty)

file(REMOVE_RECURSE "${PREFIX}")
set(config_args)
if (CONFIG)
  set(config_args --config "${CONFIG}")
endif ()
execute_process(
  COMMAND "${CMAKE_COMMAND}" --install "${BINARY_DIR}" --prefix "${PREFIX}" ${config_args}
  COMMAND_ERROR_IS_FATAL ANY
)
