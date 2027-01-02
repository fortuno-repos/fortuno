# This file is part of Fortuno
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: BSD-2-Clause-Patent

target_sources(
  fortuno_coarray
  PRIVATE
  coabasetypes.F90
  coacmdapp.F90
  coaconlogger.F90
  coacontext.F90
  coadriver.F90
  coaenv.F90
  coatestinfo.F90
  coapurecase.F90
  coapuresuite.F90
)
