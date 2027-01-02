! Licensed under the BSD Zero Clause License
! May be freely copied, modified and used without attribution.
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: 0BSD

!> Test app, collecting and executing the tests
program testapp
  use fortuno_mpi, only : execute_mpi_cmd_app
  use test_simple_fpp, only : simple_fpp_tests => tests
  implicit none

  call execute_mpi_cmd_app(simple_fpp_tests())

end program testapp
