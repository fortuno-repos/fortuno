! Licensed under the BSD Zero Clause License
! May be freely copied, modified and used without attribution.
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: 0BSD

!> Test app with command line interface, collecting and executing the tests.
program testapp_fypp
  use fortuno_serial, only : execute_serial_cmd_app, test_list
  use test_fixtured_fypp, only : fixtured_fypp_tests => tests
  use test_parametrized_fypp, only : parametrized_fypp_tests => tests
  use test_simple_fypp, only : simple_fypp_tests => tests
  implicit none

  call execute_serial_cmd_app(test_list([&
      simple_fypp_tests(),&
      fixtured_fypp_tests(),&
      parametrized_fypp_tests()&
    ])&
  )

end program testapp_fypp
