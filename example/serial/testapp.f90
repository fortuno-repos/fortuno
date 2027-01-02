! Licensed under the BSD Zero Clause License
! May be freely copied, modified and used without attribution.
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: 0BSD

!> Test app with command line interface, collecting and executing the tests.
program testapp
  use fortuno_serial, only : execute_serial_cmd_app, test_list
  use test_fixtured, only : fixtured_tests => tests
  use test_parametrized, only : parametrized_tests => tests
  use test_simple, only : simple_tests => tests
  use test_fixtured_suite, only : fixtured_suite_tests => tests
  implicit none

  ! Creating and executing a command line app with the tests to be included.
  ! Note: this function does not return but stops the code with the right exit code.
  ! (0 on success, non-zero otherwise)
  call execute_serial_cmd_app(test_list([&
      simple_tests(),&
      parametrized_tests(),&
      fixtured_tests(),&
      fixtured_suite_tests()&
  ]))

end program testapp
