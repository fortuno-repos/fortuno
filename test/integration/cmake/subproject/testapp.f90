! This file is part of Fortuno.
! Licensed under the BSD-2-Clause Plus Patent license.
! SPDX-License-Identifier: BSD-2-Clause-Patent

!> Contains a minimal test
module testapp_tests
  use fortuno_serial, only : check => serial_check, test => serial_case_item, test_list
  implicit none

contains

  !> Returns the tests of this module
  function tests()
    type(test_list) :: tests

    tests = test_list([test("success", test_success)])

  end function tests


  subroutine test_success()
    call check(.true.)
  end subroutine test_success

end module testapp_tests


!> Minimal test app
program testapp
  use fortuno_serial, only : execute_serial_cmd_app
  use testapp_tests, only : tests
  implicit none

  call execute_serial_cmd_app(tests())

end program testapp
