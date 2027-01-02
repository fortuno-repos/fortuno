! This file is part of Fortuno
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: BSD-2-Clause-Patent

! Compiled only if the coarray interface is requested (fpm compiles all source files)
#ifdef FORTUNO_WITH_COARRAY

!> Contains a trivial implementation for a pure coarray suite
module fortuno_coarray_coapuresuite
  use fortuno, only : test_item, test_list
  use fortuno_coarray_coabasetypes, only : coa_pure_suite_base
  implicit none

  private
  public :: coa_pure_suite, coa_pure_suite_item


  !> Base type for all coarray suites
  type, extends(coa_pure_suite_base) :: coa_pure_suite
  end type coa_pure_suite

contains

  !> Returns a coarray suite instance wrapped as test_item
  function coa_pure_suite_item(name, tests) result(testitem)
    character(*), intent(in) :: name
    type(test_list), intent(in) :: tests
    type(test_item) :: testitem

    call testitem%init(coa_pure_suite(name=name, tests=tests))

  end function coa_pure_suite_item

end module fortuno_coarray_coapuresuite

#endif
