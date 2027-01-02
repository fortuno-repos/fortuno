! Licensed under the BSD Zero Clause License
! May be freely copied, modified and used without attribution.
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: 0BSD

!> Demo module/library to be tested
module mylib
  implicit none

  private
  public :: broadcast

contains


  !> Broadcasts a scalar integer.
  subroutine broadcast(buffer, source)

    !> Buffer to broadcast
    integer, intent(inout) :: buffer

    !> Source image
    integer, intent(in) :: source

    integer :: stat

    call co_broadcast(buffer, source)

  end subroutine broadcast

end module mylib
