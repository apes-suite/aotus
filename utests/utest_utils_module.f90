! Copyright (c) 2026 Harald Klimach <harald@klimachs.de>
!
! Permission is hereby granted, free of charge, to any person obtaining a copy
! of this software and associated documentation files (the "Software"), to deal
! in the Software without restriction, including without limitation the rights
! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
! copies of the Software, and to permit persons to whom the Software is
! furnished to do so, subject to the following conditions:
!
! The above copyright notice and this permission notice shall be included in
! all copies or substantial portions of the Software.
!
! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
! IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
! DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
! OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE
! OR OTHER DEALINGS IN THE SOFTWARE.
! **************************************************************************** !

!> Small collection of helpers shared by unit tests.
module utest_utils_module
  use, intrinsic :: iso_c_binding
  use flu_binding, only: flu_State, flu_tolstring
  use flu_kinds_module, only: long_k
  use lua_fif, only: lua_tolstring

  implicit none

  private

  public :: check, check_cstring, check_lstring, check_summary, reset_checks
  public :: ptr_eq, ptr_to_int

  integer :: failures = 0

  !> Check a Lua string via the raw C interface.
  interface check_lstring
    module procedure check_lstring_raw
    module procedure check_lstring_flu
  end interface check_lstring


contains


  !> Reset the failure counter.
  subroutine reset_checks()
    failures = 0
  end subroutine reset_checks


  !> Record a failed check with a descriptive message.
  subroutine check(condition, message)
    logical, intent(in) :: condition
    character(len=*), intent(in) :: message

    if (.not. condition) then
      failures = failures + 1
      write(*,*) 'FAILED: ', trim(message)
    end if
  end subroutine check


  !> Print the final test status line expected by the test harness.
  subroutine check_summary()
    if (failures == 0) then
      write(*,*) 'PASSED'
    else
      write(*,*) 'FAILED: ', failures, ' check(s) failed'
    end if
  end subroutine check_summary


  !> Check a NUL-terminated C string pointed to by a C pointer.
  subroutine check_cstring(ptr, expected, message)
    type(c_ptr), intent(in) :: ptr
    character(len=*), intent(in) :: expected
    character(len=*), intent(in) :: message

    character, pointer :: chars(:)
    integer :: i
    integer :: nchars
    logical :: same

    same = c_associated(ptr)
    nchars = len(expected)
    if (same) then
      call c_f_pointer(ptr, chars, [nchars + 1])
      same = (chars(nchars + 1) == c_null_char)
      if (same) then
        do i = 1, nchars
          if (chars(i) /= expected(i:i)) then
            same = .false.
            exit
          end if
        end do
      end if
      nullify(chars)
    end if
    call check(same, message)
  end subroutine check_cstring


  !> Compare two C pointers by their address values.
  function ptr_eq(a, b) result(equal)
    type(c_ptr), intent(in) :: a, b
    logical :: equal
    integer(c_intptr_t) :: ia, ib

    ia = transfer(a, 0_c_intptr_t)
    ib = transfer(b, 0_c_intptr_t)
    equal = (ia == ib)
  end function ptr_eq


  !> Convert a C pointer to an integer address.
  function ptr_to_int(a) result(i)
    type(c_ptr), intent(in) :: a
    integer(kind=long_k) :: i

    i = int(transfer(a, 0_c_intptr_t), kind=long_k)
  end function ptr_to_int


  !> Check a Lua string obtained through the raw lua_fif interface.
  subroutine check_lstring_raw(L, index, expected, message)
    type(c_ptr), intent(in) :: L
    integer(c_int), intent(in) :: index
    character(len=*), intent(in) :: expected
    character(len=*), intent(in) :: message

    type(c_ptr) :: sptr
    integer(c_size_t) :: slen
    character, pointer :: chars(:)
    integer :: i
    integer :: nchars
    logical :: same

    sptr = lua_tolstring(L, index, slen)
    same = c_associated(sptr)
    nchars = int(slen)
    if (same) then
      same = (nchars == len(expected))
    end if
    if (same) then
      call c_f_pointer(sptr, chars, [nchars])
      do i = 1, nchars
        if (chars(i) /= expected(i:i)) then
          same = .false.
          exit
        end if
      end do
    end if
    call check(same, message)
  end subroutine check_lstring_raw


  !> Check a Lua string obtained through the Fortran-style flu_binding.
  subroutine check_lstring_flu(L, index, expected, message)
    type(flu_State), intent(inout) :: L
    integer, intent(in) :: index
    character(len=*), intent(in) :: expected
    character(len=*), intent(in) :: message

    integer :: slen
    character, pointer :: chars(:)
    integer :: i
    logical :: same

    chars => flu_tolstring(L, index, slen)
    same = (slen == len(expected))
    if (same) then
      do i = 1, slen
        if (chars(i) /= expected(i:i)) then
          same = .false.
          exit
        end if
      end do
    end if
    call check(same, message)
    nullify(chars)
  end subroutine check_lstring_flu

end module utest_utils_module
