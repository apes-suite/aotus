! Copyright (c) 2012-2013, 2016, 2026 Harald Klimach <harald@klimachs.de>
!
! Parts of this file were written by Harald Klimach for German Research School
! of Simulation Sciences and University of Siegen.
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

program aotus_test
  use flu_binding, only: flu_State

  use flu_kinds_module, only: long_k
  use aotus_module, only: open_config_file, close_config, aot_get_val
  use aot_top_module, only: aoterr_Fatal, aoterr_NonExistent, aoterr_WrongType
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  type(flu_State) :: conf
  integer :: iError
  integer :: glob_int
  integer(kind=long_k) :: glob_long
  real :: glob_real
  logical :: glob_log
  character(len=20) :: glob_string
  character(len=3) :: short_string
  character(len=80) :: ErrString

  call reset_checks()
  call create_script('aotus_test_config.lua')

  call open_config_file(L = conf, filename = 'aotus_test_config.lua', &
    &                   ErrCode = iError, ErrString = ErrString)
  call check(iError == 0, 'open_config_file succeeded')
  if (iError /= 0) then
    write(*,*) trim(ErrString)
    call check_summary()
    STOP 1
  end if

  ! Testing for global INTEGER
  call aot_get_val(L = conf, key = 'int_test', &
    &                 val = glob_int, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read integer without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read integer without type error')
  call check(glob_int == 5, 'read integer value')

  ! Testing for global LONG
  call aot_get_val(L = conf, key = 'long_test', &
    &                 val = glob_long, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read long without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read long without type error')
  call check(glob_long == 5000000000_long_k, 'read long value')

  ! Testing a long integer above the exact double-precision range.
  call aot_get_val(L = conf, key = 'big_long_test', &
    &                 val = glob_long, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read big long without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read big long without type error')
  call check(glob_long == 9007199254740993_long_k, 'read big long value')

  ! Testing for global REAL
  call aot_get_val(L = conf, key = 'real_test', &
    &              val = glob_real, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read real without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read real without type error')
  call check(abs(glob_real - 0.5) <= epsilon(glob_real), 'read real value')

  ! Testing for global LOGICAL
  glob_log = .false.
  call aot_get_val(L = conf, key = 'log_test', &
    &              val = glob_log, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read logical without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read logical without type error')
  call check(glob_log, 'read logical value')

  ! Testing for global STRING
  call aot_get_val(L = conf, key = 'string_test', &
    &              val = glob_string, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read string without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read string without type error')
  call check(trim(glob_string) == 'last words', 'read string value')

  ! Testing for global non-fatal NONEXISTENT
  call aot_get_val(L = conf, key = 'nonexist', &
    &                 val = glob_int, ErrCode = iError, &
    &                 default = 1)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'missing value with default is not fatal')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'missing value with default has no type error')
  call check(btest(iError, aoterr_NonExistent), &
    &        'missing value with default sets NonExistent')
  call check(glob_int == 1, 'missing value uses default')

  ! Testing for global fatal NONEXISTENT
  call aot_get_val(L = conf, key = 'nonexist', &
    &                 val = glob_int, ErrCode = iError)
  call check(btest(iError, aoterr_Fatal), &
    &        'missing value without default is fatal')
  call check(btest(iError, aoterr_NonExistent), &
    &        'missing value without default sets NonExistent')

  ! Testing for global wrong type
  call aot_get_val(L = conf, key = 'string_test', &
    &                 val = glob_int, ErrCode = iError)
  call check(btest(iError, aoterr_Fatal), 'wrong type is fatal')
  call check(btest(iError, aoterr_WrongType), 'wrong type sets WrongType')

  ! Missing string should clear the output variable.
  glob_string = 'old'
  call aot_get_val(L = conf, key = 'nonexist', &
    &                 val = glob_string, ErrCode = iError)
  call check(btest(iError, aoterr_Fatal), 'missing string is fatal')
  call check(btest(iError, aoterr_NonExistent), &
    &        'missing string sets NonExistent')
  call check(glob_string == '', 'missing string clears output')

  ! A Lua string longer than the Fortran variable should be flagged.
  short_string = 'xyz'
  call aot_get_val(L = conf, key = 'long_string_test', &
    &                 val = short_string, ErrCode = iError)
  call check(btest(iError, aoterr_Fatal), 'too long string is fatal')
  call check(btest(iError, aoterr_WrongType), &
    &        'too long string sets WrongType')
  call check(short_string == '', 'too long string clears output')

  call close_config(conf)

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) '-- test script for aotus_test'
    write(22,*) 'int_test = 5'
    write(22,*) 'long_test = 5000000000'
    write(22,*) 'big_long_test = 9007199254740993'
    write(22,*) 'real_test = 0.5'
    write(22,*) 'log_test = true'
    write(22,*) "string_test = 'last words'"
    write(22,*) "long_string_test = 'abcdefghij'"
    close(22)
  end subroutine create_script

end program aotus_test
