! Copyright (c) 2012-2013 Harald Klimach <harald@klimachs.de>
!
! Parts of this file were written by Harald Klimach for German Research School
! of Simulation Sciences.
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

program quadruple_test
  use flu_binding, only: flu_State

  use aotus_module, only: open_config_file, close_config, aot_get_val
  use aot_top_module, only: aoterr_Fatal, aoterr_NonExistent, aoterr_WrongType
  use aot_table_module, only: aot_table_open, aot_table_close
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  integer, parameter :: quad_k = selected_real_kind(33)

  type(flu_State) :: conf
  integer :: iError
  real(kind=quad_k) :: glob_quad
  real(kind=quad_k) :: tab_quad
  integer :: thandle
  character(len=80) :: ErrString

  call reset_checks()
  call create_script('quad_test_config.lua')
  call open_config_file(L = conf, filename = 'quad_test_config.lua', &
    &                   ErrCode = iError, ErrString = ErrString)
  call check(iError == 0, 'open_config_file succeeded')
  if (iError /= 0) then
    write(*,*) trim(ErrString)
    call check_summary()
    STOP 1
  end if

  ! Testing for global quadruple
  call aot_get_val(L = conf, key = 'real_test', &
    &              val = glob_quad, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read global quadruple without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read global quadruple without type error')
  call check(abs(glob_quad - 0.5_quad_k) <= epsilon(glob_quad), &
    &        'read global quadruple value')

  ! Testing for global Table
  call aot_table_open(L = conf, thandle = thandle, key = 'tab')
  call check(thandle > 0, 'open global table tab')

  call aot_get_val(L = conf, thandle = thandle, &
    &              key = 'real_in_tab', val = tab_quad, ErrCode = iError)
  call check(.not. btest(iError, aoterr_Fatal), &
    &        'read table quadruple without fatal error')
  call check(.not. btest(iError, aoterr_WrongType), &
    &        'read table quadruple without type error')
  call check(abs(tab_quad - 2.0_quad_k) <= epsilon(tab_quad), &
    &        'read table quadruple value')

  call aot_table_close(L = conf, thandle = thandle)

  call close_config(conf)

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) '-- test script for aotus_test'
    write(22,*) 'int_test = 5'
    write(22,*) 'long_test = 5000000000'
    write(22,*) 'real_test = 0.5'
    write(22,*) 'tab = {real_in_tab = 2.0}'
    write(22,*) 'log_test = true'
    write(22,*) "string_test = 'last words'"
    close(22)
  end subroutine create_script

end program quadruple_test
