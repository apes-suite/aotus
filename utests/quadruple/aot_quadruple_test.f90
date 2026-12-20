! Copyright (c) 2012-2013, 2026 Harald Klimach <harald@klimachs.de>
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
  use flu_binding, only: flu_State, flu_pushinteger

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
  real(kind=quad_k), allocatable :: qvec(:)
  real(kind=quad_k) :: qfixed(3)
  real(kind=quad_k) :: qshort(4)
  integer :: qfixed_err(3)
  integer :: qshort_err(4)
  integer, allocatable :: qerr(:)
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

  ! Reading without key/pos/thandle should consume the current stack top.
  call flu_pushinteger(conf, 3)
  call aot_get_val(L = conf, val = tab_quad, ErrCode = iError)
  call check(iError == 0 .and. abs(tab_quad - 3.0_quad_k) <= &
    &        epsilon(tab_quad), &
    &        'quad aot_get_val without key reads stack top')

  ! Quadruple vector edge cases.
  call aot_get_val(val = qvec, ErrCode = qerr, maxlength = 3, L = conf, &
    &              key = 'vec', default = [10.0_quad_k, 20.0_quad_k, &
    &                                     30.0_quad_k, 40.0_quad_k])
  call check(allocated(qvec) .and. size(qvec) == 3, &
    &        'quad vector capped to maxlength')
  call check(allocated(qerr) .and. size(qerr) == 3, &
    &        'quad vector error array matches maxlength')
  call check(all(qvec == [1.0_quad_k, 2.0_quad_k, 3.0_quad_k]), &
    &        'quad vector reads first maxlength entries')
  call check(all(qerr == 0), 'quad vector has no errors')
  deallocate(qvec, qerr)

  call aot_get_val(val = qvec, ErrCode = qerr, maxlength = 0, L = conf, &
    &              key = 'vec', default = [1.0_quad_k])
  call check(allocated(qvec) .and. size(qvec) == 0, &
    &        'quad zero maxlength returns empty vector')
  call check(allocated(qerr) .and. size(qerr) == 0, &
    &        'quad zero maxlength returns empty errors')
  deallocate(qvec, qerr)

  call aot_get_val(val = qvec, ErrCode = qerr, maxlength = 2, L = conf, &
    &              key = 'missing_vec', &
    &              default = [10.0_quad_k, 20.0_quad_k, 30.0_quad_k])
  call check(allocated(qvec) .and. size(qvec) == 2, &
    &        'quad missing vector default respects maxlength')
  call check(allocated(qerr) .and. size(qerr) == 2, &
    &        'quad missing vector error array matches length')
  call check(all(qvec == [10.0_quad_k, 20.0_quad_k]), &
    &        'quad missing vector uses capped default')
  call check(all(btest(qerr, aoterr_NonExistent)), &
    &        'quad missing vector reports NonExistent')
  deallocate(qvec, qerr)

  call aot_get_val(val = qfixed, ErrCode = qfixed_err, L = conf, &
    &              key = 'vec', default = [10.0_quad_k, 20.0_quad_k, &
    &                                     30.0_quad_k, 40.0_quad_k, &
    &                                     50.0_quad_k])
  call check(all(qfixed == [1.0_quad_k, 2.0_quad_k, 3.0_quad_k]), &
    &        'quad fixed vector clips long default')
  call check(all(qfixed_err == 0), 'quad fixed vector reads entries')

  call aot_get_val(val = qfixed, ErrCode = qfixed_err, L = conf, &
    &              key = 'missing_vec', &
    &              default = [10.0_quad_k, 20.0_quad_k, 30.0_quad_k, &
    &                         40.0_quad_k, 50.0_quad_k])
  call check(all(qfixed == [10.0_quad_k, 20.0_quad_k, 30.0_quad_k]), &
    &        'quad fixed vector clips long default on missing entry')
  call check(all(btest(qfixed_err, aoterr_NonExistent)), &
    &        'quad fixed vector missing entry reports NonExistent')

  call aot_get_val(val = qshort, ErrCode = qshort_err, L = conf, &
    &              key = 'shortvec', &
    &              default = [10.0_quad_k, 20.0_quad_k, 30.0_quad_k])
  call check(qshort(1) == 1.0_quad_k .and. qshort(2) == 2.0_quad_k .and. &
    &        qshort(3) == 30.0_quad_k, &
    &        'quad fixed vector fills remainder from default')
  call check(btest(qshort_err(3), aoterr_NonExistent) .and. &
    &        .not. btest(qshort_err(3), aoterr_Fatal), &
    &        'quad fixed default error not overwritten as Fatal')
  call check(btest(qshort_err(4), aoterr_Fatal), &
    &        'quad remaining fixed entry marked Fatal')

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
    write(22,*) 'vec = {1.0, 2.0, 3.0, 4.0, 5.0}'
    write(22,*) 'shortvec = {1.0, 2.0}'
    write(22,*) 'log_test = true'
    write(22,*) "string_test = 'last words'"
    close(22)
  end subroutine create_script

end program quadruple_test
