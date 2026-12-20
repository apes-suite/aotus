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

!> Unit tests for Lua error handling in aot_err_module.
program aot_err_test
  use, intrinsic :: iso_c_binding, only: c_null_char
  use flu_binding, only: flu_State, fluL_newstate, fluL_openlibs, &
    &                    fluL_loadstring, flu_pcall, flu_gettop, &
    &                    flu_pushinteger, flu_pop, flu_close
  use aot_err_module, only: aot_err_handler
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  type(flu_State) :: L
  integer :: err
  integer :: iError
  character(len=256) :: ErrString

  call reset_checks()

  L = fluL_newstate()
  call fluL_openlibs(L)

  ! A successful operation must leave the stack untouched.
  call flu_pushinteger(L, 1)
  call aot_err_handler(L, 0, 'no error:', ErrString=ErrString, &
    &                  ErrCode=iError)
  call check(iError == 0, 'success error code is zero')
  call check(trim(ErrString) == '', 'success error string is empty')
  call check(flu_gettop(L) == 1, 'success leaves stack untouched')
  call flu_pop(L)

  ! String error object: message copied and error object popped.
  err = fluL_loadstring(L, 'error("boom")' // c_null_char)
  call check(err == 0, 'load string error chunk')
  err = flu_pcall(L, 0, 0, 0)
  call check(err /= 0, 'pcall reports runtime error')
  ErrString = ''
  call aot_err_handler(L, err, 'test:', ErrString=ErrString, &
    &                  ErrCode=iError)
  call check(iError == err, 'string error code preserved')
  call check(index(trim(ErrString), 'boom') > 0, &
    &        'string error message extracted')
  call check(flu_gettop(L) == 0, 'string error object popped')

  ! Non-string error object: should not crash and should clear stack.
  err = fluL_loadstring(L, 'error({code=1})' // c_null_char)
  call check(err == 0, 'load table error chunk')
  err = flu_pcall(L, 0, 0, 0)
  call check(err /= 0, 'pcall reports table error')
  ErrString = ''
  call aot_err_handler(L, err, 'test:', ErrString=ErrString, &
    &                  ErrCode=iError)
  call check(iError == err, 'table error code preserved')
  call check(len_trim(ErrString) > 0, 'table error fallback message')
  call check(flu_gettop(L) == 0, 'table error object popped')

  call flu_close(L)

  call check_summary()

end program aot_err_test
