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

program aot_buffer_test
  use flu_binding, only: flu_State, cbuf_type, fluL_newstate, fluL_loadfile, &
    &                    flu_dump, flu_free_cbuf, flu_isopen
  use aotus_module, only: aot_get_val, aot_err_handler, &
    &                     open_config_buffer, close_config, &
    &                     aoterr_Fatal, aoterr_NonExistent, aoterr_WrongType
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  integer :: err
  integer :: buflen
  integer :: glob_int
  integer :: iError
  type(cbuf_type) :: scriptBuffer
  type(flu_State) :: L

  call reset_checks()
  call create_script('aot_buffer_config.lua')

  L = fluL_newstate()
  err = fluL_loadfile(L, 'aot_buffer_config.lua')
  call aot_err_handler(L, err, 'Cannot load configuration file:', &
    &                  ErrCode=iError)
  call check(iError == 0, 'load configuration file')

  if (iError == 0) then
    ! Dump the loaded script into a buffer
    call flu_dump(L = L, buf = scriptbuffer, length = buflen, iError = err)
    call check(err == 0, 'dump script into a buffer')

    if (err == 0) then
      ! Completely close the state to reopen it with the buffered code.
      call close_config(L)

      call open_config_buffer(L, scriptbuffer%buffer, ErrCode=iError)
      call check(iError == 0, 'open buffered configuration')

      if (iError == 0) then
        call aot_get_val(L = L, key = 'int_test', &
          &              val = glob_int, ErrCode = iError)
        call check(.not. btest(iError, aoterr_Fatal), &
          &        'read integer without fatal error')
        call check(.not. btest(iError, aoterr_WrongType), &
          &        'read integer without type error')
        call check(glob_int == 5, 'read integer value')
      end if
      call flu_free_cbuf(scriptBuffer)
    end if
  end if

  if (flu_isopen(L)) call close_config(L)

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) '-- test script for aotus_test'
    write(22,*) 'int_test = 5'
    write(22,*) 'real_test = 0.5'
    write(22,*) 'log_test = true'
    write(22,*) "string_test = 'last words'"
    close(22)
  end subroutine create_script

end program aot_buffer_test
