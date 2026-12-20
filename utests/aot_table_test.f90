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

program aot_table_test
  use flu_binding, only: flu_State

  use flu_kinds_module, only: long_k
  use aotus_module, only: open_config_file, close_config
  use aot_top_module, only: aoterr_Fatal, aoterr_NonExistent, aoterr_WrongType
  use aot_table_module, only: aot_table_open, aot_table_close, &
    &                         aot_table_length, aot_table_get_val, &
    &                         aot_table_set_val
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  integer, parameter :: primes(5) = [ 1, 2, 3, 5, 7 ]

  type(flu_State) :: conf
  integer :: globhandle
  integer :: setthandle
  integer :: tabint
  integer :: tablen
  integer :: iError
  integer :: i
  integer(kind=long_k) :: longval
  integer(kind=long_k) :: readlong
  character(len=80) :: ErrString

  call reset_checks()
  call create_script('aot_table_test_config.lua')

  call open_config_file(L = conf, filename = 'aot_table_test_config.lua', &
    &                   ErrCode = iError, ErrString = ErrString)
  call check(iError == 0, 'open_config_file succeeded')
  if (iError /= 0) then
    write(*,*) trim(ErrString)
    call check_summary()
    STOP 1
  end if

  ! Testing for global Table
  call aot_table_open(L = conf, thandle = globhandle, key = 'primes')
  call check(globhandle > 0, 'open global table primes')

  if (globhandle > 0) then
    tablen = aot_table_length(L = conf, thandle = globhandle)
    call check(tablen == 5, 'table length is 5')

    do i=1,5
      call aot_table_get_val(L = conf, thandle = globhandle, &
        &                    pos = i, val = tabint, ErrCode = iError)
      call check(.not. btest(iError, aoterr_Fatal), &
        &        'read table entry without fatal error')
      call check(.not. btest(iError, aoterr_WrongType), &
        &        'read table entry without type error')
      if (.not. btest(iError, aoterr_Fatal)) then
        call check(tabint == primes(i), 'read table entry value')
      end if
    end do

    ! Attempting read of nonexistent entry
    call aot_table_get_val(L = conf, thandle = globhandle, &
      &                    pos = 10, val = tabint, ErrCode = iError)
    call check(btest(iError, aoterr_Fatal), &
      &        'nonexistent table entry is fatal')
    call check(btest(iError, aoterr_NonExistent), &
      &        'nonexistent table entry sets NonExistent')
  end if

  call aot_table_close(L = conf, thandle = globhandle)

  ! Store and retrieve 64-bit integer values by key and position.
  call aot_table_open(L = conf, thandle = setthandle)
  call check(setthandle > 0, 'create new table')

  longval = 5000000000_long_k
  call aot_table_set_val(val = longval, L = conf, thandle = setthandle, &
    &                   key = 'big')
  call aot_table_get_val(L = conf, thandle = setthandle, key = 'big', &
    &                    val = readlong, ErrCode = iError)
  call check(iError == 0, 'long key read error code')
  call check(readlong == longval, 'long key roundtrip')

  longval = 9007199254740993_long_k
  call aot_table_set_val(val = longval, L = conf, thandle = setthandle, &
    &                   pos = 1)
  call aot_table_get_val(L = conf, thandle = setthandle, pos = 1, &
    &                    val = readlong, ErrCode = iError)
  call check(iError == 0, 'long position read error code')
  call check(readlong == longval, 'long position roundtrip')

  call aot_table_close(L = conf, thandle = setthandle)

  call close_config(conf)

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) '-- test script for aot_table_test'
    write(22,*) 'primes = { 1, 2, 3, 5, 7 }'
    write(22,*) 'tabtab = { origin = {0.0, 0.0, 0.0} }'
    write(22,*) 'unnamed = { { kind = 1 } }'
    close(22)
  end subroutine create_script

end program aot_table_test
