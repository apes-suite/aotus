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

!> Unit tests for the Lua output helper routines.
program aot_out_test
  use aotus_module, only: flu_State, open_config_chunk, close_config, &
    &                     aot_get_val
  use aot_out_module, only: aot_out_type, aot_out_open, aot_out_close, &
    &                       aot_out_open_table, aot_out_close_table, &
    &                       aot_out_val, aot_out_toChunk
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  type(aot_out_type) :: out_conf
  type(flu_State) :: L
  integer :: iError
  integer :: u
  integer, allocatable :: arr(:)
  integer, allocatable :: arr_err(:)
  character(len=1024) :: chunk
  character(len=5) :: smallchunk
  character(len=80) :: ErrString
  character(len=80) :: tricky
  character(len=80) :: readstr
  real :: readreal
  logical :: is_open
  logical :: wrote_file

  call reset_checks()
  chunk = ''
  smallchunk = ''
  ErrString = ''
  wrote_file = .false.

  ! Opening without filename or outUnit must return a defined error status.
  call aot_out_open(out_conf, outstat=iError)
  call check(iError /= 0, 'open without target reports error')
  call aot_out_close(out_conf)

  ! Write a script to a file and convert it to a chunk before closing.
  call aot_out_open(out_conf, filename='aot_out_test.lua', outstat=iError)
  call check(iError == 0, 'open output file')

  if (iError == 0) then
    wrote_file = .true.
    call aot_out_open_table(out_conf, 'screen')
    call aot_out_val(out_conf, 123, 'width')
    call aot_out_val(out_conf, 456, 'height')
    call aot_out_close_table(out_conf)
    call aot_out_val(out_conf, [1, 2, 3, 4], 'testarray')
    call aot_out_val(out_conf, [1, 2, 3], 'zero_mpl', max_per_line=0)
    call aot_out_val(out_conf, 1.5, 'realval')
    tricky = "it's a \ test" // new_line('x') // 'second'
    call aot_out_val(out_conf, tricky, 'tricky')

    call aot_out_toChunk(out_conf, chunk, ErrCode=iError, &
      &                  ErrString=ErrString)
    call check(iError == 0, 'convert written file to chunk')
    call check(len_trim(chunk) > 0, 'chunk is not empty')
    call check(chunk(1:1) /= new_line('x'), &
      &        'chunk does not start with an extra newline')

    call aot_out_toChunk(out_conf, smallchunk, ErrCode=iError, &
      &                  ErrString=ErrString)
    call check(iError == 2, 'too small chunk reports length error')
    call check(len_trim(ErrString) > 0, 'too small chunk has message')

    call aot_out_close(out_conf)
  end if

  if (wrote_file) then
    open(unit=u, file='aot_out_test.lua', status='old')
    close(unit=u, status='delete')
  end if

  call check(len_trim(chunk) > 0, 'chunk available for roundtrip')
  if (len_trim(chunk) > 0) then
    call open_config_chunk(L, trim(chunk), ErrCode=iError, &
      &                    ErrString=ErrString)
    call check(iError == 0, 'written chunk is valid Lua')

    if (iError == 0) then
      call aot_get_val(L=L, key='testarray', val=arr, ErrCode=arr_err, &
        &              maxlength=4)
      call check(allocated(arr) .and. size(arr) == 4, &
        &        'read back array from written chunk')
      if (allocated(arr)) then
        call check(all(arr == [1, 2, 3, 4]), 'written array values')
        deallocate(arr)
      end if
      call check(allocated(arr_err), 'written array errors allocated')
      if (allocated(arr_err)) then
        call check(all(arr_err == 0), 'written array read without errors')
        deallocate(arr_err)
      end if

      call aot_get_val(L=L, key='zero_mpl', val=arr, ErrCode=arr_err, &
        &              maxlength=3)
      call check(allocated(arr) .and. size(arr) == 3, &
        &        'read back array with invalid max_per_line')
      if (allocated(arr)) then
        call check(all(arr == [1, 2, 3]), 'invalid max_per_line array values')
        deallocate(arr)
      end if
      if (allocated(arr_err)) deallocate(arr_err)

      readstr = ''
      call aot_get_val(L=L, key='tricky', val=readstr, ErrCode=iError)
      call check(iError == 0, 'read escaped string without error')
      call check(trim(readstr) == trim(tricky), &
        &        'escaped string roundtrip preserves content')

      readreal = 0.0
      call aot_get_val(L=L, key='realval', val=readreal, ErrCode=iError)
      call check(iError == 0, 'read real value without error')
      call check(abs(readreal - 1.5) <= epsilon(readreal), &
        &        'named real value roundtrip')

      call close_config(L)
    end if
  end if

  ! Pre-connected read/write unit remains open after aot_out_close.
  open(newunit=u, file='aot_out_test_ext.lua', status='replace', &
    &  action='readwrite')
  call aot_out_open(out_conf, outUnit=u, outstat=iError)
  call check(iError == 0, 'open pre-connected output unit')

  if (iError == 0) then
    call aot_out_val(out_conf, 7, 'seven')
    call aot_out_toChunk(out_conf, chunk, ErrCode=iError)
    call check(iError == 0, 'convert pre-connected output to chunk')
    call aot_out_close(out_conf)
    inquire(unit=u, opened=is_open)
    call check(is_open, 'external unit remains open after close')
  end if
  close(unit=u, status='delete')

  call check_summary()

end program aot_out_test
