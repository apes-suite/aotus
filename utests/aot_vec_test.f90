! Copyright (c) 2016 Harald Klimach <harald@klimachs.de>
! Copyright (c) 2016 Peter Vitt <peter.vitt2@uni-siegen.de>
!
! Parts of this file were written by Harald Klimach and Peter Vitt for
! University of Siegen.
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

!> A small program to test the usage of vectors.
program aot_vec_test
  use flu_binding, only: flu_State

  use aotus_module, only: open_config_file, close_config, aot_get_val, &
    &                     aot_top_get_val
  use aot_fun_module, only: aot_fun_type, aot_fun_top, aot_fun_do, &
    &                       aot_fun_put, aot_fun_id, aot_fun_open, &
    &                       aot_fun_close
  use aot_references_module, only: aot_reference_for, aot_reference_to_top
  use aot_table_module, only: aot_table_open, aot_table_close
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  type(flu_State) :: conf
  integer, allocatable :: fibo(:)
  integer, allocatable :: vError(:)
  character(len=22), allocatable :: names(:)
  real, allocatable :: res(:)

  integer :: iError
  integer :: thandle
  character(len=80) :: ErrString

  call reset_checks()
  call create_script('aot_vec_test_config.lua')
  call open_config_file(L = conf, filename = 'aot_vec_test_config.lua', &
    &                   ErrCode = iError, ErrString = ErrString)
  call check(iError == 0, 'open_config_file succeeded')
  if (iError /= 0) then
    write(*,*) trim(ErrString)
    call check_summary()
    STOP 1
  end if

  ! Reading a global list of numbers
  call aot_get_val( val       = fibo,   &
    &               ErrCode   = vError, &
    &               maxlength = 10,     &
    &               L         = conf,   &
    &               key       = 'fibo', &
    &               default   = [1, 1]  )

  call check(size(fibo) == 8, 'fibo vector length is 8')
  call check(all(vError == 0), 'fibo vector has no errors')

  deallocate(fibo)
  deallocate(vError)

  ! Reading a global scalar string into an allocatable array.
  call aot_get_val( val       = names,  &
    &               ErrCode   = vError, &
    &               maxlength = 10,     &
    &               L         = conf,   &
    &               key       = 'aname' )

  call check(size(names) == 1, 'aname vector length is 1')
  call check(all(vError == 0), 'aname vector has no errors')

  deallocate(names)
  deallocate(vError)

  ! Looking for vectors inside other tables.
  call aot_table_open(L = conf, key = 'stuff', thandle = thandle)
  call check(thandle > 0, 'open table stuff')

  if (thandle > 0) then
    call aot_get_val( val       = names,      &
      &               ErrCode   = vError,     &
      &               maxlength = 10,         &
      &               L         = conf,       &
      &               thandle   = thandle,    &
      &               key       = 'namelist'  )

    call check(size(names) == 3, 'namelist vector length is 3')
    call check(all(vError == 0), 'namelist vector has no errors')

    deallocate(names)
    deallocate(vError)

    call aot_get_val( val       = res,        &
      &               ErrCode   = vError,     &
      &               maxlength = 10,         &
      &               L         = conf,       &
      &               thandle   = thandle,    &
      &               key       = 'anumber'   )

    call check(size(res) == 1, 'anumber vector length is 1')
    call check(all(vError == 0), 'anumber vector has no errors')
  end if

  call aot_table_close(L = conf, thandle = thandle)

  call close_config(conf)

  ! for the sake of the address sanitizer
  if (allocated(res)) deallocate(res)
  if (allocated(vError)) deallocate(vError)

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) '-- test script for aotus_vec_test'
    write(22,*) 'fibo = {1, 1, 2, 3, 5, 8, 13, 21}'
    write(22,*) 'aname = "hello"'
    write(22,*) 'stuff = {'
    write(22,*) '  namelist = {"Angelo", "Bertie", "Caesar"},'
    write(22,*) '  anumber = 42.1'
    write(22,*) '}'
    close(22)
  end subroutine create_script

end program aot_vec_test
