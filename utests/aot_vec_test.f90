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
    &                     aot_top_get_val, aoterr_NonExistent, aoterr_Fatal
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
  integer, allocatable :: vint(:)
  integer, allocatable :: verr(:)
  real, allocatable :: vreal(:)
  integer :: fixed_int(3)
  integer :: fixed_err(3)
  integer :: short_int(4)
  integer :: short_err(4)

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

  ! Edge cases for allocatable vectors with maxlength/defaults.
  call aot_get_val(val = vint, ErrCode = verr, maxlength = 3, L = conf, &
    &              key = 'bigvec', default = [10, 20, 30, 40])
  call check(allocated(vint) .and. size(vint) == 3, &
    &        'bigvec capped to maxlength')
  call check(allocated(verr) .and. size(verr) == 3, &
    &        'bigvec error array matches maxlength')
  call check(all(vint == [1, 2, 3]), 'bigvec reads first maxlength entries')
  call check(all(verr == 0), 'bigvec has no errors')
  deallocate(vint, verr)

  call aot_get_val(val = vint, ErrCode = verr, maxlength = 0, L = conf, &
    &              key = 'bigvec', default = [10, 20])
  call check(allocated(vint) .and. size(vint) == 0, &
    &        'zero maxlength returns empty vector')
  call check(allocated(verr) .and. size(verr) == 0, &
    &        'zero maxlength returns empty error array')
  deallocate(vint, verr)

  call aot_get_val(val = vint, ErrCode = verr, maxlength = 2, L = conf, &
    &              key = 'missing_vec', default = [10, 20, 30, 40])
  call check(allocated(vint) .and. size(vint) == 2, &
    &        'missing vector default respects maxlength')
  call check(all(vint == [10, 20]), 'missing vector uses capped default')
  call check(all(btest(verr, aoterr_NonExistent)), &
    &        'missing vector default reports NonExistent')
  deallocate(vint, verr)

  call aot_get_val(val = vreal, ErrCode = verr, maxlength = 3, L = conf, &
    &              key = 'realvec', default = [10.0, 20.0, 30.0, 40.0])
  call check(allocated(vreal) .and. size(vreal) == 3, &
    &        'real vector capped to maxlength')
  call check(all(vreal == [1.5, 2.5, 3.5]), &
    &        'real vector reads first maxlength entries')
  call check(all(verr == 0), 'real vector has no errors')
  deallocate(vreal, verr)

  call aot_get_val(val = vreal, ErrCode = verr, maxlength = 0, L = conf, &
    &              key = 'scalar_num')
  call check(allocated(vreal) .and. size(vreal) == 0, &
    &        'scalar with zero maxlength returns empty vector')
  call check(allocated(verr) .and. size(verr) == 0, &
    &        'scalar with zero maxlength returns empty errors')
  deallocate(vreal, verr)

  ! Edge cases for fixed-size vectors with defaults.
  call aot_get_val(val = fixed_int, ErrCode = fixed_err, L = conf, &
    &              key = 'bigvec', default = [10, 20, 30, 40, 50])
  call check(all(fixed_int == [1, 2, 3]), &
    &        'fixed vector clips long default to target size')
  call check(all(fixed_err == 0), 'fixed vector reads first target entries')

  call aot_get_val(val = fixed_int, ErrCode = fixed_err, L = conf, &
    &              key = 'missing_vec', default = [10, 20, 30, 40, 50])
  call check(all(fixed_int == [10, 20, 30]), &
    &        'fixed vector clips long default on missing entry')
  call check(all(btest(fixed_err, aoterr_NonExistent)), &
    &        'fixed vector missing entry reports NonExistent')
  call check(.not. any(btest(fixed_err, aoterr_Fatal)), &
    &        'fixed vector clipped default is not fatal')

  call aot_get_val(val = short_int, ErrCode = short_err, L = conf, &
    &              key = 'shortvec', default = [10, 20, 30, 40])
  call check(all(short_int == [1, 2, 30, 40]), &
    &        'fixed vector fills remainder from default')
  call check(short_err(1) == 0 .and. short_err(2) == 0, &
    &        'fixed vector entries read without errors')
  call check(btest(short_err(3), aoterr_NonExistent) .and. &
    &        btest(short_err(4), aoterr_NonExistent), &
    &        'fixed vector defaults marked NonExistent')
  call check(.not. btest(short_err(3), aoterr_Fatal), &
    &        'fixed vector default not overwritten as Fatal')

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
    write(22,*) 'bigvec = {1, 2, 3, 4, 5}'
    write(22,*) 'shortvec = {1, 2}'
    write(22,*) 'realvec = {1.5, 2.5, 3.5, 4.5, 5.5}'
    write(22,*) 'scalar_num = 42.1'
    write(22,*) 'stuff = {'
    write(22,*) '  namelist = {"Angelo", "Bertie", "Caesar"},'
    write(22,*) '  anumber = 42.1'
    write(22,*) '}'
    close(22)
  end subroutine create_script

end program aot_vec_test
