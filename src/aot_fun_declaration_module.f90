! Copyright (c) 2012-2014, 2016 Harald Klimach <harald@klimachs.de>
!
! Parts of this file were written by Harald Klimach for
! German Research School of Simulation Sciences and University of Siegen.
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

!> Helping module to define the aot_fun_type without causing dependency locks.
module aot_fun_declaration_module
  use flu_kinds_module, only: long_k

  implicit none

  private

  !> Handle to an opened Lua function.
  !!
  !! The fields keep track of the function on the Lua stack and identify it
  !! across repeated evaluations.
  type aot_fun_type
    integer :: handle = 0             !< Stack index of the function handle.
    integer :: arg_count = 0          !< Number of arguments currently pushed.
    integer(kind=long_k) :: id = 0    !< Unique pointer-based function id.
  end type aot_fun_type

  public :: aot_fun_type

end module aot_fun_declaration_module
