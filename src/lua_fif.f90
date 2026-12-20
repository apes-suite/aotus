! Copyright (c) 2011-2012, 2015-2016, 2026 Harald Klimach <harald@klimachs.de>
! Copyright (c) 2012-2013 James Spencer <j.spencer@imperial.ac.uk>
! Copyright (c) 2015 Peter Vitt <peter.vitt2@uni-siegen.de>
! Copyright (c) 2016 Ruth Franklin
!
! Parts of this file were written by Harald Klimach for
! German Research School of Simulation Sciences and University of
! Siegen.
! Parts of this file were written by Peter Vitt for University of
! Siegen.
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

!> This module provides a direct translation of some
!! Lua 5.5.1 C-Interfaces to Fortran 2003 interfaces using the
!! ISO_C_BINDING facilities.
module lua_fif
  use, intrinsic :: iso_c_binding
  use lua_parameters

  implicit none

  integer(c_int), parameter :: FLUAL_ALL_LIBS = ieor(0_c_int, -1_c_int)

  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! Lua API interfaces
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  interface

    subroutine lua_close(L) bind(c, name="lua_close")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
    end subroutine lua_close

    subroutine lua_createtable(L, narr, nrec) bind(c, name="lua_createtable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: narr
      integer(kind=c_int), value :: nrec
    end subroutine lua_createtable

    function lua_getglobal(L, k) bind(c, name="lua_getglobal")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: k
      integer(kind=c_int) :: lua_getglobal
    end function lua_getglobal

    function lua_getfield(L, index, k) bind(c, name="lua_getfield")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      character(kind=c_char), dimension(*) :: k
      integer(kind=c_int) :: lua_getfield
    end function lua_getfield

    function lua_gettable(L, index) bind(c, name="lua_gettable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_gettable
    end function lua_gettable

    function lua_gettop(L) bind(c, name="lua_gettop")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_gettop
    end function lua_gettop

    function lua_isNumber(L, index) bind(c, name="lua_isnumber")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_isnumber
    end function lua_isnumber

    function lua_isString(L, index) bind(c, name="lua_isstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_isString
    end function lua_isString

    function lua_next(L, index) bind(c, name="lua_next")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_next
    end function lua_next

    function lua_pcallk(L, nargs, nresults, errfunc, ctx, k) bind(c, name="lua_pcallk")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_kcontext
      type(c_ptr), value :: L
      integer(kind=c_int), value :: nargs
      integer(kind=c_int), value :: nresults
      integer(kind=c_int), value :: errfunc
      integer(kind=lua_kcontext), value :: ctx
      type(c_funptr), value :: k
      integer(kind=c_int) :: lua_pcallk
    end function lua_pcallk

    subroutine lua_pushinteger(L, n) bind(c, name="lua_pushinteger")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=lua_int), value :: n
    end subroutine lua_pushinteger

    subroutine lua_pushboolean(L, n) bind(c, name="lua_pushboolean")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: n
    end subroutine lua_pushboolean

    subroutine lua_pushnil(L) bind(c, name="lua_pushnil")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
    end subroutine lua_pushnil

    subroutine lua_pushnumber(L, n) bind(c, name="lua_pushnumber")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      real(kind=c_double), value :: n
    end subroutine lua_pushnumber

    function lua_pushlstring(L, s, len) bind(c, name="lua_pushlstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: s
      integer(kind=c_size_t), value :: len
      type(c_ptr) :: lua_pushlstring
    end function lua_pushlstring

    subroutine lua_pushvalue(L, index) bind(c, name="lua_pushvalue")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
    end subroutine lua_pushvalue

    function lua_rawgeti(L, index, n) bind(c, name="lua_rawgeti")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=lua_int), value :: n
      integer(kind=c_int) :: lua_rawgeti
    end function lua_rawgeti

    subroutine lua_rotate(L, idx, n) bind(c, name="lua_rotate")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int), value :: n
    end subroutine lua_rotate

    subroutine lua_setfield(L, index, k) bind(c, name="lua_setfield")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      character(kind=c_char), dimension(*) :: k
    end subroutine lua_setfield

    subroutine lua_setglobal(L, k) bind(c, name="lua_setglobal")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: k
    end subroutine lua_setglobal

    subroutine lua_settable(L, index) bind(c, name="lua_settable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
    end subroutine lua_settable

    subroutine lua_settop(L, index) bind(c, name="lua_settop")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
    end subroutine lua_settop

    function lua_tolstring(L, index, len) bind(c, name="lua_tolstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_size_t) :: len
      type(c_ptr) :: lua_tolstring
    end function lua_tolstring

    function lua_tonumberx(L, index, isnum) bind(c, name="lua_tonumberx")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_num
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: isnum
      real(kind=lua_num) :: lua_tonumberx
    end function lua_tonumberx

    function lua_toboolean(L, index) bind(c, name="lua_toboolean")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_toboolean
    end function lua_toboolean

    function lua_touserdata(L, index) bind(c, name="lua_touserdata")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      type(c_ptr) :: lua_touserdata
    end function lua_touserdata

    function lua_topointer(L, index) bind(c, name="lua_topointer")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      type(c_ptr) :: lua_topointer
    end function lua_topointer

    function lua_type(L, index) bind(c, name="lua_type")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: index
      integer(kind=c_int) :: lua_type
    end function lua_type

    subroutine lua_pushcclosure(L, c_fn, n) bind(c, name="lua_pushcclosure")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_funptr), value :: c_fn
      integer(c_int), value :: n
    end subroutine lua_pushcclosure

    subroutine lua_pushlightuserdata(L, ptr) bind(c, name="lua_pushlightuserdata")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: ptr
    end subroutine lua_pushlightuserdata

    function lua_getmetatable(L, index) bind(c, name="lua_getmetatable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(c_int), value :: index
      integer(c_int) :: lua_getmetatable
    end function lua_getmetatable

    function lua_absindex(L, idx) bind(c, name="lua_absindex")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: lua_absindex
    end function lua_absindex

    subroutine lua_arith(L, op) bind(c, name="lua_arith")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: op
    end subroutine lua_arith

    function lua_checkstack(L, n) bind(c, name="lua_checkstack")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: n
      integer(kind=c_int) :: lua_checkstack
    end function lua_checkstack

    subroutine lua_closeslot(L, idx) bind(c, name="lua_closeslot")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
    end subroutine lua_closeslot

    function lua_closethread(L, from) bind(c, name="lua_closethread")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: from
      integer(kind=c_int) :: lua_closethread
    end function lua_closethread

    function lua_compare(L, idx1, idx2, op) bind(c, name="lua_compare")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx1
      integer(kind=c_int), value :: idx2
      integer(kind=c_int), value :: op
      integer(kind=c_int) :: lua_compare
    end function lua_compare

    subroutine lua_concat(L, n) bind(c, name="lua_concat")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: n
    end subroutine lua_concat

    subroutine lua_copy(L, fromidx, toidx) bind(c, name="lua_copy")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: fromidx
      integer(kind=c_int), value :: toidx
    end subroutine lua_copy

    function lua_error(L) bind(c, name="lua_error")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_error
    end function lua_error

    function lua_gethookcount(L) bind(c, name="lua_gethookcount")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_gethookcount
    end function lua_gethookcount

    function lua_gethookmask(L) bind(c, name="lua_gethookmask")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_gethookmask
    end function lua_gethookmask

    function lua_geti(L, idx, n) bind(c, name="lua_geti")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=lua_int), value :: n
      integer(kind=c_int) :: lua_geti
    end function lua_geti

    function lua_getiuservalue(L, idx, n) bind(c, name="lua_getiuservalue")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int), value :: n
      integer(kind=c_int) :: lua_getiuservalue
    end function lua_getiuservalue

    function lua_getupvalue(L, funcindex, n) bind(c, name="lua_getupvalue")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: funcindex
      integer(kind=c_int), value :: n
      type(c_ptr) :: lua_getupvalue
    end function lua_getupvalue

    function lua_iscfunction(L, idx) bind(c, name="lua_iscfunction")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: lua_iscfunction
    end function lua_iscfunction

    function lua_isinteger(L, idx) bind(c, name="lua_isinteger")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: lua_isinteger
    end function lua_isinteger

    function lua_isuserdata(L, idx) bind(c, name="lua_isuserdata")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: lua_isuserdata
    end function lua_isuserdata

    function lua_isyieldable(L) bind(c, name="lua_isyieldable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_isyieldable
    end function lua_isyieldable

    subroutine lua_len(L, idx) bind(c, name="lua_len")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
    end subroutine lua_len

    function lua_newstate(f, ud, seed) bind(c, name="lua_newstate")
      use, intrinsic :: iso_c_binding
      type(c_funptr), value :: f
      type(c_ptr), value :: ud
      integer(kind=c_int), value :: seed
      type(c_ptr) :: lua_newstate
    end function lua_newstate

    function lua_newthread(L) bind(c, name="lua_newthread")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr) :: lua_newthread
    end function lua_newthread

    function lua_newuserdatauv(L, sz, nuvalue) &
      &          bind(c, name="lua_newuserdatauv")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_size_t), value :: sz
      integer(kind=c_int), value :: nuvalue
      type(c_ptr) :: lua_newuserdatauv
    end function lua_newuserdatauv

    function lua_numbertocstring(L, idx, buff) &
      &          bind(c, name="lua_numbertocstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      character(kind=c_char), dimension(*) :: buff
      integer(kind=c_int) :: lua_numbertocstring
    end function lua_numbertocstring

    function lua_pushstring(L, s) bind(c, name="lua_pushstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: s
      type(c_ptr) :: lua_pushstring
    end function lua_pushstring

    !> Variant of lua_pushstring that can pass c_ptr, include C_NULL_PTR to push nil.
    function lua_pushstring_ptr(L, s) bind(c, name="lua_pushstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: s
      type(c_ptr) :: lua_pushstring_ptr
    end function lua_pushstring_ptr

    function lua_pushthread(L) bind(c, name="lua_pushthread")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_pushthread
    end function lua_pushthread

    function lua_rawequal(L, idx1, idx2) bind(c, name="lua_rawequal")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx1
      integer(kind=c_int), value :: idx2
      integer(kind=c_int) :: lua_rawequal
    end function lua_rawequal

    function lua_rawget(L, idx) bind(c, name="lua_rawget")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: lua_rawget
    end function lua_rawget

    function lua_rawgetp(L, idx, p) bind(c, name="lua_rawgetp")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      type(c_ptr), value :: p
      integer(kind=c_int) :: lua_rawgetp
    end function lua_rawgetp

    function lua_rawlen(L, idx) bind(c, name="lua_rawlen")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=lua_int) :: lua_rawlen
    end function lua_rawlen

    subroutine lua_rawset(L, idx) bind(c, name="lua_rawset")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
    end subroutine lua_rawset

    subroutine lua_rawseti(L, idx, n) bind(c, name="lua_rawseti")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=lua_int), value :: n
    end subroutine lua_rawseti

    subroutine lua_rawsetp(L, idx, p) bind(c, name="lua_rawsetp")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      type(c_ptr), value :: p
    end subroutine lua_rawsetp

    subroutine lua_setallocf(L, f, ud) bind(c, name="lua_setallocf")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_funptr), value :: f
      type(c_ptr), value :: ud
    end subroutine lua_setallocf

    subroutine lua_seti(L, idx, n) bind(c, name="lua_seti")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=lua_int), value :: n
    end subroutine lua_seti

    function lua_setiuservalue(L, idx, n) bind(c, name="lua_setiuservalue")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int), value :: n
      integer(kind=c_int) :: lua_setiuservalue
    end function lua_setiuservalue

    function lua_setmetatable(L, objindex) bind(c, name="lua_setmetatable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: objindex
      integer(kind=c_int) :: lua_setmetatable
    end function lua_setmetatable

    function lua_setupvalue(L, funcindex, n) bind(c, name="lua_setupvalue")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: funcindex
      integer(kind=c_int), value :: n
      type(c_ptr) :: lua_setupvalue
    end function lua_setupvalue

    function lua_status(L) bind(c, name="lua_status")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: lua_status
    end function lua_status

    function lua_stringtonumber(L, s) bind(c, name="lua_stringtonumber")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: s
      integer(kind=c_size_t) :: lua_stringtonumber
    end function lua_stringtonumber

    function lua_tocfunction(L, idx) bind(c, name="lua_tocfunction")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      type(c_funptr) :: lua_tocfunction
    end function lua_tocfunction

    subroutine lua_toclose(L, idx) bind(c, name="lua_toclose")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
    end subroutine lua_toclose

    function lua_tointegerx(L, idx, isnum) bind(c, name="lua_tointegerx")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_int) :: isnum
      integer(kind=lua_int) :: lua_tointegerx
    end function lua_tointegerx

    function lua_tothread(L, idx) bind(c, name="lua_tothread")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      type(c_ptr) :: lua_tothread
    end function lua_tothread

    function lua_typename(L, tp) bind(c, name="lua_typename")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: tp
      type(c_ptr) :: lua_typename
    end function lua_typename

    function lua_upvalueid(L, fidx, n) bind(c, name="lua_upvalueid")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: fidx
      integer(kind=c_int), value :: n
      type(c_ptr) :: lua_upvalueid
    end function lua_upvalueid

    subroutine lua_upvaluejoin(L, fidx1, n1, fidx2, n2) &
      &          bind(c, name="lua_upvaluejoin")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: fidx1
      integer(kind=c_int), value :: n1
      integer(kind=c_int), value :: fidx2
      integer(kind=c_int), value :: n2
    end subroutine lua_upvaluejoin

    function lua_version(L) bind(c, name="lua_version")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_num
      type(c_ptr), value :: L
      real(kind=lua_num) :: lua_version
    end function lua_version

    subroutine lua_warning(L, msg, tocont) bind(c, name="lua_warning")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: msg
      integer(kind=c_int), value :: tocont
    end subroutine lua_warning

    subroutine lua_xmove(from, to, n) bind(c, name="lua_xmove")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: from
      type(c_ptr), value :: to
      integer(kind=c_int), value :: n
    end subroutine lua_xmove

  end interface
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !



  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! Lua auxiliary library interfaces
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  interface

    subroutine luaL_openselectedlibs(L, load, preload) &
      &          bind(c, name="luaL_openselectedlibs")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(c_int), value :: load
      integer(c_int), value :: preload
    end subroutine luaL_openselectedlibs

    function luaL_newstate() bind(c, name="luaL_newstate")
      use, intrinsic :: iso_c_binding
      type(c_ptr) :: luaL_newstate
    end function luaL_newstate

    function luaL_loadfilex(L, filename, mode) bind(c, name="luaL_loadfilex")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: filename
      character(kind=c_char), dimension(*) :: mode
      integer(kind=c_int) :: luaL_loadfilex
    end function luaL_loadfilex

    !> Variant of luaL_loadfilex that can pass NULL for filename or mode.
    function luaL_loadfilex_ptr(L, filename, mode) &
      &          bind(c, name="luaL_loadfilex")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: filename
      type(c_ptr), value :: mode
      integer(kind=c_int) :: luaL_loadfilex_ptr
    end function luaL_loadfilex_ptr

    function luaL_loadbufferx(L, buff, sz, name, mode) bind(c, name="luaL_loadbufferx")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: buff
      integer(kind=c_size_t), value :: sz
      character(kind=c_char), dimension(*) :: name
      character(kind=c_char), dimension(*) :: mode
      integer(kind=c_int) :: luaL_loadbufferx
    end function luaL_loadbufferx

    !> Variant of luaL_loadbufferx that can pass NULL for name or mode.
    function luaL_loadbufferx_ptr(L, buff, sz, name, mode) &
      &          bind(c, name="luaL_loadbufferx")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: buff
      integer(kind=c_size_t), value :: sz
      type(c_ptr), value :: name
      type(c_ptr), value :: mode
      integer(kind=c_int) :: luaL_loadbufferx_ptr
    end function luaL_loadbufferx_ptr

    function luaL_loadstring(L, string) bind(c, name="luaL_loadstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: string
      integer(kind=c_int) :: luaL_loadstring
    end function luaL_loadstring

    subroutine luaL_setmetatable(L, tname) bind(c, name="luaL_setmetatable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: tname
    end subroutine luaL_setmetatable

    function luaL_newmetatable(L, tname) bind(c, name="luaL_newmetatable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: tname
      integer(kind=c_int) :: luaL_newmetatable
    end function luaL_newmetatable

    function luaL_ref(L, t) bind(c, name="luaL_ref")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: t
      integer(kind=c_int) :: luaL_ref
    end function luaL_ref

    function luaL_alloc(ud, ptr, osize, nsize) bind(c, name="luaL_alloc")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: ud
      type(c_ptr), value :: ptr
      integer(kind=c_size_t), value :: osize
      integer(kind=c_size_t), value :: nsize
      type(c_ptr) :: luaL_alloc
    end function luaL_alloc

    function luaL_argerror(L, arg, extramsg) bind(c, name="luaL_argerror")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      character(kind=c_char), dimension(*) :: extramsg
      integer(kind=c_int) :: luaL_argerror
    end function luaL_argerror

    function luaL_callmeta(L, obj, e) bind(c, name="luaL_callmeta")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: obj
      character(kind=c_char), dimension(*) :: e
      integer(kind=c_int) :: luaL_callmeta
    end function luaL_callmeta

    subroutine luaL_checkany(L, arg) bind(c, name="luaL_checkany")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
    end subroutine luaL_checkany

    function luaL_checkinteger(L, arg) bind(c, name="luaL_checkinteger")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      integer(kind=lua_int) :: luaL_checkinteger
    end function luaL_checkinteger

    function luaL_checklstring(L, arg, length) bind(c, name="luaL_checklstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      integer(kind=c_size_t) :: length
      type(c_ptr) :: luaL_checklstring
    end function luaL_checklstring

    function luaL_checknumber(L, arg) bind(c, name="luaL_checknumber")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_num
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      real(kind=lua_num) :: luaL_checknumber
    end function luaL_checknumber

    subroutine luaL_checkstack(L, sz, msg) bind(c, name="luaL_checkstack")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: sz
      character(kind=c_char), dimension(*) :: msg
    end subroutine luaL_checkstack

    !> Variant of luaL_checkstack that can pass c_ptr, include C_NULL_PTR
    !! for msg.
    subroutine luaL_checkstack_ptr(L, sz, msg) bind(c, name="luaL_checkstack")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: sz
      type(c_ptr), value :: msg
    end subroutine luaL_checkstack_ptr

    subroutine luaL_checktype(L, arg, t) bind(c, name="luaL_checktype")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      integer(kind=c_int), value :: t
    end subroutine luaL_checktype

    function luaL_checkudata(L, ud, tname) bind(c, name="luaL_checkudata")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: ud
      character(kind=c_char), dimension(*) :: tname
      type(c_ptr) :: luaL_checkudata
    end function luaL_checkudata

    subroutine luaL_checkversion_(L, ver, sz) bind(c, name="luaL_checkversion_")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_num
      type(c_ptr), value :: L
      real(kind=lua_num), value :: ver
      integer(kind=c_size_t), value :: sz
    end subroutine luaL_checkversion_

    function luaL_execresult(L, stat) bind(c, name="luaL_execresult")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: stat
      integer(kind=c_int) :: luaL_execresult
    end function luaL_execresult

    function luaL_fileresult(L, stat, fname) bind(c, name="luaL_fileresult")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: stat
      character(kind=c_char), dimension(*) :: fname
      integer(kind=c_int) :: luaL_fileresult
    end function luaL_fileresult

    !> Variant of luaL_fileresult that can pass c_ptr, including C_NULL_PTR for
    !! fname.
    function luaL_fileresult_ptr(L, stat, fname) &
      &        bind(c, name="luaL_fileresult")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: stat
      type(c_ptr), value :: fname
      integer(kind=c_int) :: luaL_fileresult_ptr
    end function luaL_fileresult_ptr

    function luaL_getmetafield(L, obj, e) bind(c, name="luaL_getmetafield")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: obj
      character(kind=c_char), dimension(*) :: e
      integer(kind=c_int) :: luaL_getmetafield
    end function luaL_getmetafield

    function luaL_getsubtable(L, idx, fname) bind(c, name="luaL_getsubtable")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      character(kind=c_char), dimension(*) :: fname
      integer(kind=c_int) :: luaL_getsubtable
    end function luaL_getsubtable

    function luaL_gsub(L, s, p, r) bind(c, name="luaL_gsub")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      character(kind=c_char), dimension(*) :: s
      character(kind=c_char), dimension(*) :: p
      character(kind=c_char), dimension(*) :: r
      type(c_ptr) :: luaL_gsub
    end function luaL_gsub

    function luaL_len(L, idx) bind(c, name="luaL_len")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=lua_int) :: luaL_len
    end function luaL_len

    function luaL_makeseed(L) bind(c, name="luaL_makeseed")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaL_makeseed
    end function luaL_makeseed

    function luaL_optinteger(L, arg, def) bind(c, name="luaL_optinteger")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_int
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      integer(kind=lua_int), value :: def
      integer(kind=lua_int) :: luaL_optinteger
    end function luaL_optinteger

    function luaL_optnumber(L, arg, def) bind(c, name="luaL_optnumber")
      use, intrinsic :: iso_c_binding
      use lua_parameters, only: lua_num
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      real(kind=lua_num), value :: def
      real(kind=lua_num) :: luaL_optnumber
    end function luaL_optnumber

    function luaL_testudata(L, ud, tname) bind(c, name="luaL_testudata")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: ud
      character(kind=c_char), dimension(*) :: tname
      type(c_ptr) :: luaL_testudata
    end function luaL_testudata

    function luaL_tolstring(L, idx, len) bind(c, name="luaL_tolstring")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: idx
      integer(kind=c_size_t) :: len
      type(c_ptr) :: luaL_tolstring
    end function luaL_tolstring

    subroutine luaL_traceback(L, L1, msg, level) bind(c, name="luaL_traceback")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: L1
      character(kind=c_char), dimension(*) :: msg
      integer(kind=c_int), value :: level
    end subroutine luaL_traceback

    !> Variant of luaL_traceback that can pass c_ptr, including C_NULL_PTR for
    !! msg.
    subroutine luaL_traceback_ptr(L, L1, msg, level) &
      &          bind(c, name="luaL_traceback")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      type(c_ptr), value :: L1
      type(c_ptr), value :: msg
      integer(kind=c_int), value :: level
    end subroutine luaL_traceback_ptr

    function luaL_typeerror(L, arg, tname) bind(c, name="luaL_typeerror")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: arg
      character(kind=c_char), dimension(*) :: tname
      integer(kind=c_int) :: luaL_typeerror
    end function luaL_typeerror

    subroutine luaL_unref(L, t, ref) bind(c, name="luaL_unref")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: t
      integer(kind=c_int), value :: ref
    end subroutine luaL_unref

    subroutine luaL_where(L, lvl) bind(c, name="luaL_where")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int), value :: lvl
    end subroutine luaL_where

  end interface
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !



  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! Lua standard library opening interfaces
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  interface

    function luaopen_base(L) bind(c, name="luaopen_base")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_base
    end function luaopen_base

    function luaopen_package(L) bind(c, name="luaopen_package")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_package
    end function luaopen_package

    function luaopen_coroutine(L) bind(c, name="luaopen_coroutine")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_coroutine
    end function luaopen_coroutine

    function luaopen_debug(L) bind(c, name="luaopen_debug")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_debug
    end function luaopen_debug

    function luaopen_io(L) bind(c, name="luaopen_io")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_io
    end function luaopen_io

    function luaopen_math(L) bind(c, name="luaopen_math")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_math
    end function luaopen_math

    function luaopen_os(L) bind(c, name="luaopen_os")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_os
    end function luaopen_os

    function luaopen_string(L) bind(c, name="luaopen_string")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_string
    end function luaopen_string

    function luaopen_table(L) bind(c, name="luaopen_table")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_table
    end function luaopen_table

    function luaopen_utf8(L) bind(c, name="luaopen_utf8")
      use, intrinsic :: iso_c_binding
      type(c_ptr), value :: L
      integer(kind=c_int) :: luaopen_utf8
    end function luaopen_utf8

  end interface
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !
  ! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! !

end module lua_fif
