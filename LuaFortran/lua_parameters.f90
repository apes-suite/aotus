! Copyright (c) 2011-2012, 2016, 2026 Harald Klimach <harald@klimachs.de>
! Copyright (c) 2012 Kannan Masilamani <k.masilamani@grs-sim.de>
! Copyright (c) 2013 James Spencer <j.spencer@imperial.ac.uk>
!
! Parts of this file were written by Harald Klimach for
! German Research School of Simulation Sciences and University of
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

!> This module provides some parameters defined in the
!! Lua header files that are needed in the wrapper
!! functions for the Fortran interface.
!!
!! Lua_int and Lua_num are system dependent, and you
!! might need to adapt them on your system.
!! The type constants have to be consistent with the
!! Lua header definition, and thus should be checked
!! after version upgrades of the Lua library.
module lua_parameters
  use, intrinsic :: iso_c_binding

  implicit none

  ! System dependent, might need to be adapted:
  integer, parameter :: lua_int      = c_long_long
  integer, parameter :: lua_num      = c_double
  integer, parameter :: lua_kcontext = c_intptr_t

  ! General Lua constants (see lua.h)
  integer(kind=c_int), parameter :: LUA_VERSION_MAJOR_N     = 5
  integer(kind=c_int), parameter :: LUA_VERSION_MINOR_N     = 5
  integer(kind=c_int), parameter :: LUA_VERSION_RELEASE_N   = 1
  integer(kind=c_int), parameter :: LUA_VERSION_NUM         = 505
  integer(kind=c_int), parameter :: LUA_VERSION_RELEASE_NUM = 50501
  integer(kind=c_size_t), parameter :: LUAL_NUMSIZES            &
    &  = 16_c_size_t * int(storage_size(0_lua_int)/8, c_size_t) &
    &    + int(storage_size(0.0_lua_num)/8, c_size_t)

  integer(kind=c_int), parameter :: LUA_TNONE               = -1
  integer(kind=c_int), parameter :: LUA_TNIL                =  0
  integer(kind=c_int), parameter :: LUA_TBOOLEAN            =  1
  integer(kind=c_int), parameter :: LUA_TLIGHTUSERDATA      =  2
  integer(kind=c_int), parameter :: LUA_TNUMBER             =  3
  integer(kind=c_int), parameter :: LUA_TSTRING             =  4
  integer(kind=c_int), parameter :: LUA_TTABLE              =  5
  integer(kind=c_int), parameter :: LUA_TFUNCTION           =  6
  integer(kind=c_int), parameter :: LUA_TUSERDATA           =  7
  integer(kind=c_int), parameter :: LUA_TTHREAD             =  8
  integer(kind=c_int), parameter :: LUA_NUMTYPES            =  9
  integer(kind=c_int), parameter :: LUA_MINSTACK            = 20

  integer(kind=c_int), parameter :: LUA_MULTRET             = -1

  integer(kind=c_int), parameter :: LUA_OK                  = 0
  integer(kind=c_int), parameter :: LUA_YIELD               = 1
  integer(kind=c_int), parameter :: LUA_ERRRUN              = 2
  integer(kind=c_int), parameter :: LUA_ERRSYNTAX           = 3
  integer(kind=c_int), parameter :: LUA_ERRMEM              = 4
  integer(kind=c_int), parameter :: LUA_ERRERR              = 5

  integer(kind=c_int), parameter :: LUA_RIDX_GLOBALS        = 2
  integer(kind=c_int), parameter :: LUA_RIDX_MAINTHREAD     = 3
  integer(kind=c_int), parameter :: LUA_RIDX_LAST           = 3

  ! Arithmetic and comparison operations (see lua.h)
  integer(kind=c_int), parameter :: LUA_OPADD  =  0
  integer(kind=c_int), parameter :: LUA_OPSUB  =  1
  integer(kind=c_int), parameter :: LUA_OPMUL  =  2
  integer(kind=c_int), parameter :: LUA_OPMOD  =  3
  integer(kind=c_int), parameter :: LUA_OPPOW  =  4
  integer(kind=c_int), parameter :: LUA_OPDIV  =  5
  integer(kind=c_int), parameter :: LUA_OPIDIV =  6
  integer(kind=c_int), parameter :: LUA_OPBAND =  7
  integer(kind=c_int), parameter :: LUA_OPBOR  =  8
  integer(kind=c_int), parameter :: LUA_OPBXOR =  9
  integer(kind=c_int), parameter :: LUA_OPSHL  = 10
  integer(kind=c_int), parameter :: LUA_OPSHR  = 11
  integer(kind=c_int), parameter :: LUA_OPUNM  = 12
  integer(kind=c_int), parameter :: LUA_OPBNOT = 13

  integer(kind=c_int), parameter :: LUA_OPEQ   = 0
  integer(kind=c_int), parameter :: LUA_OPLT   = 1
  integer(kind=c_int), parameter :: LUA_OPLE   = 2

  ! Garbage-collection options (see lua.h)
  integer(kind=c_int), parameter :: LUA_GCSTOP      = 0
  integer(kind=c_int), parameter :: LUA_GCRESTART   = 1
  integer(kind=c_int), parameter :: LUA_GCCOLLECT   = 2
  integer(kind=c_int), parameter :: LUA_GCCOUNT     = 3
  integer(kind=c_int), parameter :: LUA_GCCOUNTB    = 4
  integer(kind=c_int), parameter :: LUA_GCSTEP      = 5
  integer(kind=c_int), parameter :: LUA_GCISRUNNING = 6
  integer(kind=c_int), parameter :: LUA_GCGEN       = 7
  integer(kind=c_int), parameter :: LUA_GCINC       = 8
  integer(kind=c_int), parameter :: LUA_GCPARAM     = 9

  ! Garbage-collection parameters (see lua.h)
  integer(kind=c_int), parameter :: LUA_GCPMINORMUL   = 0
  integer(kind=c_int), parameter :: LUA_GCPMAJORMINOR = 1
  integer(kind=c_int), parameter :: LUA_GCPMINORMAJOR = 2
  integer(kind=c_int), parameter :: LUA_GCPPAUSE      = 3
  integer(kind=c_int), parameter :: LUA_GCPSTEPMUL    = 4
  integer(kind=c_int), parameter :: LUA_GCPSTEPSIZE   = 5
  integer(kind=c_int), parameter :: LUA_GCPN          = 6

  integer(kind=c_int), parameter :: LUA_N2SBUFFSZ     = 64

  ! Debug hook events and masks (see lua.h)
  integer(kind=c_int), parameter :: LUA_HOOKCALL     = 0
  integer(kind=c_int), parameter :: LUA_HOOKRET      = 1
  integer(kind=c_int), parameter :: LUA_HOOKLINE     = 2
  integer(kind=c_int), parameter :: LUA_HOOKCOUNT    = 3
  integer(kind=c_int), parameter :: LUA_HOOKTAILCALL = 4

  integer(kind=c_int), parameter :: LUA_MASKCALL     = 1
  integer(kind=c_int), parameter :: LUA_MASKRET      = 2
  integer(kind=c_int), parameter :: LUA_MASKLINE     = 4
  integer(kind=c_int), parameter :: LUA_MASKCOUNT    = 8

  integer(kind=c_int), parameter :: LUA_REGISTRYINDEX &
    &  = -(ishft(huge(0_c_int), -1) + 1000_c_int)

  ! Constants from luaconf.h
  integer(kind=c_int), parameter :: LUA_IDSIZE     = 60
  integer(kind=c_int), parameter :: LUAL_BUFFERSIZE          &
    &  = 16_c_int * int(storage_size(0_c_intptr_t)/8, c_int) &
    &    * int(storage_size(0.0_lua_num)/8, c_int)

  ! Auxiliary library constants (see lauxlib.h)
  integer(kind=c_int), parameter :: LUA_ERRFILE    = LUA_ERRERR + 1_c_int
  integer(kind=c_int), parameter :: LUA_NOREF      = -2
  integer(kind=c_int), parameter :: LUA_REFNIL     = -1

  character(len=*), parameter :: LUA_GNAME         = "_G"
  character(len=*), parameter :: LUA_LOADED_TABLE  = "_LOADED"
  character(len=*), parameter :: LUA_PRELOAD_TABLE = "_PRELOAD"

  ! Standard library selection bits (see lualib.h)
  integer(kind=c_int), parameter :: LUA_GLIBK     =   1
  integer(kind=c_int), parameter :: LUA_LOADLIBK  =   2
  integer(kind=c_int), parameter :: LUA_COLIBK    =   4
  integer(kind=c_int), parameter :: LUA_DBLIBK    =   8
  integer(kind=c_int), parameter :: LUA_IOLIBK    =  16
  integer(kind=c_int), parameter :: LUA_MATHLIBK  =  32
  integer(kind=c_int), parameter :: LUA_OSLIBK    =  64
  integer(kind=c_int), parameter :: LUA_STRLIBK   = 128
  integer(kind=c_int), parameter :: LUA_TABLIBK   = 256
  integer(kind=c_int), parameter :: LUA_UTF8LIBK  = 512

end module lua_parameters
