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

!> Unit tests for the currently bound Lua 5.5.1 C interface (lua_fif).
program lua_fif_test
  use, intrinsic :: iso_c_binding
  use lua_fif
  use lua_parameters

  implicit none

  interface
    !> Function to hand over to Lua for callbacks
    function lua_fif_test_cfunc(L) bind(c, name="lua_fif_test_cfunc") &
      &                            result(nresults)
      import :: c_ptr, c_int
      type(c_ptr), value :: L
      integer(c_int) :: nresults
    end function lua_fif_test_cfunc
  end interface

  type(c_ptr) :: L
  type(c_ptr) :: ptr
  type(c_ptr) :: ptr2
  type(c_ptr) :: ptr3
  integer :: failures = 0
  integer :: tabidx
  integer :: count
  integer :: n
  integer(c_int) :: res
  integer(c_int) :: isnum
  integer(c_int) :: ref
  integer(c_int), target :: dummy_target = 0_c_int
  integer(c_size_t) :: slen
  real(c_double) :: num
  character(len=64) :: source
  character(len=64) :: chunkname
  character(len=64) :: fmode
  character(kind=c_char), target :: cbuff(64)
  character(kind=c_char), target :: cname(64)

  ! -------------------------------------------------------------------------
  ! State creation and selected library opening
  ! -------------------------------------------------------------------------
  L = luaL_newstate()
  call check(c_associated(L), 'luaL_newstate returns a state')
  call check(lua_gettop(L) == 0_c_int, 'initial stack is empty')

  call luaL_openselectedlibs(L, LUA_GLIBK, 0_c_int)
  res = lua_getglobal(L, 'assert' // c_null_char)
  call check(res == LUA_TFUNCTION, 'base library is available')
  call lua_settop(L, 0_c_int)

  res = lua_getglobal(L, 'math' // c_null_char)
  call check(res == LUA_TNIL, 'unselected math library is not loaded')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Stack, type, push and conversion functions
  ! -------------------------------------------------------------------------
  call lua_pushnil(L)
  call check(lua_type(L, -1_c_int) == LUA_TNIL, 'lua_pushnil type')
  call check(lua_toboolean(L, -1_c_int) == 0_c_int, 'nil is false')

  call lua_pushboolean(L, 0_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TBOOLEAN, 'pushboolean false type')
  call check(lua_toboolean(L, -1_c_int) == 0_c_int, 'pushboolean false value')
  call lua_pushboolean(L, 1_c_int)
  call check(lua_toboolean(L, -1_c_int) == 1_c_int, 'pushboolean true value')
  call check(lua_gettop(L) == 3_c_int, 'stack height after pushes')

  call lua_pushinteger(L, 123_lua_int)
  call check(lua_type(L, -1_c_int) == LUA_TNUMBER, 'pushinteger type')
  call check(lua_isnumber(L, -1_c_int) == 1_c_int, 'pushinteger isnumber')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int, 'tonumberx conversion flag')
  call check(num == 123.0_c_double, 'tonumberx integer value')

  call lua_pushinteger(L, 5000000000_lua_int)
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int, 'large lua_Integer conversion flag')
  call check(num == 5000000000.0_c_double, 'large lua_Integer value')

  call lua_pushnumber(L, 3.25_c_double)
  call check(lua_isnumber(L, -1_c_int) == 1_c_int, 'pushnumber isnumber')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int, 'tonumberx number flag')
  call check(num == 3.25_c_double, 'tonumberx number value')

  ptr = lua_pushlstring(L, 'hello' // c_null_char, 5_c_size_t)
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, 'pushlstring type')
  call check(lua_isString(L, -1_c_int) == 1_c_int, 'isstring on string')
  ptr = lua_tolstring(L, -1_c_int, slen)
  call check(c_associated(ptr), 'tolstring returns pointer')
  call check(int(slen) == 5, 'tolstring length')
  call check_lstring(L, -1_c_int, 'hello', 'tolstring content')
  call check(lua_isnumber(L, -1_c_int) == 0_c_int, 'isnumber on text')

  ptr = lua_pushlstring(L, '123' // c_null_char, 3_c_size_t)
  call check(lua_isnumber(L, -1_c_int) == 1_c_int, 'isnumber on numeric string')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int, 'numeric string conversion flag')
  call check(num == 123.0_c_double, 'numeric string value')

  ptr = lua_pushlstring(L, 'abc' // c_null_char, 3_c_size_t)
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 0_c_int, 'non-numeric string conversion flag')
  call lua_settop(L, 0_c_int)

  ! Stack movement: pushvalue, rotate, settop
  call lua_pushinteger(L, 10_lua_int)
  call lua_pushinteger(L, 20_lua_int)
  call lua_pushinteger(L, 30_lua_int)
  call lua_pushvalue(L, -2_c_int)
  call check(lua_gettop(L) == 4_c_int, 'pushvalue grows stack')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 20.0_c_double, 'pushvalue duplicates selected value')
  call lua_settop(L, 3_c_int)
  call lua_rotate(L, -3_c_int, 1_c_int)
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 20.0_c_double, 'rotate moves top down in segment')
  num = lua_tonumberx(L, -2_c_int, isnum)
  call check(num == 10.0_c_double, 'rotate preserves order')
  num = lua_tonumberx(L, -3_c_int, isnum)
  call check(num == 30.0_c_double, 'rotate moves last to bottom')
  call lua_settop(L, 2_c_int)
  call check(lua_gettop(L) == 2_c_int, 'settop positive')
  call lua_settop(L, -2_c_int)
  call check(lua_gettop(L) == 1_c_int, 'settop negative')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Global and table access
  ! -------------------------------------------------------------------------
  call lua_pushinteger(L, 42_lua_int)
  call lua_setglobal(L, 'answer' // c_null_char)
  call check(lua_gettop(L) == 0_c_int, 'setglobal pops value')
  res = lua_getglobal(L, 'answer' // c_null_char)
  call check(res == LUA_TNUMBER, 'getglobal type')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 42.0_c_double, 'getglobal value')

  call lua_createtable(L, 0_c_int, 0_c_int)
  tabidx = int(lua_gettop(L))
  call check(lua_type(L, int(tabidx, c_int)) == LUA_TTABLE, &
    &        'createtable type'                             )

  call lua_pushinteger(L, 7_lua_int)
  call lua_setfield(L, int(tabidx, c_int), 'field' // c_null_char)
  res = lua_getfield(L, int(tabidx, c_int), 'field' // c_null_char)
  call check(res == LUA_TNUMBER, 'setfield/getfield type')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 7.0_c_double, 'setfield/getfield value')
  call lua_settop(L, int(tabidx, c_int))

  ptr = lua_pushlstring(L, 'key' // c_null_char, 3_c_size_t)
  call lua_pushinteger(L, 8_lua_int)
  call lua_settable(L, int(tabidx, c_int))
  ptr = lua_pushlstring(L, 'key' // c_null_char, 3_c_size_t)
  res = lua_gettable(L, int(tabidx, c_int))
  call check(res == LUA_TNUMBER, 'settable/gettable type')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 8.0_c_double, 'settable/gettable value')
  call lua_settop(L, int(tabidx, c_int))

  call lua_pushinteger(L, 1_lua_int)
  call lua_pushinteger(L, 9_lua_int)
  call lua_settable(L, int(tabidx, c_int))
  res = lua_rawgeti(L, int(tabidx, c_int), 1_lua_int)
  call check(res == LUA_TNUMBER, 'rawgeti type')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 9.0_c_double, 'rawgeti value')
  call lua_settop(L, int(tabidx, c_int))
  res = lua_rawgeti(L, int(tabidx, c_int), 2_lua_int)
  call check(res == LUA_TNIL, 'rawgeti missing key')
  call lua_settop(L, int(tabidx, c_int))

  call lua_pushnil(L)
  count = 0
  do while (lua_next(L, int(tabidx, c_int)) /= 0_c_int)
    count = count + 1
    call lua_settop(L, -2_c_int)
  end do
  call check(count == 3, 'next iterates over all table entries')
  call check(lua_gettop(L) == int(tabidx, c_int), 'next leaves table on stack')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Metatables
  ! -------------------------------------------------------------------------
  res = luaL_newmetatable(L, 'lua_fif_test_mt' // c_null_char)
  call check(res == 1_c_int, 'newmetatable creates new metatable')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'newmetatable pushes table')
  ptr = lua_topointer(L, -1_c_int)
  call check(c_associated(ptr), 'topointer returns associated pointer')
  call lua_settop(L, 0_c_int)

  res = luaL_newmetatable(L, 'lua_fif_test_mt' // c_null_char)
  call check(res == 0_c_int, 'newmetatable finds existing metatable')
  ptr2 = lua_topointer(L, -1_c_int)
  call check(ptr_eq(ptr, ptr2), 'newmetatable returns same metatable')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tabidx = int(lua_gettop(L))
  call luaL_setmetatable(L, 'lua_fif_test_mt' // c_null_char)
  res = lua_getmetatable(L, int(tabidx, c_int))
  call check(res == 1_c_int, 'getmetatable finds metatable')
  ptr2 = lua_topointer(L, -1_c_int)
  call check(ptr_eq(ptr, ptr2), 'getmetatable returns expected metatable')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 1_lua_int)
  res = lua_getmetatable(L, -1_c_int)
  call check(res == 0_c_int, 'getmetatable on plain number')
  call check(lua_gettop(L) == 1_c_int, 'getmetatable keeps stack')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Userdata, light userdata and pointers
  ! -------------------------------------------------------------------------
  ptr = c_loc(dummy_target)
  call lua_pushlightuserdata(L, ptr)
  call check(lua_type(L, -1_c_int) == LUA_TLIGHTUSERDATA, &
    &        'pushlightuserdata type'                     )
  ptr2 = lua_touserdata(L, -1_c_int)
  call check(ptr_eq(ptr, ptr2), 'touserdata returns light userdata pointer')
  ptr3 = lua_topointer(L, -1_c_int)
  call check(ptr_eq(ptr, ptr3), 'topointer returns light userdata pointer')
  call lua_pushinteger(L, 1_lua_int)
  ptr2 = lua_touserdata(L, -1_c_int)
  call check(.not. c_associated(ptr2), 'touserdata on non-userdata is null')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  ptr = lua_topointer(L, 1_c_int)
  call check(c_associated(ptr), 'topointer on table')
  call lua_pushvalue(L, 1_c_int)
  ptr2 = lua_topointer(L, -1_c_int)
  call check(ptr_eq(ptr, ptr2), 'topointer same table equal')
  call lua_createtable(L, 0_c_int, 0_c_int)
  ptr3 = lua_topointer(L, -1_c_int)
  call check(.not. ptr_eq(ptr, ptr3), 'topointer different tables differ')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! C closures and protected calls
  ! -------------------------------------------------------------------------
  call lua_pushcclosure(L, c_funloc(lua_fif_test_cfunc), 0_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TFUNCTION, 'pushcclosure type')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'pcallk C closure status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 77.0_c_double, 'pcallk C closure result')
  call lua_settop(L, 0_c_int)

  res = luaL_loadstring(L, 'return 6*7' // c_null_char)
  call check(res == LUA_OK, 'loadstring status')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'pcallk loaded chunk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 42.0_c_double, 'pcallk loaded chunk result')
  call lua_settop(L, 0_c_int)

  res = luaL_loadstring(L, 'error("boom")' // c_null_char)
  call check(res == LUA_OK, 'loadstring error chunk status')
  res = lua_pcallk(L, 0_c_int, 0_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_ERRRUN, 'pcallk error status')
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, 'pcallk error message')
  call lua_settop(L, 0_c_int)

  res = luaL_loadstring(L, 'return )' // c_null_char)
  call check(res == LUA_ERRSYNTAX, 'loadstring syntax error status')
  call lua_settop(L, 0_c_int)

  source = 'return 10+5'
  chunkname = 'buffer_chunk' // c_null_char
  fmode = 't' // c_null_char
  res = luaL_loadbufferx(L, source, int(len_trim(source), c_size_t), &
    &                    chunkname, fmode                            )
  call check(res == LUA_OK, 'loadbufferx status')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'loadbufferx pcallk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 15.0_c_double, 'loadbufferx result')
  call lua_settop(L, 0_c_int)

  call make_c_buffer('return 9+4', cbuff, n)
  call make_c_buffer('chunk', cname, count)
  res = luaL_loadbufferx_ptr(L, c_loc(cbuff), int(n, c_size_t), &
    &                        c_null_ptr, c_null_ptr             )
  call check(res == LUA_OK, 'loadbufferx_ptr status with null name/mode')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'loadbufferx_ptr pcallk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 13.0_c_double, 'loadbufferx_ptr result')
  call lua_settop(L, 0_c_int)

  res = luaL_loadbufferx_ptr(L, c_loc(cbuff), int(n, c_size_t), &
    &                        c_loc(cname), c_null_ptr           )
  call check(res == LUA_OK, 'loadbufferx_ptr status with null mode')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'loadbufferx_ptr name pcallk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 13.0_c_double, 'loadbufferx_ptr name result')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! File loading variants
  ! -------------------------------------------------------------------------
  open(unit=23, file='lua_fif_test_chunk.lua', action='write', &
    &  status='replace'                                        )
  write(23, '(a)') 'return 21*2'
  close(23)

  source = 'lua_fif_test_chunk.lua' // c_null_char
  res = luaL_loadfilex(L, source, fmode)
  call check(res == LUA_OK, 'loadfilex status')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'loadfilex pcallk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 42.0_c_double, 'loadfilex result')
  call lua_settop(L, 0_c_int)

  call make_c_buffer('lua_fif_test_chunk.lua', cname, count)
  res = luaL_loadfilex_ptr(L, c_loc(cname), c_null_ptr)
  call check(res == LUA_OK, 'loadfilex_ptr status with null mode')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr                                 )
  call check(res == LUA_OK, 'loadfilex_ptr pcallk status')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(num == 42.0_c_double, 'loadfilex_ptr result')
  call lua_settop(L, 0_c_int)

  open(unit=23, file='lua_fif_test_chunk.lua', status='old')
  close(23, status='delete')

  ! -------------------------------------------------------------------------
  ! References in the registry
  ! -------------------------------------------------------------------------
  ptr = lua_pushlstring(L, 'refval' // c_null_char, 6_c_size_t)
  ref = luaL_ref(L, LUA_REGISTRYINDEX)
  call check(ref >= 0_c_int, 'luaL_ref returns non-negative reference')
  call check(lua_gettop(L) == 0_c_int, 'luaL_ref pops referenced value')
  res = lua_rawgeti(L, LUA_REGISTRYINDEX, int(ref, lua_int))
  call check(res == LUA_TSTRING, 'rawgeti registry reference type')
  call check_lstring(L, -1_c_int, 'refval', 'rawgeti registry reference value')
  call lua_settop(L, 0_c_int)

  call lua_pushnil(L)
  ref = luaL_ref(L, LUA_REGISTRYINDEX)
  call check(ref == LUA_REFNIL, 'luaL_ref nil returns LUA_REFNIL')
  call check(lua_gettop(L) == 0_c_int, 'luaL_ref nil pops value')

  call lua_close(L)

  if (failures == 0) then
    write(*,*) 'PASSED'
  else
    write(*,*) 'FAILED: ', failures, ' check(s) failed'
  end if


contains


  subroutine check(condition, message)
    logical, intent(in) :: condition
    character(len=*), intent(in) :: message

    if (.not. condition) then
      failures = failures + 1
      write(*,*) 'FAILED: ', trim(message)
    end if
  end subroutine check


  function ptr_eq(a, b) result(equal)
    type(c_ptr), intent(in) :: a, b
    logical :: equal
    integer(c_intptr_t) :: ia, ib

    ia = transfer(a, 0_c_intptr_t)
    ib = transfer(b, 0_c_intptr_t)
    equal = (ia == ib)
  end function ptr_eq


  subroutine check_lstring(L, index, expected, message)
    type(c_ptr), intent(in) :: L
    integer(c_int), intent(in) :: index
    character(len=*), intent(in) :: expected
    character(len=*), intent(in) :: message

    type(c_ptr) :: sptr
    integer(c_size_t) :: slen
    character, pointer :: chars(:)
    integer :: i
    integer :: nchars
    logical :: same

    sptr = lua_tolstring(L, index, slen)
    same = c_associated(sptr)
    nchars = int(slen)
    if (same) then
      same = (nchars == len(expected))
    end if
    if (same) then
      call c_f_pointer(sptr, chars, [nchars])
      do i = 1, nchars
        if (chars(i) /= expected(i:i)) then
          same = .false.
          exit
        end if
      end do
    end if
    call check(same, message)
  end subroutine check_lstring


  subroutine make_c_buffer(source, buffer, length)
    character(len=*), intent(in) :: source
    character(kind=c_char), intent(out) :: buffer(:)
    integer, intent(out) :: length

    integer :: i

    length = len_trim(source)
    do i = 1, size(buffer)
      buffer(i) = c_null_char
    end do
    do i = 1, length
      buffer(i) = source(i:i)
    end do
    if (length + 1 <= size(buffer)) then
      buffer(length + 1) = c_null_char
    end if
  end subroutine make_c_buffer

end program lua_fif_test


function lua_fif_test_cfunc(L) bind(c, name="lua_fif_test_cfunc") result(nresults)
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int
  use lua_fif, only: lua_pushinteger
  use lua_parameters, only: lua_int

  implicit none

  type(c_ptr), value :: L
  integer(c_int) :: nresults

  call lua_pushinteger(L, 77_lua_int)
  nresults = 1_c_int
end function lua_fif_test_cfunc
