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

!> Unit tests for the Lua interfaces that are directly translatable
!> to Fortran bindings.
program lua_fif_direct_test
  use, intrinsic :: iso_c_binding
  use lua_fif
  use lua_parameters
  use utest_utils_module, only: check, check_cstring, check_lstring, &
    &                           check_summary, ptr_eq, reset_checks

  implicit none

  interface
    function lua_cb_42(L) bind(c, name="lua_cb_42") result(nresults)
      import :: c_ptr, c_int
      type(c_ptr), value :: L
      integer(c_int) :: nresults
    end function lua_cb_42

    function lua_cb_error(L) bind(c, name="lua_cb_error") result(nresults)
      import :: c_ptr, c_int
      type(c_ptr), value :: L
      integer(c_int) :: nresults
    end function lua_cb_error

    function lua_cb_argerror(L) bind(c, name="lua_cb_argerror") &
      &                              result(nresults)
      import :: c_ptr, c_int
      type(c_ptr), value :: L
      integer(c_int) :: nresults
    end function lua_cb_argerror

    function lua_cb_typeerror(L) bind(c, name="lua_cb_typeerror") &
      &                               result(nresults)
      import :: c_ptr, c_int
      type(c_ptr), value :: L
      integer(c_int) :: nresults
    end function lua_cb_typeerror
  end interface

  type(c_ptr) :: L
  type(c_ptr) :: L2
  type(c_ptr) :: thread
  type(c_ptr) :: ptr
  type(c_ptr) :: ptr2
  type(c_funptr) :: f1
  type(c_funptr) :: f2
  type(c_ptr) :: ptarget
  type(c_ptr) :: pgot
  integer(c_int) :: res
  integer(c_int) :: isnum
  integer(c_int) :: tab
  integer(c_int) :: udidx
  integer(c_int) :: ref
  integer(c_int) :: seed
  integer(c_size_t) :: slen
  integer(c_size_t) :: nret
  integer(kind=lua_int) :: ival
  real(kind=lua_num) :: num
  integer, target :: dummy_target = 0
  character(len=256) :: chunk
  character(len=64) :: strbuf
  character(kind=c_char) :: nbuf(LUA_N2SBUFFSZ)

  call reset_checks()

  L = luaL_newstate()
  call check(c_associated(L), 'luaL_newstate')
  call check(lua_status(L) == LUA_OK, 'initial status is LUA_OK')
  call check(lua_version(L) == real(LUA_VERSION_NUM, lua_num), &
    &        'lua_version matches LUA_VERSION_NUM')

  ! -------------------------------------------------------------------------
  ! Standard library openers
  ! -------------------------------------------------------------------------
  res = luaopen_base(L)
  call check(res == 1_c_int, 'luaopen_base result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_base table')
  call lua_settop(L, 0_c_int)

  res = luaopen_package(L)
  call check(res == 1_c_int, 'luaopen_package result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_package table')
  call lua_settop(L, 0_c_int)

  res = luaopen_coroutine(L)
  call check(res == 1_c_int, 'luaopen_coroutine result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_coroutine table')
  call lua_settop(L, 0_c_int)

  res = luaopen_debug(L)
  call check(res == 1_c_int, 'luaopen_debug result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_debug table')
  call lua_settop(L, 0_c_int)

  res = luaopen_io(L)
  call check(res == 1_c_int, 'luaopen_io result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_io table')
  call lua_settop(L, 0_c_int)

  res = luaopen_math(L)
  call check(res == 1_c_int, 'luaopen_math result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_math table')
  call lua_settop(L, 0_c_int)

  res = luaopen_os(L)
  call check(res == 1_c_int, 'luaopen_os result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_os table')
  call lua_settop(L, 0_c_int)

  res = luaopen_string(L)
  call check(res == 1_c_int, 'luaopen_string result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_string table')
  call lua_settop(L, 0_c_int)

  res = luaopen_table(L)
  call check(res == 1_c_int, 'luaopen_table result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_table table')
  call lua_settop(L, 0_c_int)

  res = luaopen_utf8(L)
  call check(res == 1_c_int, 'luaopen_utf8 result count')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'luaopen_utf8 table')
  call lua_settop(L, 0_c_int)

  call luaL_checkversion_(L, real(LUA_VERSION_NUM, lua_num), LUAL_NUMSIZES)
  call check(lua_gettop(L) == 0_c_int, 'luaL_checkversion_ leaves stack')

  ! -------------------------------------------------------------------------
  ! Stack and type helpers
  ! -------------------------------------------------------------------------
  call lua_pushinteger(L, 10_lua_int)
  call lua_pushinteger(L, 20_lua_int)
  call lua_pushinteger(L, 30_lua_int)
  call check(lua_absindex(L, -1_c_int) == 3_c_int, 'absindex -1')
  call check(lua_absindex(L, -3_c_int) == 1_c_int, 'absindex -3')
  call check(lua_absindex(L, 2_c_int) == 2_c_int, 'absindex positive')
  call check(lua_absindex(L, LUA_REGISTRYINDEX) == LUA_REGISTRYINDEX, &
    &        'absindex registry pseudo-index')

  call lua_copy(L, 1_c_int, -1_c_int)
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 10_lua_int, 'lua_copy value')
  call check(lua_tointegerx(L, -2_c_int, isnum) == 20_lua_int, &
    &        'lua_copy leaves lower stack untouched')
  call lua_settop(L, 0_c_int)

  res = lua_checkstack(L, 20_c_int)
  call check(res == 1_c_int, 'lua_checkstack')
  call check(lua_gettop(L) == 0_c_int, 'checkstack leaves stack')

  call lua_pushinteger(L, 1_lua_int)
  call check(lua_isinteger(L, -1_c_int) == 1_c_int, 'isinteger integer')
  call lua_pushnumber(L, 1.5_lua_num)
  call check(lua_isinteger(L, -1_c_int) == 0_c_int, 'isinteger float')
  call lua_pushnumber(L, 2.0_lua_num)
  call check(lua_isinteger(L, -1_c_int) == 0_c_int, &
    &        'isinteger integral float is still float')
  call lua_settop(L, 0_c_int)

  call check_cstring(lua_typename(L, LUA_TNIL), 'nil', &
    &                'lua_typename nil')
  call check_cstring(lua_typename(L, LUA_TNUMBER), 'number', &
    &                'lua_typename number')
  call check_cstring(lua_typename(L, LUA_TTABLE), 'table', &
    &                'lua_typename table')
  call check_cstring(lua_typename(L, LUA_TFUNCTION), 'function', &
    &                'lua_typename function')

  call lua_pushinteger(L, 7_lua_int)
  call lua_pushinteger(L, 5_lua_int)
  call lua_arith(L, LUA_OPADD)
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(lua_gettop(L) == 1_c_int .and. isnum == 1_c_int .and. &
    &        ival == 12_lua_int, 'lua_arith add')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring(L, 'hel' // c_null_char)
  ptr = lua_pushstring(L, 'lo' // c_null_char)
  call lua_concat(L, 2_c_int)
  call check_lstring(L, -1_c_int, 'hello', 'lua_concat')
  call lua_settop(L, 0_c_int)
  call lua_concat(L, 0_c_int)
  call check_lstring(L, -1_c_int, '', 'lua_concat zero count')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 1_lua_int)
  call lua_pushinteger(L, 2_lua_int)
  call check(lua_compare(L, -2_c_int, -1_c_int, LUA_OPLT) == 1_c_int, &
    &        'lua_compare LT')
  call check(lua_compare(L, -1_c_int, -2_c_int, LUA_OPLT) == 0_c_int, &
    &        'lua_compare LT false')
  call check(lua_compare(L, -2_c_int, -1_c_int, LUA_OPLE) == 1_c_int, &
    &        'lua_compare LE')
  call lua_pushinteger(L, 1_lua_int)
  call check(lua_compare(L, 1_c_int, -1_c_int, LUA_OPEQ) == 1_c_int, &
    &        'lua_compare EQ')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  call lua_pushvalue(L, -1_c_int)
  call check(lua_rawequal(L, -2_c_int, -1_c_int) == 1_c_int, &
    &        'lua_rawequal same table')
  call lua_createtable(L, 0_c_int, 0_c_int)
  call check(lua_rawequal(L, -3_c_int, -1_c_int) == 0_c_int, &
    &        'lua_rawequal different tables')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring(L, 'hello' // c_null_char)
  call lua_len(L, -1_c_int)
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 5_lua_int, 'lua_len string')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring_ptr(L, c_null_ptr)
  call check(lua_type(L, -1_c_int) == LUA_TNIL, 'pushstring_ptr NULL')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring_ptr(L, c_null_ptr)
  call check(lua_type(L, -1_c_int) == LUA_TNIL, 'pushstring_ptr NULL 2')
  call lua_settop(L, 0_c_int)

  strbuf = '42' // c_null_char
  nret = lua_stringtonumber(L, strbuf)
  call check(int(nret) == 3, 'lua_stringtonumber size')
  num = lua_tonumberx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. num == 42.0_lua_num, &
    &        'lua_stringtonumber value')
  call lua_settop(L, 0_c_int)
  strbuf = 'nope' // c_null_char
  nret = lua_stringtonumber(L, strbuf)
  call check(nret == 0_c_size_t, 'lua_stringtonumber invalid')
  call check(lua_gettop(L) == 0_c_int, 'invalid stringtonumber pushes nothing')

  call lua_pushnumber(L, 42.5_lua_num)
  res = lua_numbertocstring(L, -1_c_int, nbuf)
  call check(res > 1_c_int, 'lua_numbertocstring length')
  call check(nbuf(int(res)) == c_null_char, 'lua_numbertocstring NUL')
  ptr = lua_pushstring(L, 'x' // c_null_char)
  res = lua_numbertocstring(L, -1_c_int, nbuf)
  call check(res == 0_c_int, 'lua_numbertocstring non-number')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Threads and status
  ! -------------------------------------------------------------------------
  call check(lua_isyieldable(L) == 0_c_int, 'main state is not yieldable')
  res = lua_pushthread(L)
  call check(res == 1_c_int, 'pushthread identifies main thread')
  call check(lua_type(L, -1_c_int) == LUA_TTHREAD, 'pushthread type')
  ptr = lua_tothread(L, -1_c_int)
  call check(c_associated(ptr), 'tothread returns thread pointer')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 1_lua_int)
  ptr = lua_tothread(L, -1_c_int)
  call check(.not. c_associated(ptr), 'tothread on non-thread is null')
  call lua_settop(L, 0_c_int)

  thread = lua_newthread(L)
  call check(c_associated(thread), 'newthread returns state')
  call check(lua_type(L, -1_c_int) == LUA_TTHREAD, 'newthread stack type')
  call check(ptr_eq(thread, lua_tothread(L, -1_c_int)), &
    &        'tothread matches newthread')
  res = lua_pushthread(thread)
  call check(res == 0_c_int, 'pushthread on coroutine returns zero')
  call check(lua_type(thread, -1_c_int) == LUA_TTHREAD, &
    &        'pushthread pushes coroutine on its stack')
  call lua_settop(thread, 0_c_int)
  call lua_pushinteger(L, 55_lua_int)
  call lua_xmove(L, thread, 1_c_int)
  call check(lua_gettop(L) == 1_c_int, 'xmove removes value from source')
  call check(lua_gettop(thread) == 1_c_int, 'xmove pushes value to target')
  ival = lua_tointegerx(thread, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 55_lua_int, 'xmove value')
  call lua_settop(thread, 0_c_int)
  res = lua_closethread(thread, L)
  call check(res == LUA_OK, 'closethread status')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! C function inspection and callbacks
  ! -------------------------------------------------------------------------
  call lua_pushcclosure(L, c_funloc(lua_cb_42), 0_c_int)
  call check(lua_iscfunction(L, -1_c_int) == 1_c_int, &
    &        'iscfunction on C closure')
  f1 = lua_tocfunction(L, -1_c_int)
  f2 = c_funloc(lua_cb_42)
  call check(transfer(f1, 0_c_intptr_t) == transfer(f2, 0_c_intptr_t), &
    &        'tocfunction matches closure')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_OK, 'callback pcall status')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 42_lua_int, &
    &        'callback pcall result')
  call lua_settop(L, 0_c_int)

  chunk = 'return function() return 1 end'
  res = luaL_loadstring(L, trim(chunk) // c_null_char)
  call check(res == LUA_OK, 'loadstring for C-function checks')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_OK, 'pcall Lua function creation')
  call check(lua_iscfunction(L, -1_c_int) == 0_c_int, &
    &        'iscfunction on Lua closure')
  f1 = lua_tocfunction(L, -1_c_int)
  call check(transfer(f1, 0_c_intptr_t) == 0_c_intptr_t, &
    &        'tocfunction on Lua closure is null')
  call lua_settop(L, 0_c_int)

  call lua_pushcclosure(L, c_funloc(lua_cb_error), 0_c_int)
  res = lua_pcallk(L, 0_c_int, 0_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_ERRRUN, 'lua_error protected status')
  call check_lstring(L, -1_c_int, 'boom', 'lua_error protected message')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Numeric and table indexing helpers
  ! -------------------------------------------------------------------------
  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  res = lua_geti(L, tab, 5_lua_int)
  call check(res == LUA_TNIL, 'geti missing key is nil')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  call lua_pushinteger(L, 99_lua_int)
  call lua_seti(L, tab, 1_lua_int)
  res = lua_geti(L, tab, 1_lua_int)
  call check(res == LUA_TNUMBER, 'seti/geti type')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 99_lua_int, 'seti/geti value')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  ptr = lua_pushstring(L, 'rkey' // c_null_char)
  call lua_pushinteger(L, 11_lua_int)
  call lua_rawset(L, tab)
  ptr = lua_pushstring(L, 'rkey' // c_null_char)
  res = lua_rawget(L, tab)
  call check(res == LUA_TNUMBER, 'rawset/rawget type')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 11_lua_int, &
    &        'rawset/rawget value')
  call lua_settop(L, -2_c_int)

  call lua_pushinteger(L, 22_lua_int)
  call lua_rawseti(L, tab, 2_lua_int)
  res = lua_rawgeti(L, tab, 2_lua_int)
  call check(res == LUA_TNUMBER, 'rawseti/rawgeti type')
  call lua_settop(L, -2_c_int)

  ptarget = c_loc(dummy_target)
  call lua_pushinteger(L, 33_lua_int)
  call lua_rawsetp(L, tab, ptarget)
  res = lua_rawgetp(L, tab, ptarget)
  call check(res == LUA_TNUMBER, 'rawsetp/rawgetp type')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 33_lua_int, &
    &        'rawsetp/rawgetp value')
  call lua_settop(L, -2_c_int)

  call check(lua_gettop(L) == tab, 'stack before rawlen')
  call lua_pushinteger(L, 55_lua_int)
  call lua_rawseti(L, tab, 1_lua_int)
  ival = lua_rawlen(L, tab)
  call check(ival == 2_lua_int, 'lua_rawlen table')
  ptr = lua_pushstring(L, 'hello' // c_null_char)
  ival = lua_rawlen(L, -1_c_int)
  call check(ival == 5_lua_int, 'lua_rawlen string')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Userdata, uservalues and metatables
  ! -------------------------------------------------------------------------
  ptr = lua_newuserdatauv(L, 16_c_size_t, 2_c_int)
  udidx = lua_gettop(L)
  call check(c_associated(ptr), 'newuserdatauv returns pointer')
  call check(lua_isuserdata(L, udidx) == 1_c_int, 'newuserdatauv isuserdata')
  pgot = lua_touserdata(L, udidx)
  call check(ptr_eq(ptr, pgot), 'newuserdatauv pointer identity')
  ival = lua_rawlen(L, udidx)
  call check(ival == 16_lua_int, 'newuserdatauv rawlen')

  res = lua_getiuservalue(L, udidx, 1_c_int)
  call check(res == LUA_TNIL, 'getiuservalue initially nil')
  call check(lua_gettop(L) == udidx + 1_c_int, 'getiuservalue pushes value')
  call lua_settop(L, -2_c_int)

  call lua_pushinteger(L, 42_lua_int)
  res = lua_setiuservalue(L, udidx, 1_c_int)
  call check(res == 1_c_int, 'setiuservalue valid index')
  call check(lua_gettop(L) == udidx, 'setiuservalue pops value')
  res = lua_getiuservalue(L, udidx, 1_c_int)
  call check(res == LUA_TNUMBER, 'getiuservalue type')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 42_lua_int, &
    &        'getiuservalue value')
  call lua_settop(L, -2_c_int)

  call lua_pushinteger(L, 1_lua_int)
  res = lua_setiuservalue(L, udidx, 3_c_int)
  call check(res == 0_c_int, 'setiuservalue invalid index returns zero')
  call check(lua_gettop(L) == udidx, 'setiuservalue invalid still pops')
  call lua_settop(L, 0_c_int)

  ptarget = c_loc(dummy_target)
  call lua_pushlightuserdata(L, ptarget)
  call check(lua_isuserdata(L, -1_c_int) == 1_c_int, &
    &        'isuserdata on light userdata')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  call lua_createtable(L, 0_c_int, 0_c_int)
  res = lua_setmetatable(L, tab)
  call check(res == 1_c_int, 'setmetatable result')
  res = lua_getmetatable(L, tab)
  call check(res == 1_c_int, 'getmetatable after setmetatable')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'metatable is a table')
  call lua_settop(L, 0_c_int)

  res = luaL_newmetatable(L, 'lua_fif_easy_ud' // c_null_char)
  call check(res == 1_c_int, 'newmetatable result')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'newmetatable table')
  call lua_settop(L, -2_c_int)
  ptr = lua_newuserdatauv(L, 8_c_size_t, 0_c_int)
  udidx = lua_gettop(L)
  call luaL_setmetatable(L, 'lua_fif_easy_ud' // c_null_char)
  pgot = luaL_testudata(L, udidx, 'lua_fif_easy_ud' // c_null_char)
  call check(ptr_eq(ptr, pgot), 'testudata valid')
  pgot = luaL_checkudata(L, udidx, 'lua_fif_easy_ud' // c_null_char)
  call check(ptr_eq(ptr, pgot), 'checkudata valid')
  pgot = luaL_testudata(L, udidx, 'other_ud' // c_null_char)
  call check(.not. c_associated(pgot), 'testudata wrong name')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! Upvalues
  ! -------------------------------------------------------------------------
  chunk = 'local x = 5; return function() return x end'
  res = luaL_loadstring(L, trim(chunk) // c_null_char)
  call check(res == LUA_OK, 'loadstring upvalue chunk')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_OK, 'pcall upvalue chunk')
  tab = lua_gettop(L)
  ptr = lua_getupvalue(L, tab, 1_c_int)
  call check_cstring(ptr, 'x', 'getupvalue name')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 5_lua_int, 'getupvalue value')
  call lua_settop(L, -2_c_int)

  call lua_pushinteger(L, 9_lua_int)
  ptr = lua_setupvalue(L, tab, 1_c_int)
  call check_cstring(ptr, 'x', 'setupvalue name')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_OK, 'pcall closure after setupvalue')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 9_lua_int, &
    &        'setupvalue changed upvalue')
  call lua_settop(L, 0_c_int)

  chunk = 'local x = 1; return function() return x end'
  res = luaL_loadstring(L, trim(chunk) // c_null_char)
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  res = luaL_loadstring(L, trim(chunk) // c_null_char)
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  ptr = lua_upvalueid(L, 1_c_int, 1_c_int)
  ptr2 = lua_upvalueid(L, 2_c_int, 1_c_int)
  call check(c_associated(ptr) .and. c_associated(ptr2), &
    &        'upvalueid returns pointers')
  call check(.not. ptr_eq(ptr, ptr2), 'upvalueid distinct initially')
  call lua_upvaluejoin(L, 1_c_int, 1_c_int, 2_c_int, 1_c_int)
  ptr = lua_upvalueid(L, 1_c_int, 1_c_int)
  ptr2 = lua_upvalueid(L, 2_c_int, 1_c_int)
  call check(ptr_eq(ptr, ptr2), 'upvaluejoin makes upvalues shared')
  call lua_settop(L, 0_c_int)

  ! -------------------------------------------------------------------------
  ! To-be-closed slots, hooks, warning and miscellaneous
  ! -------------------------------------------------------------------------
  chunk = 'local t = setmetatable({}, ' // &
    &         '{__close = function() closed = true end}); return t'
  res = luaL_loadstring(L, trim(chunk) // c_null_char)
  call check(res == LUA_OK, 'loadstring close slot chunk')
  res = lua_pcallk(L, 0_c_int, 1_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_OK, 'pcall close slot chunk')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'close slot value table')
  call lua_toclose(L, -1_c_int)
  call lua_closeslot(L, -1_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TNIL, 'closeslot clears slot')
  res = lua_getglobal(L, 'closed' // c_null_char)
  call check(res == LUA_TBOOLEAN, 'closeslot called close metamethod')
  call check(lua_toboolean(L, -1_c_int) == 1_c_int, 'close metamethod set')
  call lua_settop(L, 0_c_int)

  call check(lua_gethookmask(L) == 0_c_int, 'default hook mask')
  call check(lua_gethookcount(L) == 0_c_int, 'default hook count')
  call lua_warning(L, 'lua_fif_easy_test warning' // c_null_char, 0_c_int)
  call check(lua_gettop(L) == 0_c_int, 'lua_warning leaves stack')

  ! -------------------------------------------------------------------------
  ! Auxiliary library helpers
  ! -------------------------------------------------------------------------
  ptr = luaL_alloc(c_null_ptr, c_null_ptr, 0_c_size_t, 64_c_size_t)
  call check(c_associated(ptr), 'luaL_alloc allocates')
  ptr = luaL_alloc(c_null_ptr, ptr, 64_c_size_t, 0_c_size_t)
  seed = luaL_makeseed(L)
  L2 = lua_newstate(c_funloc(luaL_alloc), c_null_ptr, seed)
  call check(c_associated(L2), 'lua_newstate with allocator')
  call lua_setallocf(L2, c_funloc(luaL_alloc), c_null_ptr)
  call check(lua_status(L2) == LUA_OK, 'newstate status after setallocf')
  call lua_close(L2)

  call lua_pushcclosure(L, c_funloc(lua_cb_argerror), 0_c_int)
  res = lua_pcallk(L, 0_c_int, 0_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_ERRRUN, 'luaL_argerror protected status')
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, &
    &        'luaL_argerror message is a string')
  call lua_settop(L, 0_c_int)

  call lua_pushcclosure(L, c_funloc(lua_cb_typeerror), 0_c_int)
  res = lua_pcallk(L, 0_c_int, 0_c_int, 0_c_int, 0_lua_kcontext, &
    &              c_null_funptr)
  call check(res == LUA_ERRRUN, 'luaL_typeerror protected status')
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, &
    &        'luaL_typeerror message is a string')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  call lua_createtable(L, 0_c_int, 0_c_int)
  call lua_pushcclosure(L, c_funloc(lua_cb_42), 0_c_int)
  call lua_setfield(L, -2_c_int, '__len' // c_null_char)
  res = lua_setmetatable(L, tab)
  call check(res == 1_c_int, 'callmeta setup metatable')
  res = luaL_callmeta(L, tab, '__len' // c_null_char)
  call check(res == 1_c_int, 'luaL_callmeta result')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 42_lua_int, &
    &        'luaL_callmeta value')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 1_lua_int)
  call luaL_checkany(L, -1_c_int)
  call check(lua_gettop(L) == 1_c_int, 'luaL_checkany valid')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 42_lua_int)
  ival = luaL_checkinteger(L, -1_c_int)
  call check(ival == 42_lua_int, 'luaL_checkinteger')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring(L, 'abc' // c_null_char)
  ptr = luaL_checklstring(L, -1_c_int, slen)
  call check(int(slen) == 3, 'luaL_checklstring length')
  call check_cstring(ptr, 'abc', 'luaL_checklstring content')
  call lua_settop(L, 0_c_int)

  call lua_pushnumber(L, 3.5_lua_num)
  num = luaL_checknumber(L, -1_c_int)
  call check(num == 3.5_lua_num, 'luaL_checknumber')
  call lua_settop(L, 0_c_int)

  call luaL_checkstack(L, 10_c_int, 'stack message' // c_null_char)
  call luaL_checkstack_ptr(L, 10_c_int, c_null_ptr)
  call check(lua_gettop(L) == 0_c_int, 'luaL_checkstack leaves stack')

  call lua_createtable(L, 0_c_int, 0_c_int)
  call luaL_checktype(L, -1_c_int, LUA_TTABLE)
  call check(lua_gettop(L) == 1_c_int, 'luaL_checktype valid')
  call lua_settop(L, 0_c_int)

  res = luaL_execresult(L, 0_c_int)
  call check(res == 3_c_int, 'luaL_execresult result count')
  call check(lua_type(L, -1_c_int) == LUA_TNUMBER, 'execresult code type')
  ival = lua_tointegerx(L, -1_c_int, isnum)
  call check(isnum == 1_c_int .and. ival == 0_lua_int, &
    &        'execresult code value')
  call check(lua_type(L, -2_c_int) == LUA_TSTRING, 'execresult what type')
  call check_lstring(L, -2_c_int, 'exit', 'execresult what value')
  call check(lua_type(L, -3_c_int) == LUA_TBOOLEAN, 'execresult status type')
  call check(lua_toboolean(L, -3_c_int) == 1_c_int, 'execresult status')
  call lua_settop(L, 0_c_int)

  res = luaL_fileresult(L, 1_c_int, 'file' // c_null_char)
  call check(res == 1_c_int, 'fileresult success count')
  call check(lua_toboolean(L, -1_c_int) == 1_c_int, &
    &        'fileresult success value')
  call lua_settop(L, 0_c_int)

  res = luaL_fileresult(L, 0_c_int, 'file' // c_null_char)
  call check(res == 3_c_int, 'fileresult failure count')
  call check(lua_type(L, -1_c_int) == LUA_TNUMBER, &
    &        'fileresult errno type')
  call check(lua_type(L, -2_c_int) == LUA_TSTRING, &
    &        'fileresult message type')
  call lua_settop(L, 0_c_int)

  res = luaL_fileresult_ptr(L, 0_c_int, c_null_ptr)
  call check(res == 3_c_int, 'fileresult_ptr failure count')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  call lua_createtable(L, 0_c_int, 0_c_int)
  ptr = lua_pushstring(L, 'myname' // c_null_char)
  call lua_setfield(L, -2_c_int, '__name' // c_null_char)
  res = lua_setmetatable(L, tab)
  res = luaL_getmetafield(L, tab, '__name' // c_null_char)
  call check(res == LUA_TSTRING, 'luaL_getmetafield type')
  call check_lstring(L, -1_c_int, 'myname', 'luaL_getmetafield value')
  call lua_settop(L, -2_c_int)
  res = luaL_getmetafield(L, tab, 'missing' // c_null_char)
  call check(res == LUA_TNIL, 'luaL_getmetafield missing')
  call check(lua_gettop(L) == tab, 'missing metafield pushes nothing')
  call lua_settop(L, 0_c_int)

  call lua_createtable(L, 0_c_int, 0_c_int)
  tab = lua_gettop(L)
  res = luaL_getsubtable(L, tab, 'sub' // c_null_char)
  call check(res == 0_c_int, 'getsubtable creates new table')
  call check(lua_type(L, -1_c_int) == LUA_TTABLE, 'getsubtable table type')
  ptr = lua_topointer(L, -1_c_int)
  call lua_settop(L, -2_c_int)
  res = luaL_getsubtable(L, tab, 'sub' // c_null_char)
  call check(res == 1_c_int, 'getsubtable finds existing table')
  ptr2 = lua_topointer(L, -1_c_int)
  call check(ptr_eq(ptr, ptr2), 'getsubtable same table')
  call lua_settop(L, 0_c_int)

  ptr = luaL_gsub(L, 'hello' // c_null_char, 'l' // c_null_char, &
    &             'L' // c_null_char)
  call check_cstring(ptr, 'heLLo', 'luaL_gsub result')
  call check_lstring(L, -1_c_int, 'heLLo', 'luaL_gsub stack string')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring(L, 'abcd' // c_null_char)
  ival = luaL_len(L, -1_c_int)
  call check(ival == 4_lua_int, 'luaL_len string')
  call lua_settop(L, 0_c_int)

  ival = luaL_optinteger(L, 1_c_int, 7_lua_int)
  call check(ival == 7_lua_int, 'luaL_optinteger missing default')
  call lua_pushnil(L)
  ival = luaL_optinteger(L, -1_c_int, 7_lua_int)
  call check(ival == 7_lua_int, 'luaL_optinteger nil default')
  call lua_settop(L, -2_c_int)
  call lua_pushinteger(L, 42_lua_int)
  ival = luaL_optinteger(L, -1_c_int, 7_lua_int)
  call check(ival == 42_lua_int, 'luaL_optinteger present value')
  call lua_settop(L, 0_c_int)

  num = luaL_optnumber(L, 1_c_int, 2.5_lua_num)
  call check(num == 2.5_lua_num, 'luaL_optnumber missing default')
  call lua_pushnil(L)
  num = luaL_optnumber(L, -1_c_int, 2.5_lua_num)
  call check(num == 2.5_lua_num, 'luaL_optnumber nil default')
  call lua_settop(L, -2_c_int)
  call lua_pushnumber(L, 3.5_lua_num)
  num = luaL_optnumber(L, -1_c_int, 2.5_lua_num)
  call check(num == 3.5_lua_num, 'luaL_optnumber present value')
  call lua_settop(L, 0_c_int)

  call lua_pushinteger(L, 123_lua_int)
  ptr = luaL_tolstring(L, -1_c_int, slen)
  call check(int(slen) == 3, 'luaL_tolstring length')
  call check_cstring(ptr, '123', 'luaL_tolstring content')
  call check_lstring(L, -1_c_int, '123', 'luaL_tolstring stack string')
  call lua_settop(L, 0_c_int)

  call luaL_traceback(L, L, 'trace msg' // c_null_char, 0_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, &
    &        'luaL_traceback result type')
  call lua_settop(L, 0_c_int)
  call luaL_traceback_ptr(L, L, c_null_ptr, 0_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, &
    &        'luaL_traceback_ptr result type')
  call lua_settop(L, 0_c_int)

  call luaL_where(L, 1_c_int)
  call check(lua_type(L, -1_c_int) == LUA_TSTRING, 'luaL_where string')
  call lua_settop(L, 0_c_int)

  ptr = lua_pushstring(L, 'unref' // c_null_char)
  ref = luaL_ref(L, LUA_REGISTRYINDEX)
  call check(ref >= 0_c_int, 'luaL_ref creates reference')
  call luaL_unref(L, LUA_REGISTRYINDEX, ref)
  ptr = lua_pushstring(L, 'reuse' // c_null_char)
  res = luaL_ref(L, LUA_REGISTRYINDEX)
  call check(res == ref, 'luaL_unref frees reference for reuse')
  call check(lua_gettop(L) == 0_c_int, 'luaL_ref reuse pops value')
  call lua_settop(L, 0_c_int)

  call lua_close(L)

  call check_summary()

end program lua_fif_direct_test


function lua_cb_42(L) bind(c, name="lua_cb_42") result(nresults)
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int
  use lua_fif, only: lua_pushinteger
  use lua_parameters, only: lua_int

  implicit none

  type(c_ptr), value :: L
  integer(c_int) :: nresults

  call lua_pushinteger(L, 42_lua_int)
  nresults = 1_c_int
end function lua_cb_42


function lua_cb_error(L) bind(c, name="lua_cb_error") result(nresults)
  use, intrinsic :: iso_c_binding
  use lua_fif, only: lua_error, lua_pushstring

  implicit none

  type(c_ptr), value :: L
  type(c_ptr) :: p
  integer(c_int) :: nresults

  nresults = 0_c_int
  p = lua_pushstring(L, 'boom' // c_null_char)
  if (c_associated(p)) then
    nresults = lua_error(L)
  end if
end function lua_cb_error


function lua_cb_argerror(L) bind(c, name="lua_cb_argerror") result(nresults)
  use, intrinsic :: iso_c_binding
  use lua_fif, only: luaL_argerror

  implicit none

  type(c_ptr), value :: L
  integer(c_int) :: nresults

  nresults = 0_c_int
  nresults = luaL_argerror(L, 1_c_int, 'bad argument' // c_null_char)
end function lua_cb_argerror


function lua_cb_typeerror(L) bind(c, name="lua_cb_typeerror") result(nresults)
  use, intrinsic :: iso_c_binding
  use lua_fif, only: luaL_typeerror

  implicit none

  type(c_ptr), value :: L
  integer(c_int) :: nresults

  nresults = 0_c_int
  nresults = luaL_typeerror(L, 1_c_int, 'badtype' // c_null_char)
end function lua_cb_typeerror
