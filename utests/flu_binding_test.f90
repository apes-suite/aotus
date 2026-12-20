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

!> Unit tests for the Fortran-style wrappers in flu_binding.
program flu_binding_test
  use, intrinsic :: iso_c_binding
  use flu_binding
  use flu_kinds_module, only: int_k, long_k
  use lua_fif, only: luaL_newstate, lua_newuserdatauv
  use lua_parameters, only: LUA_REFNIL, LUA_REGISTRYINDEX
  use aot_top_module, only: aot_top_get_val
  use utest_utils_module, only: check, check_lstring, check_summary, &
    &                           ptr_eq, ptr_to_int, reset_checks

  implicit none

  interface
    ! Function to pass to Lua
    function flu_test_cfunc(s) bind(c, name="flu_test_cfunc") result(val)
      import :: c_ptr, c_int
      type(c_ptr), value :: s
      integer(c_int) :: val
    end function flu_test_cfunc
  end interface

  type(flu_State) :: L
  type(flu_State) :: Lcopy
  type(flu_State) :: empty_state
  type(cbuf_type) :: buf
  type(c_ptr) :: raw
  type(c_ptr) :: ptarget
  type(c_ptr) :: pgot
  integer :: err
  integer :: tabidx
  integer :: count
  integer :: ref
  integer :: buflen
  integer :: luatype
  integer, target :: dummy_target = 0
  integer(kind=int_k) :: intval
  integer(kind=long_k) :: longval
  real :: realval
  real(kind=c_double) :: doubleval
  character(len=64) :: chunk
  character(len=80) :: longname
  character(len=1) :: code_buf(64)
  character, pointer :: str(:) => NULL()
  integer :: strlen

  call reset_checks()

  ! -------------------------------------------------------------------------
  ! State lifecycle
  ! -------------------------------------------------------------------------
  call check(.not. flu_isopen(empty_state), 'fresh state is not open')
  call flu_close(empty_state)
  call check(.not. flu_isopen(empty_state), 'closing fresh state is safe')
  L = fluL_newstate()
  call check(flu_isopen(L), 'fluL_newstate returns open state')
  call check(flu_gettop(L) == 0, 'initial stack is empty')

  luatype = flu_getglobal(L, 'assert')
  call check(luatype == FLU_TNIL, 'library not loaded before openlibs')
  call flu_pop(L)

  call fluL_openlibs(L)
  call fluL_openlibs(L)
  luatype = flu_getglobal(L, 'assert')
  call check(luatype == FLU_TFUNCTION, 'base library opened by fluL_openlibs')
  call flu_pop(L)
  luatype = flu_getglobal(L, 'math')
  call check(luatype == FLU_TTABLE, 'all standard libraries opened')
  call flu_pop(L)

  ! -------------------------------------------------------------------------
  ! Type predicates and conversions
  ! -------------------------------------------------------------------------
  call check(flu_isNone(L, 1), 'isNone on absent stack index')
  call check(flu_isNoneOrNil(L, 1), 'isNoneOrNil on absent stack index')
  call check(.not. flu_isNil(L, 1), 'isNil on absent stack index is false')

  call flu_pushnil(L)
  call check(flu_isNil(L, -1), 'pushnil isNil')
  call check(.not. flu_isNone(L, -1), 'pushnil is not none')
  call check(flu_isNoneOrNil(L, -1), 'pushnil is none-or-nil')
  call check(flu_type(L, -1) == FLU_TNIL, 'pushnil type')
  call check(.not. flu_toboolean(L, -1), 'nil converts to false')
  call flu_pop(L)

  call flu_pushboolean(L, .true.)
  call check(flu_isBoolean(L, -1), 'pushboolean true isBoolean')
  call check(flu_toboolean(L, -1), 'pushboolean true toboolean')
  call check(flu_type(L, -1) == FLU_TBOOLEAN, 'pushboolean type')
  call flu_pop(L)
  call flu_pushboolean(L, .false.)
  call check(flu_isBoolean(L, -1), 'pushboolean false isBoolean')
  call check(.not. flu_toboolean(L, -1), 'pushboolean false toboolean')
  call flu_pop(L)

  intval = 123_int_k
  call flu_pushinteger(L, intval)
  call check(flu_isNumber(L, -1), 'pushinteger int_k isNumber')
  call check(flu_type(L, -1) == FLU_TNUMBER, 'pushinteger type')
  call check(flu_tonumber(L, -1) == 123.0, 'pushinteger/flu_tonumber')
  call check(flu_todouble(L, -1) == 123.0_c_double, &
    &        'pushinteger/flu_todouble'             )
  call flu_pop(L)

  longval = 5000000000_long_k
  call flu_pushinteger(L, longval)
  call check(flu_todouble(L, -1) == 5000000000.0_c_double, &
    &        'pushinteger long_k overload'                 )
  call check(int(flu_tointeger(L, -1), kind=long_k) == longval, &
    &        'flu_tointeger long_k value')
  call flu_pop(L)

  longval = 9007199254740993_long_k
  call flu_pushinteger(L, longval)
  call check(int(flu_tointeger(L, -1), kind=long_k) == longval, &
    &        'flu_tointeger preserves integers above 2^53')
  call flu_pop(L)

  call flu_pushnumber(L, 3.5_c_double)
  call check(int(flu_tointeger(L, -1), kind=long_k) == 3_long_k, &
    &        'flu_tointeger truncates fractional numbers')
  call flu_pop(L)

  realval = 1.5
  call flu_pushnumber(L, realval)
  call check(flu_isNumber(L, -1), 'pushnumber real isNumber')
  call check(flu_todouble(L, -1) == 1.5_c_double, &
    &        'pushnumber real overload'           )
  call flu_pop(L)
  doubleval = 2.25_c_double
  call flu_pushnumber(L, doubleval)
  call check(flu_todouble(L, -1) == 2.25_c_double, &
    &        'pushnumber double overload'          )
  call check(flu_tonumber(L, -1) == 2.25, 'flu_tonumber double value')
  call flu_pop(L)

  call flu_pushstring(L, 'hello')
  call check(flu_isString(L, -1), 'pushstring isString')
  call check(.not. flu_isNumber(L, -1), 'pushstring is not number')
  call check(flu_type(L, -1) == FLU_TSTRING, 'pushstring type')
  call check_lstring(L, -1, 'hello', 'tolstring content and length')
  call flu_pop(L)

  call flu_pushstring(L, '123')
  call check(flu_isNumber(L, -1), 'numeric string isNumber')
  call check(flu_tonumber(L, -1) == 123.0, 'numeric string tonumber')
  call flu_pop(L)

  call flu_pushnil(L)
  str => flu_tolstring(L, -1, strlen)
  call check(.not. associated(str), 'tolstring on nil returns null pointer')
  call check(strlen == 0, 'tolstring on nil returns zero length')
  call flu_pop(L)

  call flu_pushinteger(L, intval)
  call flu_pushvalue(L, -1)
  call check(flu_gettop(L) == 2, 'pushvalue grows stack')
  call check(flu_tonumber(L, -1) == 123.0, 'pushvalue copies value')
  call flu_settop(L, 0)

  ptarget = c_loc(dummy_target)
  call flu_pushlightuserdata(L, ptarget)
  call check(flu_islightuserdata(L, -1), 'pushlightuserdata predicate')
  call check(flu_isuserdata(L, -1), 'light userdata is userdata')
  call check(flu_type(L, -1) == FLU_TLIGHTUSERDATA, &
    &        'pushlightuserdata type'               )
  pgot = flu_touserdata(L, -1)
  call check(ptr_eq(ptarget, pgot), 'touserdata returns lightuserdata pointer')
  call check(flu_topointer(L, -1) == ptr_to_int(ptarget), &
    &        'topointer returns lightuserdata address'    )
  call flu_pop(L)
  call flu_pushinteger(L, 1_int_k)
  pgot = flu_touserdata(L, -1)
  call check(.not. c_associated(pgot), 'touserdata on number returns null')
  call flu_pop(L)

  ! -------------------------------------------------------------------------
  ! Stack, table and global functions
  ! -------------------------------------------------------------------------
  call flu_pushinteger(L, 10_int_k)
  call flu_pushinteger(L, 20_int_k)
  call flu_insert(L, -2)
  call check(flu_tonumber(L, -1) == 10.0, 'insert shifts values down')
  call check(flu_tonumber(L, -2) == 20.0, 'insert moves top into position')
  call flu_settop(L, 1)
  call check(flu_gettop(L) == 1, 'settop positive')
  call flu_pop(L, 1)
  call check(flu_gettop(L) == 0, 'pop with count')

  call flu_pushinteger(L, 42_int_k)
  call flu_setGlobal(L, 'answer')
  call check(flu_gettop(L) == 0, 'setGlobal pops value')
  luatype = flu_getGlobal(L, 'answer')
  call check(luatype == FLU_TNUMBER, 'getGlobal type')
  call check(flu_tonumber(L, -1) == 42.0, 'getGlobal value')
  call flu_pop(L)

  call flu_createTable(L, 0, 0)
  tabidx = flu_gettop(L)
  call check(flu_isTable(L, tabidx), 'createTable isTable')
  call check(flu_type(L, tabidx) == FLU_TTABLE, 'createTable type')

  call flu_pushinteger(L, 7_int_k)
  call flu_setField(L, tabidx, 'field')
  luatype = flu_getField(L, tabidx, 'field')
  call check(luatype == FLU_TNUMBER, 'setField/getField type')
  call check(flu_tonumber(L, -1) == 7.0, 'setField/getField value')
  call flu_pop(L)

  call flu_pushstring(L, 'key')
  call flu_pushinteger(L, 8_int_k)
  call flu_setTable(L, tabidx)
  call flu_pushstring(L, 'key')
  luatype = flu_getTable(L, tabidx)
  call check(luatype == FLU_TNUMBER, 'setTable/getTable type')
  call check(flu_tonumber(L, -1) == 8.0, 'setTable/getTable value')
  call flu_pop(L)

  call flu_pushinteger(L, 1_int_k)
  call flu_pushinteger(L, 9_int_k)
  call flu_setTable(L, tabidx)
  luatype = flu_rawgeti(L, tabidx, 1)
  call check(luatype == FLU_TNUMBER, 'rawgeti type')
  call check(flu_tonumber(L, -1) == 9.0, 'rawgeti value')
  call flu_pop(L)

  call flu_pushnil(L)
  count = 0
  do while (flu_next(L, tabidx))
    count = count + 1
    call flu_pop(L)
  end do
  call check(count == 3, 'next iterates over all table entries')
  call check(flu_gettop(L) == tabidx, 'next leaves table on stack')

  luatype = flu_getField(L, tabidx, 'missing')
  call check(luatype == FLU_TNIL, 'getField missing key is nil')
  call flu_pop(L)
  call flu_settop(L, 0)

  ! Table pointer identity checks
  call flu_createTable(L, 0, 0)
  longval = flu_topointer(L, 1)
  call check(longval /= 0_long_k, 'topointer on table')
  call flu_pushvalue(L, 1)
  call check(flu_topointer(L, 2) == longval, &
    &        'topointer same table equal'    )
  call flu_createTable(L, 0, 0)
  call check(flu_topointer(L, 3) /= longval,            &
    &        'topointer distinguishes different tables' )
  call flu_settop(L, 0)

  ! -------------------------------------------------------------------------
  ! Metatable wrappers
  ! -------------------------------------------------------------------------
  err = fluL_newmetatable(L, 'flu_test_mt')
  call check(err == 1, 'newmetatable creates new metatable')
  call check(flu_isTable(L, -1), 'newmetatable pushes table')
  longval = flu_topointer(L, -1)
  call flu_pop(L)

  err = fluL_newmetatable(L, 'flu_test_mt')
  call check(err == 0, 'newmetatable finds existing metatable')
  call check(flu_topointer(L, -1) == longval,      &
    &        'newmetatable returns same metatable' )
  call flu_pop(L)

  call flu_createTable(L, 0, 0)
  tabidx = flu_gettop(L)
  call fluL_setmetatable(L, 'flu_test_mt')
  err = flu_getmetatable(L, tabidx)
  call check(err == 1, 'getmetatable finds metatable')
  call check(flu_isTable(L, -1), 'getmetatable pushes metatable')
  call check(flu_topointer(L, -1) == longval, &
    &        'getmetatable returns expected metatable')
  call flu_settop(L, 0)

  call flu_pushinteger(L, 1_int_k)
  err = flu_getmetatable(L, -1)
  call check(err == 0, 'getmetatable on number returns zero')
  call flu_pop(L)

  ! -------------------------------------------------------------------------
  ! Loading, dumping and references
  ! -------------------------------------------------------------------------
  chunk = 'return 6*7'
  err = fluL_loadstring(L, chunk)
  call check(err == 0, 'loadstring status')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'pcall loaded string status')
  call check(flu_tonumber(L, -1) == 42.0, 'pcall loaded string result')
  call flu_pop(L)

  chunk = 'return )'
  err = fluL_loadstring(L, chunk)
  call check(err /= 0, 'loadstring syntax error status')
  call flu_pop(L)

  chunk = 'error("boom")'
  err = fluL_loadstring(L, chunk)
  call check(err == 0, 'loadstring error chunk status')
  err = flu_pcall(L, 0, 0, 0)
  call check(err /= 0, 'pcall error status')
  call flu_pop(L)

  call make_char_buffer('return 5+6', code_buf)
  err = fluL_loadbuffer(L, code_buf, 'chunk')
  call check(err == 0, 'loadbuffer with name status')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'loadbuffer pcall status')
  call check(flu_tonumber(L, -1) == 11.0, 'loadbuffer result')
  call flu_pop(L)

  call make_char_buffer('return 3+4', code_buf)
  err = fluL_loadbuffer(L, code_buf)
  call check(err == 0, 'loadbuffer without name status')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'loadbuffer without name pcall status')
  call check(flu_tonumber(L, -1) == 7.0, 'loadbuffer without name result')
  call flu_pop(L)

  longname = repeat('x', len(longname))
  call make_char_buffer('return 7+8', code_buf)
  err = fluL_loadbuffer(L, code_buf, trim(longname))
  call check(err == 0, 'loadbuffer with long name status')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'loadbuffer with long name pcall status')
  call check(flu_tonumber(L, -1) == 15.0, &
    &        'loadbuffer with long name result')
  call flu_pop(L)

  open(unit=24, file='flu_binding_test_chunk.lua', action='write', &
    &  status='replace'                                            )
  write(24, '(a)') 'return 21*2'
  close(24)
  err = fluL_loadfile(L, 'flu_binding_test_chunk.lua')
  call check(err == 0, 'loadfile status')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'loadfile pcall status')
  call check(flu_tonumber(L, -1) == 42.0, 'loadfile result')
  call flu_pop(L)
  open(unit=24, file='flu_binding_test_chunk.lua', status='old')
  close(24, status='delete')

  chunk = 'return 42'
  err = fluL_loadstring(L, chunk)
  call check(err == 0, 'loadstring for dump status')
  call flu_dump(L = L, buf = buf, length = buflen, iError = err)
  call check(err == 0, 'dump status')
  call check(buflen > 0, 'dump length positive')
  call check(associated(buf%buffer), 'dump buffer associated')
  call flu_free_cbuf(buf)
  call check(.not. associated(buf%buffer), 'free_cbuf nullifies buffer')
  call check(.not. c_associated(buf%ptr), 'free_cbuf clears pointer')
  call flu_free_cbuf(buf)
  call check(.not. c_associated(buf%ptr), 'double free_cbuf is safe')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'pcall dumped chunk status')
  call check(flu_tonumber(L, -1) == 42.0, 'pcall dumped chunk result')
  call flu_pop(L)

  call flu_pushstring(L, 'refval')
  ref = fluL_ref(L, LUA_REGISTRYINDEX)
  call check(ref >= 0, 'fluL_ref returns reference')
  call check(flu_gettop(L) == 0, 'fluL_ref pops value')
  luatype = flu_rawgeti(L, LUA_REGISTRYINDEX, ref)
  call check(luatype == FLU_TSTRING, 'rawgeti registry reference type')
  call check_lstring(L, -1, 'refval', 'rawgeti registry reference value')
  call flu_pop(L)
  call flu_pushnil(L)
  ref = fluL_ref(L, LUA_REGISTRYINDEX)
  call check(ref == LUA_REFNIL, 'fluL_ref nil returns LUA_REFNIL')
  call check(flu_gettop(L) == 0, 'fluL_ref nil pops value')

  ! -------------------------------------------------------------------------
  ! C callbacks, flu_register and flu_pushcclosure
  ! -------------------------------------------------------------------------
  call flu_pushcclosure(L, flu_test_cfunc, 0)
  call check(flu_isFunction(L, -1), 'pushcclosure isFunction')
  call check(flu_type(L, -1) == FLU_TFUNCTION, 'pushcclosure type')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'pcall C closure status')
  call check(flu_tonumber(L, -1) == 77.0, 'pcall C closure result')
  call flu_pop(L)

  call flu_register(L, 'registered_fn', flu_test_cfunc)
  call check(flu_gettop(L) == 0, 'register leaves stack unchanged')
  luatype = flu_getglobal(L, 'registered_fn')
  call check(luatype == FLU_TFUNCTION, 'register defines global function')
  err = flu_pcall(L, 0, 1, 0)
  call check(err == 0, 'registered function pcall status')
  call check(flu_tonumber(L, -1) == 77.0, 'registered function result')
  call flu_pop(L)

  ! -------------------------------------------------------------------------
  ! flu_copyptr and close
  ! -------------------------------------------------------------------------
  raw = luaL_newstate()
  Lcopy = flu_copyptr(raw)
  call check(flu_isopen(Lcopy), 'copyptr creates open wrapper')
  call flu_close(Lcopy)
  call check(.not. flu_isopen(Lcopy), 'close marks wrapper closed')

  ! Full userdata is accepted by flu_isuserdata and the Aotus getter.
  raw = luaL_newstate()
  Lcopy = flu_copyptr(raw)
  pgot = lua_newuserdatauv(raw, 8_c_size_t, 0_c_int)
  call check(flu_isuserdata(Lcopy, -1), 'isuserdata on full userdata')
  call check(.not. flu_islightuserdata(Lcopy, -1), &
    &        'full userdata is not light userdata')
  ptarget = c_null_ptr
  call aot_top_get_val(L = Lcopy, val = ptarget, ErrCode = err)
  call check(err == 0, 'top getter reads full userdata without error')
  call check(ptr_eq(ptarget, pgot), &
    &        'top getter returns full userdata pointer')
  call check(flu_gettop(Lcopy) == 0, 'top getter pops full userdata')
  call flu_close(Lcopy)

  call flu_close(L)
  call check(.not. flu_isopen(L), 'close marks main state closed')
  call flu_close(L)
  call check(.not. flu_isopen(L), 'double close is safe')

  call check_summary()


contains


  subroutine make_char_buffer(source, buffer)
    character(len=*), intent(in) :: source
    character(len=1), intent(out) :: buffer(:)

    integer :: i

    buffer = ' '
    do i = 1, min(len_trim(source), size(buffer))
      buffer(i) = source(i:i)
    end do
  end subroutine make_char_buffer

end program flu_binding_test


function flu_test_cfunc(s) bind(c, name="flu_test_cfunc") result(val)
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int
  use flu_binding, only: flu_State, flu_copyptr, flu_pushinteger
  use flu_kinds_module, only: int_k

  implicit none

  type(c_ptr), value :: s
  integer(c_int) :: val
  type(flu_State) :: L

  L = flu_copyptr(s)
  call flu_pushinteger(L, 77_int_k)
  val = 1_c_int
end function flu_test_cfunc
