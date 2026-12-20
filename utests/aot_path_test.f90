! Copyright (c) 2015 Peter Vitt <peter.vitt2@uni-siegen.de>
!
! Parts of this file were written by Peter Vitt for University of Siegen.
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

program aot_path_test

  use aot_path_module,  only: aot_path_type,     &
    &                         aot_init_path,     &
    &                         aot_fin_path,      &
    &                         aot_path_addNode,  &
    &                         aot_path_delNode,  &
    &                         aot_path_open,     &
    &                         aot_path_close,    &
    &                         aot_path_toString, &
    &                         aot_path_dump
  use flu_binding, only: flu_State, flu_isopen
  use aot_table_module, only: aot_table_get_val
  use aot_fun_module, only: aot_fun_type
  use utest_utils_module, only: check, check_summary, reset_checks

  implicit none

  type(aot_path_type) :: path
  type(aot_path_type) :: path_copy
  type(flu_State) :: conf
  type(aot_fun_type) :: fun
  character(len=256) :: buffer
  character(len=10) :: shortBuffer
  integer :: thandle
  integer :: iError
  integer :: value
  logical :: emptied

  call reset_checks()
  call aot_init_path(path)

  call aot_path_addNode( me = path, NodeType = 'table', key = 'level1' )
  call aot_path_addNode( me = path, NodeType = 'table', key = 'level2' )
  call aot_path_addNode( me = path, NodeType = 'table', key = 'level3' )

  ! Test whether the conversion works at all
  call aot_path_toString( path, buffer )
  call check(buffer == 'level1.level2.level3', &
    &        'converting path into string')

  call aot_path_delNode( path )

  call aot_path_toString( path, buffer )
  call check(buffer == 'level1.level2', &
    &        'converting path into string after deleting last node')

  ! Does it return an empty buffer when the buffer is too short?
  shortBuffer = 'test'
  call aot_path_toString( path, shortBuffer )
  call check(shortBuffer == '', 'buffer cleared when result is too long')

  ! Positional first node
  call aot_init_path(path)
  call aot_path_addNode( me = path, NodeType = 'table', pos = 3 )
  call aot_path_toString( path, buffer )
  call check(buffer == '[3]', 'positional first node converted correctly')
  call aot_fin_path(path)

  ! Reinitializing an existing path must release its old nodes.
  call aot_init_path(path)
  call aot_path_addNode( me = path, NodeType = 'table', key = 'old' )
  call aot_init_path(path)
  call aot_path_addNode( me = path, NodeType = 'table', key = 'new' )
  call aot_path_addNode( me = path, NodeType = 'table' )
  call aot_path_toString( path, buffer )
  call check(buffer == 'new', 'reinitialization clears previous path')
  call check(buffer == 'new', 'node without pos/key is ignored')

  ! Copy and self-assignment behavior
  call aot_path_addNode( me = path, NodeType = 'table', key = 'child' )
  path_copy = path
  call aot_path_toString( path_copy, buffer )
  call check(buffer == 'new.child', 'path copy preserves nodes')
  path = path
  call aot_path_toString( path, buffer )
  call check(buffer == 'new.child', 'self-assignment preserves path')
  call aot_init_path(path_copy)
  path = path_copy
  call aot_path_toString( path, buffer )
  call check(buffer == '', 'copy from empty path clears nodes')
  call aot_fin_path(path)
  call aot_fin_path(path_copy)

  ! Deleting the last node then re-adding a node must not use dangling memory.
  call aot_init_path(path)
  call aot_path_addNode( me = path, NodeType = 'table', key = 'only' )
  call aot_path_delNode( path, emptied )
  call check(emptied, 'deleting last node reports empty path')
  call aot_path_addNode( me = path, NodeType = 'table', key = 'again' )
  call aot_path_toString( path, buffer )
  call check(buffer == 'again', 'adding after emptying path works')
  call aot_fin_path(path)

  ! Empty path should not dereference a null node.
  call aot_init_path(path)
  call aot_path_open(me = path, conf = conf, thandle = thandle)
  call check(thandle == 0, 'empty path opens no table')
  call aot_path_open(me = path, conf = conf, fun = fun)
  call check(fun%handle == 0, 'empty path opens no function')

  ! Lua-backed path tests
  call create_script('aot_path_test_config.lua')

  ! Nested table path, including the final node.
  call aot_init_path(path, 'aot_path_test_config.lua')
  call aot_path_addNode(me = path, NodeType = 'table', key = 'root')
  call aot_path_addNode(me = path, NodeType = 'table', key = 'inner')
  call aot_path_open(me = path, conf = conf, thandle = thandle, &
    &                openLua = .true.)
  call check(thandle > 0, 'open nested table path')
  if (thandle > 0) then
    call aot_table_get_val(L = conf, thandle = thandle, key = 'value', &
      &                    val = value, ErrCode = iError)
    call check(iError == 0 .and. value == 42, &
      &        'read value through opened path')
  end if
  call aot_path_close(me = path, conf = conf, closeLua = .true.)
  call check(.not. flu_isopen(conf), 'closeLua closes nested table config')

  ! Single-node table path.
  call aot_init_path(path, 'aot_path_test_config.lua')
  call aot_path_addNode(me = path, NodeType = 'table', key = 'root')
  call aot_path_open(me = path, conf = conf, thandle = thandle, &
    &                openLua = .true.)
  call check(thandle > 0, 'open single-node table path')
  call aot_path_close(me = path, conf = conf, closeLua = .true.)

  ! Nested function path.
  call aot_init_path(path, 'aot_path_test_config.lua')
  call aot_path_addNode(me = path, NodeType = 'table', key = 'root')
  call aot_path_addNode(me = path, NodeType = 'function', key = 'f')
  call aot_path_open(me = path, conf = conf, fun = fun, openLua = .true.)
  call check(fun%handle > 0, 'open nested function path')
  call aot_path_close(me = path, conf = conf, fun = fun, closeLua = .true.)
  call check(.not. flu_isopen(conf), 'closeLua closes function config')

  ! Global function path.
  call aot_init_path(path, 'aot_path_test_config.lua')
  call aot_path_addNode(me = path, NodeType = 'function', key = 'topfun')
  call aot_path_open(me = path, conf = conf, fun = fun, openLua = .true.)
  call check(fun%handle > 0, 'open global function path')
  call aot_path_close(me = path, conf = conf, fun = fun, closeLua = .true.)
  call check(.not. flu_isopen(conf), 'closeLua closes global function config')

  call aot_fin_path(path)

  open(unit=24, file='aot_path_test_config.lua', status='old')
  close(unit=24, status='delete')

  call check_summary()

contains

  subroutine create_script(filename)
    character(len=*) :: filename

    open(file=trim(filename), unit=22, action='write', status='replace')
    write(22,*) 'root = {'
    write(22,*) '  inner = { value = 42 },'
    write(22,*) '  f = function(x) return x * 2 end'
    write(22,*) '}'
    write(22,*) 'topfun = function(x) return x + 1 end'
    close(22)
  end subroutine create_script

end program aot_path_test
