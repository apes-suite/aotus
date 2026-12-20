title: Overview

*Avanced Options in Tables and Universal Scripting*

![Aotus](logo.svg)

This is a Fortran wrapper for the [Lua](http://www.lua.org) scripting language,
dedicated to enable flexible configuration of Fortran applications with this
full fledged scripting language.
Aotus is also the [Night monkey](http://en.wikipedia.org/wiki/Night_monkey)
(living in south america).
Thus, it can be understood to be interacting with the moon (Lua, provided by
Pontifical Catholic University of Rio de Janeiro in Brazil) and providing the
means to retrieve data from its scripts.

![Powered by Lua](powered-by-lua.gif)

The most prominent data structure in Lua are tables, which provide the
possibility to store complex data structures.
Thus, the configuration is usually done by global variables in the Lua script or
tables.

Aotus provides several layers, encapsulating the bare Lua C-API:

 * [[lua_fif]]: this just provides the ISO_C_BINDING interface declarations to
   the Lua API
 * [[flu_binding]]: this is the actual Fortran binding wrapped around lua_fif,
   to provide a more Fortran like interface. Especially the **flu_state** type
   is declared, which maintains the handle for the Lua context.
 * [[aot_table_module]]: provides some convenience functions to work on Lua
   tables in Fortran
 * [[aot_fun_module]]: provides some convenience functions to work with Lua
   functions in Fortran
 * [[aotus_module]]: provides the high end level to easily retrieve data from a
   Lua script
 * [[aot_vector_module]]: allows the direct reading of values into arrays of
   rank 1
 * [[aot_out_module]]: allows [output](Output.html) of Fortran values into
   nested Lua tables
 * [[aot_err_module]]: provides the `aoterr_*` constants and the Lua error
   handler
 * [[aot_references_module]]: stores and restores references to Lua objects

Optional convenience modules for quadruple and extended-double precision are
provided when the compiler supports those kinds:
[[aot_quadruple_top_module]], [[aot_quadruple_table_module]],
[[aot_quadruple_vector_module]], [[aot_quadruple_fun_module]],
[[aot_quadruple_out_module]], and their `aot_extdouble_*` counterparts.
Lua itself only stores numbers in double precision, so these interfaces convert
values when reading from and writing to Lua.

The library can be compiled by various modern Fortran compilers as outlined in
[Compiler Support](CompilerSupport.html).

**An example, showing the usage of this library in a Fortran application, is
given in aotus_sample.f90. You can find it in the *build* directory. The
corresponding Lua script is given in config.lua, which you can find in the
*sample* directory**

Note on usage in parallel environments: Aotus itself is not providing parallel
facilities. But it can be nicely used in parallel aswell. However, for
massively parallel systems, it is advisable to minimize the access to config
files. To avoid excessive filesystem meta accesses it is recommended to
load required files only on one process.
An implementation of this for MPI can be found in TreElMs
[distconf](https://apes-suite.org/treelm/proc/tem_open_distconf_array.html).


Reading a Lua Script
--------------------

You need a handle for the Lua context of type [[flu_state]]. You can get that by
opening and processing a Lua script with [[open_config_file]]:

    :::fortran
    call open_config_file(L, filename, errCode, errString)

Instead of reading a script from a file, you can also execute a string directly
by using [[open_config_chunk]] with the same interface, but replacing the
filename with the chunk of Lua code to be executed.
The arguments errCode and errString are optional and return errors, which might
occur while loading or executing the Lua code.

It is also possible to load already processed scripts in byte code by using the
[[open_config_buffer]] routine, which expects an array of characters with the
script in byte code.

The optional `buffer` argument of [[open_config_file]] returns the compiled
script as a `cbuf_type` before it is executed. To read a file into a compiled
buffer without executing it, use [[aot_file_to_buffer]]:

    :::fortran
    call aot_file_to_buffer(filename, buffer, errCode, errString)

Such a buffer can be executed later with [[open_config_buffer]], or registered
under a module name in Lua's `package.loaded` table with [[aot_require_buffer]]:

    :::fortran
    call aot_require_buffer(L, buffer, modname)

In the end, after getting all configuration values, close it again with
[[close_config]]:

    :::fortran
    call close_config(L)

### Error handling

Routines that load or execute Lua code and [[aot_fun_do]] report failures
through the optional `ErrCode` and `ErrString` arguments. If both are omitted,
the error is printed and program execution stops. If at least one of them is
provided, [[aot_err_handler]] removes the error object from the Lua stack and
returns its description; non-string error objects produce a fallback message.
The `ErrCode` value is zero on success and nonzero on failure (for example, an
invalid function handle in [[aot_fun_do]] returns -1).

Retrieving Variables from the Script
------------------------------------

From configuration files you usually want to obtain some parameters to steer
your application. The most important interface for this functionality is
[[aot_get_val]], it is a generic interface to different functions, which allow
you to obtain global values, values within tables and complete vectors as
tables. Sometimes, especially in the context of evaluating functions, you might
also need [[aot_top_get_val]], which always tries to obtain the topmost value
on the Lua stack.

The [[aot_get_val]] interface is provided by the [[aotus_module]] and
generically looks like this:

    :::fortran
    call aot_get_val(val=val, ErrCode=errCode, L=L, key=key, default=default)

Where:

* **val**: is the variable the value should be stored in. Supported scalar
  types are integers of the default and long integer kinds, single- and
  double-precision reals (plus optional extended-double and quadruple
  convenience interfaces when available), logicals, strings, and
  `type(c_ptr)` values for userdata. Complex numbers are not supported.
* **errCode**: Returns an error code with various bits set for different errors,
  which might happen while retrieving the variable.
  They can be checked by btest, and the different error codes are encoded in
  parameters:
    * **aoterr_fatal**: Something went irrecoverably wrong
    * **aoterr_nonExistent**: The requested variable is not set in the Lua script
    * **aoterr_wrongType**: The requested variable in the Lua script does not meet
      the requested data type
    * For example you can check for a fatal error by using
      *btest(errCode, aoterr_fatal)*
* **L**: is the Lua context of type flu_state
* **key**: is a string identifying the variable you want to retrieve
* _optional_ **default**: A default value to put into the variable, if the
  variable is not provided in the Lua script or cannot be represented in the
  requested type. Error bits from the failed read remain set.

In general we get the following shape for the interface:

    :::fortran
    call aot_{top}_get_val(<outputs>, <id>, default)

Where *outputs* is: **val** and **errCode** and *id* is at least the Lua
context (**L**) for the *aot_top* variant. For global variables there has
to be a **key** in the *id* and for tables there has to be a **thandle**.
In tables the **key** might be replaced by a **pos** argument.

### Tables

The interface to work with tables is trying to resemble IO, thus you could think
of a table as a file, which you can open and read values out of by
referencing its unit (handle).
Opening and closing tables is provided by the [[aot_table_module]].

To work with a table, you first need to get a handle to identify the table.
For globally defined tables this can be done by using

    :::fortran
    call aot_table_open(L=L, thandle=thandle, key=key)

Where:

* **L**: is the Lua context of type flu_state
* **thandle**: a handle to reference this table
* **key**: is the name of the globally defined table to retrieve

For a table within an already opened table use:

    :::fortran
    call aot_table_open(L=L, parent=parent, thandle=thandle, &
      &                 key=key, pos=pos)

Where the additional arguments are:

* **parent**: the handle of the table, which this table should be looked up in
* _optional_ **pos**: Referring to the table to retrieve by position instead of
  name, it is optional as well as the **key**, and one of them has to be present

The handle will be 0, if the variable does not exist, or is not a table.
After you have the handle to the table, you can access its components with

    :::fortran
    call aot_table_get_val(val, errCode, L, thandle, key, pos, default)

Which is essentially the same interface as for global variables, except for
the optional argument **pos**, by which the unnamed entries in the table are
accessible by their position and the handle to the table, where the component
is to be looked up.
Both **pos** and **key** are optional, providing the ability to access the
variables either purely by their order, or their name.
If both are provided, the key takes precedence.
The handling of positional or named addressing is a little bit similar to
the Fortran convention, that is, as soon as there is a named component in the
table, all following components should also be named. Positional references are
only valid up to this position.

After all values are read from the table, the table should be closed again by
calling

    :::fortran
    call aot_table_close(L, thandle)

Values can also be written into a table with [[aot_table_set_val]], or by
moving the value currently on top of the Lua stack into the table with
[[aot_table_set_top]]:

    :::fortran
    call aot_table_set_val(val=val, L=L, thandle=thandle, key=key, pos=pos)
    call aot_table_set_top(L, thandle, key=key, pos=pos)

For both routines `key` takes precedence over `pos`, and at least one of them
should be provided. When `key` or `pos` is given and `thandle` is a valid table
below the top of the stack, `aot_table_set_top` consumes the top stack value;
otherwise it does nothing.

A uniform one-dimensional Fortran array can be turned into a new Lua table with
[[aot_table_from_1Darray]]:

    :::fortran
    call aot_table_from_1Darray(L, thandle, val)

The returned `thandle` refers to the newly created table.

The remaining table helpers allow checking and traversing tables:

* [[aot_exists]] returns true if the entry addressed by `thandle`, `key`, or
  `pos` exists and is not nil.
* [[aot_table_top]] returns a handle when the top stack entry is a table, and
  0 otherwise (popping a non-table top entry).
* [[aot_table_first]] pushes the first key-value pair of a table onto the stack
  and returns true if the table is non-empty; further entries can be visited
  with `flu_next`.
* [[aot_table_length]] returns the number of entries in a table.
* [[aot_table_push]] pushes the entry addressed by `thandle`, `key`, or `pos`
  onto the stack. If `thandle` is absent, `key` refers to a global variable;
  passing only `pos` is invalid and pushes nil. It is also available under the
  alias [[aot_push]]; the optional `toptype` argument returns the Lua type of
  the pushed value.

### Type dependent actions

Sometimes there might be different types possible for a given setting, and
different actions need to be taken for each possible type.
In this case you might first want to check the type of a given variable
before proceeding and reading the actual value.
This can be achieve by [[aot_type_of]], which is a function that will
put the requested variable onto the top of the stack and return the
Lua data type of it:

    :::fortran
    luatype = aot_type_of(L=L, thandle=thandle, key=key, pos=pos)

With:

* **L**: is the Lua context
* **thandle**: handle of the parent table
* **key**: name of the Lua variable to get to the top of the stack
* **pos**: positional addressing of the variable inside thandle

Afterwards, the actual value can then be read by the corrsponding
[[aot_top_get_val]].

### Functions

Again functions try to resemble the usage of files, however in this case its
slightly more complicated, as you first need to "write" the input parameters
into the function, then execute it and finally retrieve the results.

To use a function, that is globally defined, open it with:

    :::fortran
    call aot_fun_open(L=L, fun=fun, key=key)

Where:

* **L**: is the Lua context
* **fun**: is the handle to the opened function
* **key**: is the name of the function you want to access

A function already on top of the stack can be opened with [[aot_fun_top]]:

    :::fortran
    fun = aot_fun_top(L)

If the top stack entry is not a function, the returned handle is 0.
The string returned by [[aot_fun_id]] identifies an opened function within a
Lua script.

A function can also be reopened from a stored Lua reference. Create a
reference with [[aot_reference_for]] (from a table entry or the top of the
stack) and pass it to [[aot_fun_open]]:

    :::fortran
    ref = aot_reference_for(L=L, thandle=thandle, key=key, pos=pos)
    call aot_fun_open(L=L, fun=fun, ref=ref)

The underlying reference can be put back on the top of the stack with
[[aot_reference_to_top]]. See [[aot_references_module]].

To access a function, which is within a table, use:

    :::fortran
    call aot_fun_open(L=L, parent=parent, fun=fun, key=key, pos=pos)

Where the additional arguments are:

* **parent**: the table handle of the table, the function should be looked up in
* _optional_ **pos**: Refer to the function by position instead of name (**key**
  is also optional)

After the function is opened, its arguments need to be filled with:

    :::fortran
    call aot_fun_put(L, fun, arg)

Where:

* **L**: Lua context
* **fun**: handle to the function to put the arguments in
* **arg**: argument to provide to the function

Overloads of [[aot_fun_put]] accept single- and double-precision real scalars
and one-dimensional arrays, as well as quadruple and extended-double values
when those precisions are available. To pass the value currently on top of the
Lua stack as the next argument, use [[aot_fun_put_top]]:

    :::fortran
    call aot_fun_put_top(L, fun)

When all arguments are written, the function needs to be executed with:

    :::fortran
    call aot_fun_do(L=L, fun=fun, nresults=nresults, &
      &             ErrCode=ErrCode, ErrString=ErrString)

Where:

* **L**: Lua context
* **fun**: opened function to execute
* **nresults**: number of results you want to retrieve from that function
* _optional_ **ErrCode**: error code from Lua if execution failed, or -1 for an
  invalid function handle
* _optional_ **ErrString**: description of the error if execution failed

If both error arguments are omitted, an execution error is printed and stops
program execution.

After the function is executed, the results can be read, using:

    :::fortran
    call aot_top_get_val(val, errCode, L, default)

Where:

* **val**: value to return
* **ErrCode**: an error code, if something went wrong
* **L**: Lua context
* _optional_ **default**: a default value to use, if no value can be retrieved

You will get the results in reversed order if there are multiple results.
That is, because the first call to [[aot_top_get_val]] will return the last result returned
by the function, the next the second last, and so on.

You may then go on and put new arguments into the function, execute
it and retrieve the corresponding results.

After you are done with the evaluation of the function it has to be closed
with:

    :::fortran
    call aot_fun_close(L, fun)

This should cover the most typical tasks for configurations.


### Vectors

In addition to the scalar retrieval routines, the [[aot_vector_module]]
provides generic interfaces for one-dimensional arrays. Supported element
types are integers (`int_k` and `long_k`), single- and double-precision reals
(with optional quadruple and extended-double convenience interfaces when
available), logicals, and strings. Complex and userdata vectors are not
supported.

There are two forms of the vector interface: fixed-size arrays and allocatable
arrays. Both follow the scalar interfaces for global variables and tables, so
they accept the same optional `thandle`, `key`, and `pos` arguments. As with
the scalar interfaces, keyword arguments should be used because the optional
arguments occur before later positional arguments:

#### Fixed-size vectors

For a preallocated vector, use:

    :::fortran
    call aot_get_val(val=val, ErrCode=errCode, L=L, key=key, default=default)

Where:

* **L**: is the Lua context of type flu_state
* **key**: is a string identifying the variable to retrieve
* **val(:)**: is the preallocated output array
* **errCode(:)**: has the same length as `val` and receives an error code for
  each component
* _optional_ **default(:)**: supplies fallback values for missing components;
  if it is longer than `val`, only the matching prefix is used
* optional **thandle** and **pos** select a vector inside a table instead of a
  global variable

For a table, entries are read up to `size(val)`. If the table is longer, extra
entries are ignored. If the table is shorter, components that can be covered by
`default` are filled from the default and marked `aoterr_NonExistent`; remaining
components are marked `aoterr_Fatal`. If no table is found, the default fills
the available components and the rest are marked as fatal/non-existent.

#### Allocatable vectors

For a vector whose size is determined by the Lua input, use allocatable output
and error-code arrays and provide the required `maxlength` argument:

    :::fortran
    call aot_get_val(val=val, ErrCode=errCode, maxlength=maxlength, &
      &              L=L, key=key, default=default)

Where:

* **val(:)**: is an allocatable array that is allocated by the routine
* **errCode(:)**: is an allocatable array allocated to the same length as `val`
* **maxlength**: is the required upper limit for the allocated length
* _optional_ **default(:)**: supplies fallback values and is clipped to
  `maxlength`
* **key**, **thandle**, and **pos** identify the variable as in the scalar and
  fixed-size interfaces

The behavior for allocatable vectors is:

* A Lua table is read up to `min(maxlength, table length)` entries. If the
  table is longer than `maxlength`, only the first `maxlength` entries are
  returned.
* If the Lua variable is a scalar of the correct type and `maxlength > 0`, a
  one-element array is allocated and filled. If `maxlength <= 0`, zero-sized
  arrays are returned.
* If the variable is missing, empty, or not a table and a `default` is
  provided, the default is returned with length `min(maxlength, size(default))`
  and components are marked `aoterr_NonExistent`. Without a default, zero-sized
  value and error arrays are returned.
* Defaults are used for the first `min(size(default), result length)` table
  components when entries are missing or cannot be converted to the requested
  type. Out-of-range table entries are not processed.

Error codes for vector components use the same bits as scalar reads:

* **aoterr_fatal**: something went irrecoverably wrong for this component
* **aoterr_nonExistent**: the requested component is not set in the Lua script
* **aoterr_wrongType**: the requested component in the Lua script does not
  match the requested data type

For example, a component can be checked with:

    :::fortran
    if (btest(errCode(i), aoterr_fatal)) then
      ...
    end if

The vector interfaces are also available through [[aot_table_get_val]] for
variables inside tables and through [[aot_top_get_val]] for vectors already on
top of the Lua stack.

Using Fortran Code in Lua Scripts
---------------------------------

Aotus also provides the interface to register functions in Lua to allow the
usage of your Fortran implementations in Lua.
A short description for this feature is provided in
[Using Fortran in Lua](FortranInLua.html).
