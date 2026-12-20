project: Aotus
summary: A Fortran wrapper around the C-API of Lua, for usage as configuration.
license: mit
src_dir: source
src_dir: LuaFortran
page_dir: doc_pages
output_dir: docu
project_website: https://apes-suite.org/aotus/
project_github: https://github.com/apes-suite/aotus
exclude: **/examples/test.f90
graph: true
display: public
display: protected
display: private
print_creation_date: True
sort: permission
source: true
externalize: true
author: APES Team
github: https://github.com/apes-suite

Advanced Options and Tables in Universal Scripting
==================================================

The Aotus library provides a Fortran wrapper around the C-API of the
[Lua](http://www.lua.org) scripting language, allowing a convenient usage of Lua
scripts as configuration files in Fortran applications.

**It is available for download from [Github](https://github.com/apes-suite/aotus).**

*This library is released under a simplified MIT licence,
 please have a look into the LICENSE file for details.*

Aotus is part of the [APES suite](https://apes-suite.org/).


How To Build
------------

[Waf](http://waf.io/) is the primary build and test system.

Run:

~~~~~~~~~~~{.sh}
./waf configure build
~~~~~~~~~~~

to build the Aotus library.
If you want to select a specific Fortran compiler, set the environment variable
*FC*.
And for a specific C compiler, set the environment variable *CC*.
The Fortran compiler flags are set with the help of fcopts, which provide
a set of compiler flag combinations for various compilers.
They are found in the `fortran_compiler.py` file in the root directory of the project.

By running:

~~~~~~~~~~~{.sh}
./waf --help
~~~~~~~~~~~

you get a list of available options to the waf script.

### Generating a Makefile

If you do not want to use waf for the actual compilation of the project,
you can generate a `Makefile` with waf by running the `dump` command.
To resemble more closely the usual auto-tool steps, there is a
`configure` script to run the configuration phase of waf and the
generation of the Makefile.
This will create a Makefile in the build subdirectory, so you can
compile aotus with:

~~~~~~~~~~~{.sh}
./configure
cd build
make
~~~~~~~~~~~

You can get a list of available options by running

~~~~~~~~~~~{.sh}
./configure --help
~~~~~~~~~~~


### Build with FPM

As an alternative to waf, the Aotus library can be built and installed with
[FPM](https://fpm.fortran-lang.org/). Waf remains the primary build and test
system; the FPM manifest covers library build and installation only.

To build the library:

~~~~~{.sh}
fpm build
~~~~~

To install the library and its module files:

~~~~~{.sh}
fpm install --prefix $HOME/aotus
~~~~~

FPM builds the bundled Lua library and the LuaFortran bindings through local
dependency packages. The Fortran compiler must support the real kinds used by
the quadruple and extended-double convenience modules. The complete unit test
suite is run with waf.

If you use FPM and waf in the same checkout, you can keep their build trees
separate by passing `--build-dir build_fpm` to FPM or setting `FPM_BUILD_DIR`.


What is Built
-------------

For your convenience the Lua library is included in version 5.5.1 (released
2026-08-03).
Its objects are completely gathered into the final *libaotus* library, so it is
only necessary to link against this single static library to gain the
configuration features of aotus in your Fortran application.
Due to the compiler specific module information required by any application
using the libaotus, the suggested approach to incorporate libaotus is to include
its building in the build process of the final application. This is straight
forward if waf is used for the complete project. But also in other build
environments it should not be too hard to make use of the generated *build*
directory.
Yet if you would rather install the *libaotus.a* and the module files into a
*$PREFIX* directory, you can make use of:

~~~~~~~~~~~{.sh}
./waf install
~~~~~~~~~~~

The default build process will also create some unit test executables and
execute them to ensure functionality of the various parts in the library.

The documentation can be built with
[FORD](https://github.com/Fortran-FOSS-Programmers/ford) by running:

~~~~~~~~~~~{.sh}
ford aot_mainpage.md
~~~~~~~~~~~

This will build a docu directory with the resulting documentation.
Note, that this requires
[FORD to be installed](https://github.com/Fortran-FOSS-Programmers/ford/wiki/Installation)
beforehand.
This documentation is also online available
[online](https://apes-suite.org/aotus/).

### Example

There is an example program built, called aotus_sample, which you will find in
the *build* directory.
It can be used with the provided *config.lua* in the *sample* directory, where
also the source of this small program is found.

Getting Started
---------------
The central module in this library is the [[aotus_module]].
Its documentation and the [Aotus overview](page/index.html) would be good
starting points.


Related Projects
----------------

Some projects with similar goals or related information:

* [f2k3-lua](https://github.com/MaikBeckmann/f2k3-lua/tree/simple)
* [FortLua](https://github.com/adolgert/FortLua)


License
=======

Aotus is licensed under the terms of the MIT license reproduced below.
This means that Aotus is free software and can be used for both academic and
commercial purposes at absolutely no cost. You are free to do with the code
whatever you want.
The only requirement is that some credit to the authors is given by putting this
copyright notice somewhere in your project.
The MIT license is chosen for full compatibility with Lua.

For the license of the underlying Lua library have a look at
http://www.lua.org/license.html.

---
See individual files for the respective copyright holders.

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.

---
