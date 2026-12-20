// Copyright (c) 2012-2013, 2015, 2026 Harald Klimach <harald@klimachs.de>
//
// Parts of this file were written by Harald Klimach for German Research School
// of Simulation Sciences and University of Siegen.
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
// IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
// DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
// OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE
// OR OTHER DEALINGS IN THE SOFTWARE.
// *************************************************************************** !

#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include "lua.h"

typedef struct
{
  size_t length;
  size_t space;
  char *container;
} charbuf;

// Writer to use during lua_dump.
static int buf_writer(lua_State *L, const void* p, size_t sz, void* ud)
{
  charbuf *dat;
  const char *buf;
  size_t new_space;
  char *new_container;

  (void)L;
  dat = (charbuf *)ud;
  if (dat == NULL) return -10;
  if (sz == 0) return 0;  /* end-of-dump signal; p may be NULL */
  if (p == NULL) return -10;
  if (sz > (size_t)-1 - dat->length) return -11;

  buf = (const char *)p;

  if ( sz + dat->length > dat->space ) {
    new_space = dat->space;
    while (new_space < sz + dat->length) {
      if (new_space > ((size_t)-1) / 2) {
        new_space = sz + dat->length;
        break;
      }
      new_space *= 2;
    }
    new_container = (char *)realloc(dat->container, new_space);
    if (new_container == NULL) return -10;
    dat->container = new_container;
    dat->space = new_space;
  }

  // Append the data to write into the buffer.
  memcpy(dat->container + dat->length, buf, sz);
  dat->length += sz;
  return 0;
}


// Wrapper around lua_dump to write into a memory buffer.
// Return Fortran friendly arguments.
const char* dump_lua_toBuf(lua_State *L, int *length, int *ierr)
{
  charbuf dat;
  char *buf;
  int errcode;

  if (length != NULL) *length = 0;
  if (ierr != NULL) *ierr = 0;

  dat.length = 0;
  dat.space = 1024;
  dat.container = (char *)malloc(dat.space);
  if (dat.container == NULL) {
    if (ierr != NULL) *ierr = -10;
    return NULL;
  }

  errcode = lua_dump(L, buf_writer, &dat, 0);
  if (errcode != 0) {
    free(dat.container);
    if (ierr != NULL) *ierr = errcode;
    return NULL;
  }

  if (dat.length > (size_t)INT_MAX) {
    free(dat.container);
    if (ierr != NULL) *ierr = -12;
    return NULL;
  }

  buf = (char *)malloc(dat.length > 0 ? dat.length : 1);
  if (buf == NULL) {
    free(dat.container);
    if (ierr != NULL) *ierr = -10;
    return NULL;
  }
  if (dat.length > 0) {
    memcpy(buf, dat.container, dat.length);
  }
  if (length != NULL) *length = (int)dat.length;
  free(dat.container);
  return buf;
}
