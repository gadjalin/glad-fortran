# glad-fortran

&nbsp;&nbsp; *"I think you underestimated the problem..."*

&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp; *"That's what I do... And then I figure out."*

---

## Description

Fortran generator extension for [glad2](https://github.com/Dav1dde/glad).

Glad2 fetches the latest official specification of OpenGL (and many of its
extensions) and uses python to generate interfaces.

This extension is the only available tool capable of producing complete, modern Fortran interfaces for the
latest version of OpenGL and its extensions (as far as I know).

Support for other specifications than OpenGL (EGL, GLES, etc) may be done on request.
The generated Fortran code requires at least Fortran 2018 and a preprocessor to compile.

## Examples

```fortran
program gl_glfw
    ! Fortran bindings for GLFW: https://github.com/AarnoldGad/glf90w
    use glf90w
    ! OpenGL core profile generated using: glad --api gl:core=3.3 --out-path . fortran
    use gl

! Required for a few platform-dependent type definitions
#include "glad/types.h"

    implicit none
    ! ...

    window = glfwCreateWindow(800, 600, 'GLF90W Basic App')
    call glfwMakeContextCurrent(window)

    if (gladLoadGL(glfwGetProcAddress) == 0) stop 'Failed to initialise OpenGL context!'

    ! ...

end program gl_glfw
```

Full example can be found in [gl\_glfw.F90](./examples/gl_glfw.F90).

## Notes

### General considerations

One complication when interfacing C code with Fortran is pointers. Fortran
pointers work very differently from C, and OpenGL uses many pointers for
different purposes. These pointers can be used as input for scalars or arrays,
and of unknown types (i.e. as `void*`), or to instead return data to the caller.
All of these cases are well defined in Fortran and can cause interfaces to look quite different,
but the intent of the C functions is not always clear.

The goal of this module is to provide "Fortran-ic" interfaces to OpenGL as much
as possible. Thus, I want to keep the user from having to mess with the
`iso_c_binding` module as much as possible, but defining clear use cases for
each OpenGL function and have interfaces handle all the corner cases properly
would take too much time and effort, so I instead rely on simple rules and some concessions.

The sections below describe every case where a call does not look like in C.

### Loading OpenGL

`gladLoadGL` takes a Fortran function that returns the address of an OpenGL function from its
name, such as `glfwGetProcAddress` from [glf90w](https://github.com/AarnoldGad/glf90w).
A custom loader must have this interface (`GLADloadfunc`), the name is given without a null
character:

```fortran
function my_loader(name) result(addr)
    character(len=*, kind=c_char), intent(in) :: name
    type(c_funptr) :: addr

    addr = my_get_proc_address(name // c_null_char) ! e.g. a C function taking a const char*
end function my_loader
```

Like in C, `gladLoadGL` must be called after a context has been made current. It returns the
version of the context as `major*10000 + minor` (`0` on failure), and only loads the functions of
the OpenGL versions and extensions supported by the context. The supported versions and
extensions can then be checked with `logical` flags named like in C:

```fortran
integer :: version

version = gladLoadGL(glfwGetProcAddress)
if (version == 0) stop 'Failed to load OpenGL'
print *, 'OpenGL ', gladVersionMajor(version), '.', gladVersionMinor(version)

if (GLAD_GL_VERSION_4_3) call glDispatchCompute(nx, ny, 1)
if (GLAD_GL_KHR_debug) call glDebugMessageCallback(debug_callback)
```

The functions that are not supported (or could not be loaded) are `null()`, which can also be
checked with `associated(glad_<name>)` (see [Calling the C functions directly](#calling-the-c-functions-directly)).
Calling `gladLoadGL` again (e.g. for another context) reloads everything.
On Windows, `wglGetProcAddress` does not return the OpenGL 1.1 functions (`glClear`,
`glGetString`, ...), so a custom loader must then fall back to `GetProcAddress` on
`opengl32.dll` (GLFW already does this).

### Types and kinds

The OpenGL types are kind parameters with the same name (`integer(kind=GLuint)`,
`real(kind=GLfloat)`, literals like `1024_GLsizeiptr` or `0.5_GLdouble`). Unlike C, there is no
implicit conversion when calling a function: the arguments must have exactly the right kind,
otherwise the call does not compile. Default integers and reals usually are `GLint`, `GLuint`,
`GLenum`, `GLsizei` and `GLfloat` (unless compiling with options like `-fdefault-integer-8`), but
the following need care:

- `GLsizeiptr` and `GLintptr` are 64 bits (e.g. the size of `glBufferData`, the offset and
  length of `glMapBufferRange`). As an exception, a generic interface is generated for these
  functions so that both 32-bit and 64-bit integers are accepted (e.g. default integers,
  `c_sizeof(...)` or `GLsizeiptr` variables), in any combination:
  `glMapBufferRange(GL_ARRAY_BUFFER, 0, c_sizeof(v), GL_MAP_WRITE_BIT)`.
- `GLuint64` (e.g. the timeout of `glClientWaitSync`) and `GLdouble` (the `*d` functions).
- Fortran has no unsigned integers, so the unsigned types are signed kinds of the same size:
  values of at least 2^31 for `GLuint` (or 128 for `GLubyte`) appear negative. For example,
  `GL_INVALID_INDEX` is `-1` (comparisons still work), and the bytes of an image read into an
  `integer(kind=GLubyte)` array can be converted with `iand(int(b), 255)`.
- `GLboolean` is an integer, not a `logical`: compare with `GL_TRUE` and `GL_FALSE`
  (`if (glIsEnabled(GL_DEPTH_TEST) == GL_TRUE)`), see also [Known limitations](#known-limitations).
- Opaque pointer types (`GLsync`, `GLeglImageOES`, `GLeglClientBufferEXT`) are `type(c_ptr)`.
- `GLhandleARB` (`ARB_shader_objects`) is platform-dependent, declare it as `type(GLhandleARB)`
  after `#include "glad/types.h"`.

The enumerations (`GL_*`) are named constants of kind `c_int`, or `c_int64_t` for 64-bit values
(e.g. `GL_TIMEOUT_IGNORED`).

### Passing arrays

Pointer arguments to data (e.g. `const GLfloat*`, `GLint*` or `const void*`)
are generated as assumed-rank dummy arguments (`dimension(..)`). This means that
scalars, array elements and whole arrays of any rank can be passed directly, and the
C function receives the address of the first element in all cases:

```fortran
real(kind=GLfloat), dimension(3) :: v
real(kind=GLfloat), dimension(4,4) :: mvp
integer(kind=GLint) :: major
! ...

call glVertex3fv(v)
call glVertex3fv(v(1)) ! Also works, same as above
call glUniformMatrix4fv(loc, 1, GL_FALSE, mvp)
call glGetIntegerv(GL_MAJOR_VERSION, major)
```

Arrays of derived types (e.g. interleaved vertex data) can be passed in the same way,
as long as the derived type matches the expected memory layout (use `bind(C)` types to be safe).

Fortran arrays are stored column by column, which is the order OpenGL expects for matrices:
`mvp(i,j)` is the element at row `i` and column `j`, passed with `transpose = GL_FALSE` (in
C, matrices written as `float m[4][4]` are instead stored row by row). Indices given to or
returned by OpenGL stay 0-based (e.g. `glGetStringi(GL_EXTENSIONS, i)` for `i` from `0`
to `n-1`, attribute locations, `GL_TEXTURE0 + i`).

The data must be contiguous in memory. If a non-contiguous array is passed (e.g. `v(1:n:2)`),
the compiler creates a contiguous temporary copy that only exists for the duration of the
call. This is fine for functions that read or write the data immediately (like `glBufferData`
or `glGetIntegerv`), but not for functions where GL keeps the pointer for later use, such as
client-side vertex arrays (`glVertexAttribPointer` without a bound buffer in the compatibility
profile).

Do not pass a `type(c_ptr)` variable to these arguments to mean "the memory it points to":
the argument receives the address of the variable itself, so use the actual data instead
(or call the C function directly, see below). Because of a bug in gfortran (from at least
version 11 up to 16), such code silently gives different results between compilers:

```fortran
type(c_ptr) :: p
real(kind=GLfloat), dimension(:), pointer :: fp

p = glMapBufferRange(GL_ARRAY_BUFFER, 0, n, GL_MAP_READ_BIT)
call glBufferSubData(GL_COPY_WRITE_BUFFER, 0, n, p)  ! Wrong, do not do this

call c_f_pointer(p, fp, [n/4])
call glBufferSubData(GL_COPY_WRITE_BUFFER, 0, n, fp) ! Correct
```

A few `void*` arguments are not pointers to data but opaque handles or values, they are
instead passed as `type(c_ptr)` as is: the `userParam` of `glDebugMessageCallback`
(e.g. `c_loc(obj)`, given back to the callback), the `ptr` of `glObjectPtrLabel` and
`glGetObjectPtrLabel` (a `GLsync`), and the handles of the Win32 memory/semaphore import and
`NV_vdpau_interop` functions.

Pointers to pointers are passed as `type(c_ptr)`: as a scalar for outputs (e.g. `glGetPointerv`),
and as a rank-1 array for inputs (e.g. the `indices` of `glMultiDrawElements`, use
`transfer(int(offset, kind=c_intptr_t), c_null_ptr)` for offsets in a bound buffer).

### Null pointers and optional arguments

Pointer arguments (data, outputs, callbacks and handles) are optional: omitting one passes a
null pointer, like `NULL` in C. The arguments after an omitted one must then be given by
keyword, using the parameter names of the OpenGL specification:

```fortran
call glBufferData(GL_ARRAY_BUFFER, 1024, usage=GL_DYNAMIC_DRAW)                ! data = NULL
call glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, w, h, 0, GL_RGBA, GL_UNSIGNED_BYTE) ! pixels = NULL
call glShaderSource(shader, size(src), src)                                     ! length = NULL
call glGetShaderInfoLog(shader, len(log), infoLog=log)                           ! length = NULL
```

Strings and [buffer offsets](#buffer-offsets) are not optional.

### Strings

Input strings (`const GLchar*`) are given as normal Fortran strings, trailing blanks are
removed and a null character is added. Arrays of strings (`const GLchar* const*`, e.g.
`glShaderSource`) are given as arrays of Fortran strings, each element is trimmed in the same
way. Note that OpenGL concatenates the elements, so lines of a shader source need a
`new_line('a')` at their end.

Output strings (e.g. `glGetShaderInfoLog`) are written into a Fortran string of length at
least `bufSize`. OpenGL writes a null character after the text, the actual length of the text
is returned in the `length` argument:

```fortran
character(len=1024) :: log
integer(kind=GLsizei) :: length

call glGetShaderInfoLog(shader, len(log), length, log)
print *, log(1:length)
```

`glGetString` and `glGetStringi` return a copy of the string as a Fortran allocatable
string, which is empty if OpenGL returns a null pointer (e.g. on errors).

### Buffer offsets

Some functions take a `const void*` that is, in modern OpenGL, an offset (in bytes) into the
currently bound buffer object rather than a pointer to client memory. This is the case of
`glVertexAttribPointer` (and its `I`/`L` variants), the `glDrawElements` family, the `*Indirect`
draw functions, and the legacy `gl*Pointer` functions.

For these functions, a generic interface is generated so that the offset can be given directly
as an integer (of 32 or 64 bits), like `(void*)offset` in C:

```fortran
type, bind(C) :: vertex
    real(kind=GLfloat) :: pos(3), uv(2)
end type vertex
type(vertex) :: v
! ...

call glVertexAttribPointer(0, 3, GL_FLOAT, GL_FALSE, int(c_sizeof(v)), 0)
call glVertexAttribPointer(1, 2, GL_FLOAT, GL_FALSE, int(c_sizeof(v)), 3*c_sizeof(v%pos(1)))
call glDrawElements(GL_TRIANGLES, 6, GL_UNSIGNED_INT, 0)
```

The offset argument can also be a `type(c_ptr)`, which is passed as is to OpenGL. This is
needed for client-side arrays in the compatibility profile (e.g. `c_loc(array)`, the array must then
have the `target` attribute and stay alive as long as OpenGL uses it).

Unlike other pointer arguments, the offset argument is not optional: pass `0` instead of omitting it.

### Returned pointers

Functions returning a pointer to memory (`glMapBuffer`, `glMapBufferRange`,
`glMapNamedBuffer`, ...) return a `type(c_ptr)`, which can be turned into a Fortran pointer
with `c_f_pointer`:

```fortran
real(kind=GLfloat), dimension(:), pointer :: mapped

call c_f_pointer(glMapBufferRange(GL_ARRAY_BUFFER, 0, 4*n, &
                                  GL_MAP_WRITE_BIT), mapped, [n])
mapped(:) = 0.0
if (glUnmapBuffer(GL_ARRAY_BUFFER) /= GL_TRUE) print *, 'Buffer data was lost'
```

`glFenceSync` returns a `GLsync`, which is a `type(c_ptr)`. `glGetVkProcAddrNV` returns a
procedure pointer.

### Callbacks

The callback given to `glDebugMessageCallback` must be a `bind(C)` procedure with exactly the
interface of `GLDEBUGPROC` (all arguments by value except `message`, no `intent`). `message` is
an array of characters, not a Fortran string, and `userParam` is given back as passed to
`glDebugMessageCallback` (see [Passing arrays](#passing-arrays)):

```fortran
subroutine debug_callback(source, type, id, severity, length, message, userParam) bind(C)
    integer(kind=GLenum), value :: source, type, severity
    integer(kind=GLuint), value :: id
    integer(kind=GLsizei), value :: length
    character(len=1, kind=GLchar), dimension(*) :: message
    type(c_ptr), value :: userParam

    print '(*(a))', message(1:length)
end subroutine debug_callback

! ...
call glDebugMessageCallback(debug_callback)              ! userParam = NULL
call glDebugMessageCallback(debug_callback, c_loc(obj))  ! obj must have the target attribute
```

### Calling the C functions directly

The Fortran wrappers cannot cover every possible use of every pointer argument. If a wrapper does
not fit a particular use case (e.g. passing an offset to `glTexImage2D` or `glReadPixels` while a
pixel unpack or pack buffer is bound), the loaded C function can be called directly through its
procedure pointer, prefixed with `glad_`. These take the C types from `iso_c_binding` (pointers
are passed as `type(c_ptr)` by value, input strings must end with a null character, e.g.
`'name' // c_null_char`):

```fortran
call glad_glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, w, h, 0, GL_RGBA, GL_UNSIGNED_BYTE, &
                       transfer(0_c_intptr_t, c_null_ptr))
```

These pointers are `null()` until `gladLoadGL` is called, and remain `null()` for functions that
are not supported by the context or could not be loaded, which can be checked with
`associated(glad_glTexImage2D)`.

### Testing

As said, there are many functions in the OpenGL specification (especially
including all the extensions), and each may use or interpret parameters in a
different way. This generator is made to be very generic and has not been properly
tested yet. The generated C interfaces are expected to work no matter what because OpenGL functions only
use simple types in their signatures. However, the Fortran wrappers
may produce unexpected results (in particular when the C function is taking pointers) if
some corner case has not been handled or predicted. That is, until it has been
tested at least once, which I have not done for most of these functions.

So please, if you find something unexpected when calling some OpenGL function
(again, be on the lookout for those taking pointers) from Fortran, make sure to
test it in C or by calling the C interface directly from the Fortran module.
And then open an issue on the github repository.

### Known limitations

- Functions where GL keeps the pointer for later use (client-side vertex arrays, `glSelectBuffer`,
  `glFeedbackBuffer`) need a contiguous array that stays alive until GL is done with it, see
  [Passing arrays](#passing-arrays).
- The font name of the `NV_path_rendering` functions (`fontName` of `glPathGlyphsNV`,
  `glPathGlyphRangeNV`, ...) is a `const void*`, so no null character is added: append
  `c_null_char` yourself.
- Fortran names are limited to 63 characters, so the few enumerations with a longer name (e.g.
  `GL_FRAGMENT_SHADING_RATE_ATTACHMENT_WITH_DEFAULT_FRAMEBUFFER_SUPPORTED_EXT`) are left out of
  the module, with a warning when generating it. Their value is written in a comment in the
  generated file instead.
- `GL_TRUE` and `GL_FALSE` are of kind `GLboolean`. Where a `GLint` is expected (e.g.
  `glProgramParameteri`, `glPixelStorei`, `glUniform1i`), use `int(GL_TRUE, GLint)`.
- On macOS, `GLhandleARB` (`ARB_shader_objects` only) is defined in `glad/types.h` depending on
  `__APPLE__`, which gfortran does not define. The CMake config adds it, otherwise compile with
  `-D__APPLE__` (both the module and the code including `glad/types.h`).

## Credits

- [Gaétan J.A.M. Jalin](https://github.com/AarnoldGad): [glad-fortran](https://github.com/AarnoldGad/glad-fortran)
- [David Herberth](https://github.com/Dav1dde): [glad](https://github.com/Dav1dde/glad)

## License

See [LICENSE](/LICENSE).
cf. [glad](https://github.com/Dav1dde/glad) for details on the license of the generated code.

