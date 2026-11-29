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

    if (.not. gladLoadGL(glfwGetProcAddress)) stop 'Failed to initialise OpenGL context!'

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

The data must be contiguous in memory. If a non-contiguous array is passed (e.g. `v(1:n:2)`),
the compiler creates a contiguous temporary copy that only exists for the duration of the
call. This is fine for functions that read or write the data immediately (like `glBufferData`
or `glGetIntegerv`), but not for functions where GL keeps the pointer for later use, such as
client-side vertex arrays (`glVertexAttribPointer` without a bound buffer in the compatibility
profile).

Do not pass a `type(c_ptr)` variable to these arguments to mean "the memory it points to":
the argument receives the address of the variable itself, so use the actual data instead
(or call the C function directly, see below). gfortran (at least up to version 16) also
gets this wrong and passes the value of a scalar `type(c_ptr)` instead of its address, so the
behaviour would not even be the same between compilers.

Pointers to pointers are passed as `type(c_ptr)`: as a scalar for outputs (e.g. `glGetPointerv`),
and as a rank-1 array for inputs (e.g. the `indices` of `glMultiDrawElements`, use
`transfer(int(offset, kind=c_intptr_t), c_null_ptr)` for offsets in a bound buffer).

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

### Calling the C functions directly

The Fortran wrappers cannot cover every possible use of every pointer argument. If a wrapper does
not fit a particular use case (e.g. passing an offset to `glTexImage2D` while a pixel unpack buffer
is bound), the loaded C function can be called directly through its procedure pointer, prefixed
with `glad_`. These take the C types from `iso_c_binding` (pointers are passed as `type(c_ptr)`
by value):

```fortran
call glad_glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, w, h, 0, GL_RGBA, GL_UNSIGNED_BYTE, &
                       transfer(0_c_intptr_t, c_null_ptr))
```

These pointers are `null()` until `gladLoadGL` is called, and remain `null()` for functions that
could not be loaded, which can be checked with `associated(glad_glTexImage2D)`.

### Testing

As said, there are many functions in the OpenGL specification (especially
including all the extensions), and each may use or interpret parameters in a
different way. This generator is made to be very generic and has not been properly
tested yet. The generated C interfaces are expected to work no matter what because OpenGL functions only
use simple types in their signatures. However, the Fortran wrappers
may produce unexpected results (in particular when the C function is taking pointers) if
some corner case has not been handled or predicted. That is, until it has been
tested at least once, which I have not done for most of these functions.

So please, if you find something unepected when calling some OpenGL function
(again, be on the lookout for those taking pointers) from Fortran, make sure to
test it in C or by calling the C interface directly from the Fortran module.
And then open an issue on the github repository.

## Credits

- [Gaétan J.A.M. Jalin](https://github.com/AarnoldGad): [glad-fortran](https://github.com/AarnoldGad/glad-fortran)
- [David Herberth](https://github.com/Dav1dde): [glad](https://github.com/Dav1dde/glad)

## License

See [LICENSE](/LICENSE).
cf. [glad](https://github.com/Dav1dde/glad) for details on the license of the generated code.

