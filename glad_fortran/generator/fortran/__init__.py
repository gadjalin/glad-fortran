import itertools
import logging
import re

import glad
from glad.config import Config, ConfigOption
from glad.generator import JinjaGenerator
from glad.generator.util import (
    collect_alias_information,
    find_extensions_with_aliases,
    jinja2_contextfilter
)
from glad.parse import ParsedType, EnumType
from glad.sink import LoggingSink

_GL_INT_TYPES = [
    'GLbyte', 'GLubyte',
    'GLshort', 'GLushort',
    'GLint', 'GLuint', 'GLint64', 'GLuint64', 'GLint64EXT', 'GLuint64EXT',
    'GLintptr', 'GLsizeiptr', 'GLintptrARB', 'GLsizeiptrARB',
    'GLsizei', 'GLclampx', 'GLfixed', 'GLhalf', 'GLhalfNV', 'GLhalfARB',
    'GLenum', 'GLbitfield',
    'GLvdpauSurfaceNV'
]

_GL_REAL_TYPES = [
    'GLfloat', 'GLdouble',
    'GLclampf', 'GLclampd'
]

_GL_CHAR_TYPES = [
    'GLchar', 'GLcharARB'
]

_GL_TYPEDEF_PTR = [
    'GLsync', 'GLeglClientBufferEXT', 'GLeglImageOES'
]

_CL_TYPES = [
    '_cl_context', '_cl_event'
]

_GL_TYPEDEF_FUNPTR = [
    'GLDEBUGPROC', 'GLDEBUGPROCARB', 'GLDEBUGPROCKHR', 'GLDEBUGPROCAMD',
    'GLVULKANPROCNV'
]

# Parameters (const void*) that represent offsets into a buffer.
_GL_OFFSET_PARAM_NAMES = [
    'pointer', 'indices', 'indirect'
]

# Commands with parameters matching offset pointers but that are taking memory buffers
_GL_OFFSET_PARAM_EXCLUDED = [
    'glNewObjectBufferATI', 'glUpdateObjectBufferATI',
    'glPixelDataRangeNV', 'glVertexArrayRangeNV', 'glTextureRangeAPPLE'
]

# Input strings declared as non const char* in the specification
_GL_INPUT_STRING_PARAMS = {
    'glGetPerfQueryIdByNameINTEL': ['queryName'],
}

# Pointer parameters (void*) that are opaque handles or values rather than
# pointers to data. They are passed as type(c_ptr) as is.
_GL_HANDLE_PARAMS = {
    'glObjectPtrLabel': ['ptr'],
    'glGetObjectPtrLabel': ['ptr'],
    'glDebugMessageCallback': ['userParam'],
    'glDebugMessageCallbackARB': ['userParam'],
    'glDebugMessageCallbackAMD': ['userParam'],
    'glImportMemoryWin32HandleEXT': ['handle'],
    'glImportSemaphoreWin32HandleEXT': ['handle'],
    'glVDPAUInitNV': ['vdpDevice', 'getProcAddress'],
    'glVDPAURegisterVideoSurfaceNV': ['vdpSurface'],
    'glVDPAURegisterOutputSurfaceNV': ['vdpSurface'],
    'glVDPAURegisterVideoSurfaceWithPictureStructureNV': ['vdpSurface'],
}

# Maximum length of a name in Fortran
_F_MAX_NAME_LENGTH = 63

# Variants of the generic interface for commands taking an offset
_GL_OFFSET_VARIANTS = {
    'i32': ('_i32', 'integer(kind=c_int32_t)'),
    'i64': ('_i64', 'integer(kind=c_int64_t)'),
    'ptr': ('_ptr', 'type(c_ptr)'),
}

# Types of the size and offset parameters that are accepted as both
# 32-bit and 64-bit integers by the generic interfaces
_GL_SIZE_TYPES = [
    'GLsizeiptr', 'GLintptr', 'GLsizeiptrARB', 'GLintptrARB'
]

# Variants of the generic interface for each size parameter
_GL_SIZE_VARIANTS = {
    'i32': ('4', 'integer(kind=c_int32_t)'),
    'i64': ('8', 'integer(kind=c_int64_t)'),
}

_F_INT_KINDS = [
    'c_short', 'c_int', 'c_long', 'c_long_long',
    'c_signed_char', 'c_size_t', 'c_intptr_t',
    'c_int8_t', 'c_int16_t', 'c_int32_t', 'c_int64_t'
]

_F_REAL_KINDS = [
    'c_float', 'c_double', 'c_long_double'
]

_F_CHAR_KINDS = [
    'c_char'
]


# --- Generate GL enumerated values
def enum_type_kind(enum, feature_set):
    # Hex constant
    if enum.value.startswith('0x'):
        return 'c_int64_t' if len(enum.value[2:]) > 8 else 'c_int'
    # GL bool constant
    elif enum.name in ['GL_TRUE', 'GL_FALSE']:
        return 'c_signed_char'
    # Integer number
    elif enum.value.lstrip('+-').isdigit():
        return 'c_int'
    else:
        raise NotImplementedError(f'Unhandled enumeration type kind: {enum.name} = {enum.value}')


def enum_type(enum, feature_set):
    kind = enum_type_kind(enum, feature_set)

    if kind in _F_INT_KINDS:
        return 'integer(kind={})'.format(kind)
    elif kind in _F_REAL_KINDS:
        return 'real(kind={})'.format(kind)
    elif kind in _F_CHAR_KINDS:
        return 'character(len=*,kind={})'.format(kind)
    else:
        raise RuntimeError(f'Unknown enumeration type for kind: {kind}')


def enum_value(enum, feature_set):
    kind = enum_type_kind(enum, feature_set)
    value = enum.value

    if kind in _F_INT_KINDS:
        if value.startswith('0x'):
            boz_size = 16 if len(value[2:]) > 8 else 8 # number of hex digits for int64 or int32
            boz_value = value[2:].zfill(boz_size)
            return f'int(Z\'{boz_value}\', kind={kind})'
        else:
            # Remove decorative characters
            # TODO bitwise not (~)
            return re.sub(r'[()UL]', '', value)
    else:
        raise RuntimeError(f'Unknown enumeration value for kind: {kind} and {value}')


# --- Generate Fortran function/subroutine interfaces to
#     C functions using appropriate type kinds for C function arguments
def interface_return_type(command):
    type_ = command.proto.ret

    parsed_type = get_parsed_type(type_)

    # Sanity check
    if (parsed_type.is_pointer > 2) or \
       (is_void(parsed_type) and not parsed_type.is_pointer):
        raise NotImplementedError(f'Unhandled or void return type')

    # This should be straightforward for C interfaces
    if parsed_type.is_pointer > 0 or \
       is_typedef_ptr(parsed_type):
        return 'type(c_ptr)'
    elif is_typedef_funptr(parsed_type):
        return 'type(c_funptr)'
    elif is_int(parsed_type) or is_bool(parsed_type):
        return f'integer(kind={parsed_type.type})'
    elif is_real(parsed_type):
        return f'real(kind={parsed_type.type})'
    elif is_GLhandleARB(parsed_type):
        return macro_type(parsed_type.type)
    else:
        raise NotImplementedError(f'Unhandled return type: {parsed_type.type}')


def interface_param_type(type_):
    parsed_type = get_parsed_type(type_)

    # Sanity check
    if (parsed_type.is_pointer > 2) or \
       (is_void(parsed_type) and not parsed_type.is_pointer):
        raise NotImplementedError(f'Unhandled parameter type: {parsed_type.type}{"*"*parsed_type.is_pointer}')

    type_decl = ''

    # Base type
    # This should be straightforward for C interfaces
    # const char* are input strings, passed as null-terminated character arrays.
    # const char** are arrays of pointers to null-terminated strings.
    # Non const char* should be buffers so we don't convert to null-terminated C string
    if is_char(parsed_type) and parsed_type.is_pointer == 1 and parsed_type.is_const:
        type_decl = f'character(len=1,kind={parsed_type.type})'
    elif is_char(parsed_type) and parsed_type.is_pointer == 2 and parsed_type.is_const:
        type_decl = f'type(c_ptr)'
    # Because pointers to scalars and arrays are ambiguous -> all c_ptr
    elif parsed_type.is_pointer > 0:
        type_decl = 'type(c_ptr)'
    elif is_typedef_ptr(parsed_type):
        type_decl = 'type(c_ptr)'
    elif is_typedef_funptr(parsed_type):
        type_decl = 'type(c_funptr)'
    elif is_GLhandleARB(parsed_type):
        type_decl = macro_type(parsed_type.type)
    # Then handle non-pointer
    elif is_int(parsed_type) or is_bool(parsed_type):
        type_decl = f'integer(kind={parsed_type.type})'
    elif is_real(parsed_type):
        type_decl = f'real(kind={parsed_type.type})'
    else:
        raise NotImplementedError(f'Unhandled parameter type: {parsed_type.type}{"*"*parsed_type.is_pointer}')

    # Additional type specs
    # Only input strings and arrays of strings are passed by reference, every
    # other pointer is passed as a type(c_ptr) by value
    if is_char(parsed_type) and parsed_type.is_pointer > 0 and parsed_type.is_const:
        type_decl += ', dimension(*)'
    else:
        type_decl += ', value'

    if parsed_type.is_const or \
       (parsed_type.is_pointer == 0 and (is_int(parsed_type) or is_bool(parsed_type) or is_real(parsed_type))):
        type_decl = type_decl + ', intent(in)'

    return type_decl


# --- Fortran implementations of GL functions wrap calls to
#     generated C function interfaces
def impl_return_type(command):
    type_ = command.proto.ret

    parsed_type = get_parsed_type(type_)

    # Actually return strings but type would give "const GLubyte*"
    # It should in principle return a pointer to a static string,
    # but this makes the fortran syntax ugly, so it's copied and is probably
    # not performance critical or anything
    # if parsed_type.type == 'GLubyte' and parsed_type.is_const and parsed_type.is_pointer == 1:
    if command.name in ['glGetString', 'glGetStringi']:
        return 'character(len=:, kind=c_char), allocatable'
    elif (parsed_type.is_pointer == 1 and is_void(parsed_type)) or \
         is_typedef_ptr(parsed_type):
        return 'type(c_ptr)'
    # I think only glGetVkProcAddrNV does this
    elif is_typedef_funptr(parsed_type):
        return f'procedure({parsed_type.type}), pointer'
    elif is_GLhandleARB(parsed_type):
        return macro_type(parsed_type.type)
    # Sanity check
    elif parsed_type.is_pointer > 0:
        raise NotImplementedError(f'Unhandled pointer return type: {parsed_type.type}{"*"*parsed_type.is_pointer}')
    elif is_int(parsed_type) or is_bool(parsed_type):
        return f'integer(kind={parsed_type.type})'
    elif is_real(parsed_type):
        return f'real(kind={parsed_type.type})'
    else:
        raise NotImplementedError(f'Unhandled return type: {parsed_type.type}')


def impl_param_type(type_, command):
    parsed_type = get_parsed_type(type_)

    type_decl = ''

    if is_char(parsed_type) and parsed_type.is_pointer == 1:
        type_decl = f'character(len=*,kind={parsed_type.type})'
    elif is_char(parsed_type) and parsed_type.is_pointer == 2 and parsed_type.is_const:
        type_decl = f'character(len=*,kind={parsed_type.type})'
    elif is_handle_ptr(parsed_type):
        type_decl = 'type(c_ptr)'
    # ! Assumed type is Fortran 2018 !
    elif is_void(parsed_type) and parsed_type.is_pointer == 1:
        type_decl = 'type(*)'
    elif is_typedef_ptr(parsed_type) or is_cl_ptr(parsed_type):
        type_decl = 'type(c_ptr)'
    # Pointers to pointers (e.g. void** outputs or const void* const* inputs)
    # are arrays of type(c_ptr)
    elif parsed_type.is_pointer == 2:
        type_decl = 'type(c_ptr)'
    # Abstract interfaces with the same name as the C typedef are defined in the module
    elif is_typedef_funptr(parsed_type):
        return f'procedure({parsed_type.type}), optional'
    elif is_GLhandleARB(parsed_type):
        type_decl = macro_type(parsed_type.type)
    elif is_int(parsed_type) or is_bool(parsed_type):
        type_decl = f'integer(kind={parsed_type.type})'
    elif is_real(parsed_type):
        type_decl = f'real(kind={parsed_type.type})'
    else:
        raise NotImplementedError(f'Unhandled parameter type: {parsed_type.type}{"*"*parsed_type.is_pointer}')

    if is_char(parsed_type) and parsed_type.is_pointer == 2 and parsed_type.is_const:
        type_decl += ', dimension(:)'

    type_decl += data_pointer_dimension(parsed_type)

    # Output string buffers and data pointers are passed using c_loc
    if is_data_pointer_type(parsed_type) or \
       (is_char(parsed_type) and parsed_type.is_pointer == 1 and not parsed_type.is_const):
        type_decl += ', target'

    if is_optional_type(parsed_type):
        type_decl += ', optional'

    if parsed_type.is_const:
        type_decl += ', intent(in)'

    return type_decl


# --- Intermediate variables in the implementations are used to wrap calls to c_loc/c_funloc (for
#     pointers) and handle Fortran to C string conversions
def is_requiring_int_var(param):
    type_ = param.type
    parsed_type = get_parsed_type(type_)

    return is_char(parsed_type) and parsed_type.is_pointer == 2

def is_requiring_int_result(command):
    return command.name in ('glGetString', 'glGetStringi')


def intermediate_var(param):
    type_ = param.type
    name = param.name
    parsed_type = get_parsed_type(type_)

    if is_char(parsed_type) and parsed_type.is_pointer == 2:
        return f'character(len=:,kind={parsed_type.type}), dimension(:), allocatable, target :: {int_identifier(name)}str\n' + \
               ' '*12 + f'type(c_ptr), dimension(:), allocatable :: {int_identifier(name)}'
    else:
        raise NotImplementedError(f'Unhandled intermediate type: {parsed_type.type}{"*"*parsed_type.is_pointer}')


def int_var_pass(param):
    type_ = param.type
    name = param.name
    parsed_type = get_parsed_type(type_)

    if is_char(parsed_type) and parsed_type.is_pointer == 2:
        return f'call f_c_strarray({arg_identifier(name)}, {int_identifier(name)}str, {int_identifier(name)})'
    else:
        raise NotImplementedError(f'Unhandled intermediate type: {parsed_type.type}{"*"*parsed_type.is_pointer}')


# --- C Pointer arguments shown as Fortran optional arguments using intermediate
#     type(c_ptr) variable to give a sense of passing null pointers
def is_optional(param):
    type_ = param.type
    parsed_type = get_parsed_type(type_)

    return is_optional_type(parsed_type)


def is_data_pointer_type(parsed_type):
    # Pointers to data (T*, including void*), and pointers to pointers
    # (T**, passed as arrays of type(c_ptr)), except strings.
    # They are passed to C using c_loc.
    if is_handle_ptr(parsed_type):
        return False
    return (parsed_type.is_pointer == 1 and
            (is_void(parsed_type) or is_int(parsed_type) or is_bool(parsed_type) or
             is_real(parsed_type) or is_GLhandleARB(parsed_type))) or \
           (parsed_type.is_pointer == 2 and not is_char(parsed_type))


def data_pointer_dimension(parsed_type):
    # Pointers to data are assumed-rank so that scalars, array elements and
    # whole arrays of any rank can be passed.
    if not is_data_pointer_type(parsed_type):
        return ''
    elif parsed_type.is_pointer == 2:
        return ', dimension(:), contiguous' if parsed_type.is_const else ''
    elif is_GLhandleARB(parsed_type):
        return ', dimension(:), contiguous'
    else:
        return ', dimension(..), contiguous'


def is_optional_type(parsed_type):
    return (parsed_type.is_pointer > 0 or is_typedef_ptr(parsed_type) or is_cl_ptr(parsed_type) or is_typedef_funptr(parsed_type)) and \
           not is_char(parsed_type)


def opt_type(type_):
    parsed_type = get_parsed_type(type_)

    if parsed_type.is_pointer > 0 or \
         is_typedef_ptr(parsed_type) or is_cl_ptr(parsed_type):
        return 'type(c_ptr)'
    elif is_typedef_funptr(parsed_type):
        return 'type(c_funptr)'
    else:
        raise RuntimeError(f'Unhandled optional type: {parsed_type.type}{"*"*parsed_type.is_pointer}')


def opt_identifier(name):
    return 'opt_' + arg_identifier(name)


def opt_pass(param):
    type_ = param.type
    name = param.name
    parsed_type = get_parsed_type(type_)

    if is_data_pointer_type(parsed_type):
        return f'{opt_identifier(name)} = c_loc({arg_identifier(name)})'
    elif is_typedef_funptr(parsed_type):
        return f'{opt_identifier(name)} = c_funloc({arg_identifier(name)})'
    else:
        return f'{opt_identifier(name)} = {arg_identifier(name)}'


def opt_null(param):
    type_ = param.type
    name = param.name
    parsed_type = get_parsed_type(type_)

    if is_typedef_funptr(parsed_type):
        return f'{opt_identifier(name)} = c_null_funptr'
    else:
        return f'{opt_identifier(name)} = c_null_ptr'


# --- Generic interfaces, with one specific procedure per variant:
#     - for commands taking a const void* that is an offset into a buffer, one
#       variant per type of offset (32-bit integer, 64-bit integer, and c_ptr)
#     - for commands taking sizes or offsets as GLsizeiptr/GLintptr, one variant
#       per combination of 32-bit and 64-bit integers for these parameters
def is_offset_param(param, command):
    parsed_type = get_parsed_type(param.type)

    return command.name not in _GL_OFFSET_PARAM_EXCLUDED and \
           param.name in _GL_OFFSET_PARAM_NAMES and \
           parsed_type.is_pointer == 1 and parsed_type.is_const and is_void(parsed_type)


def is_offset_command(command):
    return any(is_offset_param(param, command) for param in command.params)


def is_size_param(param):
    parsed_type = get_parsed_type(param.type)

    return parsed_type.is_pointer == 0 and parsed_type.type in _GL_SIZE_TYPES


def is_generic_command(command):
    return is_offset_command(command) or any(is_size_param(param) for param in command.params)


class Variant(object):
    def __init__(self, offset, sizes):
        # Offset variant
        self.offset = offset
        # Size variant
        self.sizes = sizes

    @property
    def suffix(self):
        suffix = _GL_OFFSET_VARIANTS[self.offset][0] if self.offset else ''
        if self.sizes:
            suffix += '_s' + ''.join(_GL_SIZE_VARIANTS[v][0] for v in self.sizes.values())
        return suffix


def variants(command):
    offsets = list(_GL_OFFSET_VARIANTS.keys()) if is_offset_command(command) else [None]
    size_params = [param.name for param in command.params if is_size_param(param)]

    return [Variant(offset, dict(zip(size_params, sizes)))
            for offset in offsets
            for sizes in itertools.product(_GL_SIZE_VARIANTS.keys(), repeat=len(size_params))]


def variant_proc_name(name, variant):
    return name + variant.suffix


def offset_param_type(offset):
    return _GL_OFFSET_VARIANTS[offset][1] + ', intent(in)'


def size_param_type(size):
    return _GL_SIZE_VARIANTS[size][1] + ', intent(in)'


def offset_pass(param, offset):
    name = param.name

    if offset == 'ptr':
        return f'{opt_identifier(name)} = {arg_identifier(name)}'
    else:
        return f'{opt_identifier(name)} = transfer(int({arg_identifier(name)}, kind=c_intptr_t), c_null_ptr)'


def generic_procedure_list(command):
    return ', &\n            '.join(variant_proc_name(command.name, v) for v in variants(command))


# --- Generate function signature/call argument list
def input_arg_list(command):
    # Compilers will usually complain about lines longer than like 132 lines
    # in fortran so add a lot of line breaks
    if len(command.params) > 0:
        return ' &\n                ' + \
               ', &\n                '.join(arg_identifier(param.name) for param in command.params) + \
               ' &\n        '
    else:
        return ''


def forward_arg(param, variant=None):
    type_ = param.type
    name = param.name
    parsed_type = get_parsed_type(type_)

    # Sizes given as 32-bit or 64-bit integers are converted to the C type
    if variant and name in variant.sizes:
        return f'int({arg_identifier(name)}, kind={parsed_type.type})'
    elif is_char(parsed_type) and parsed_type.is_pointer == 1:
        if parsed_type.is_const:
            return f'f_c_str({arg_identifier(name)})'
        else:
            return f'c_loc({arg_identifier(name)})'
    elif is_optional(param):
        return opt_identifier(name)
    elif is_requiring_int_var(param):
        return int_identifier(name)
    else:
        return arg_identifier(name)


def int_arg_list(command, variant=None):
    if len(command.params) > 0:
        return ' &\n                ' + \
               ', &\n                '.join(forward_arg(param, variant) for param in command.params) + \
               ' &\n            '
    else:
        return ''


def format_result(command, variant=None):
    ret_type = command.proto.ret
    parsed_type = get_parsed_type(ret_type)

    if command.name in ('glGetString', 'glGetStringi'):
        return 'call c_f_str(int_res, res)'
    elif is_typedef_funptr(parsed_type):
        return 'call c_f_procpointer(' + proc_pointer(command.name) + \
               '(' + int_arg_list(command, variant) + ')' + ', res)'
    else:
        return 'res = ' + proc_pointer(command.name) + '(' + int_arg_list(command, variant) + ')'


# --- Wrap long text in comments under the 132 chars limits
def comment_wrap(text, width=100, prefix='!    '):
    # Break after spaces and commas, and split words that are still too long
    tokens = []
    for token in re.split(r'(?<=[ ,])', text):
        while len(token) > width:
            tokens.append(token[:width])
            token = token[width:]
        if token:
            tokens.append(token)

    lines = ['']
    for token in tokens:
        if lines[-1] and len(lines[-1]) + len(token) > width:
            lines.append('')
        lines[-1] += token

    return ('\n' + prefix).join(line.rstrip() for line in lines)


# --- Fortran names are limited to 63 characters.
#       Some recently added enumerations with a longer name have to be abandoned.
#       We print a warning when generating if the spec has any of those.
def is_valid_name(name):
    return len(name) <= _F_MAX_NAME_LENGTH


def is_valid_enum(enum):
    return is_valid_name(enum.name)


# ---  Type testing functions
def is_returning(command):
    ret_type = command.proto.ret
    parsed_type = get_parsed_type(ret_type)

    # If prototype return type is void (but not void*), it is not returning
    return not (not parsed_type.is_pointer and parsed_type.type == 'void')


def is_void(parsed_type):
    return parsed_type.type == 'void' or parsed_type.type == 'GLvoid'


def is_int(parsed_type):
    return parsed_type.type in _GL_INT_TYPES


def is_bool(parsed_type):
    return parsed_type.type == 'GLboolean'


def is_real(parsed_type):
    return parsed_type.type in _GL_REAL_TYPES


def is_char(parsed_type):
    return parsed_type.type in _GL_CHAR_TYPES


def is_typedef_ptr(parsed_type):
    return parsed_type.type in _GL_TYPEDEF_PTR


def is_cl_ptr(parsed_type):
    # _cl_context and _cl_event types can have
    # leading blank spaces for some reason
    return parsed_type.type.strip() in _CL_TYPES


def is_handle_ptr(parsed_type):
    # Set by _mark_handle_params
    return getattr(parsed_type, 'is_handle', False)


def is_typedef_funptr(parsed_type):
    return parsed_type.type in _GL_TYPEDEF_FUNPTR


# This type must be handled seperately because of different definitions on mac
def is_GLhandleARB(parsed_type):
    return parsed_type.type == 'GLhandleARB'


# --- Naming functions
def arg_identifier(name):
    return name


def int_identifier(name):
    return 'int_' + arg_identifier(name)


def interface_proc_name(name):
    return 'c_' + name + 'Proc'


def impl_proc_name(name):
    return name


def proc_pointer(name):
    return 'glad_' + name


def macro_type(type_name):
    return 'type(' + type_name + ')'


# --- Utility functions
def get_parsed_type(type_):
    if isinstance(type_, ParsedType):
        return type_
    elif isinstance(type_, str):
        return ParsedType.from_string(type_)
    else:
        raise RuntimeError(f'Unknown return type: {type_}')


class FortranConfig(Config):
    pass
    # TODO 
    #ALIAS = ConfigOption(
    #    converter=bool,
    #    default=False,
    #    description='Automatically adds all extensions that ' +
    #                'provide aliases for the current feature set.'
    #)
    # MX = ConfigOption(
    #     converter=bool,
    #     default=False,
    #     description='Enables support for multiple GL contexts'
    # )


class FortranGenerator(JinjaGenerator):
    DISPLAY_NAME = 'Fortran'

    TEMPLATES = ['glad_fortran.generator.fortran']
    Config = FortranConfig

    def __init__(self, *args, **kwargs):
        JinjaGenerator.__init__(self, *args, **kwargs)

        self.environment.filters.update(
            enum_type=jinja2_contextfilter(lambda ctx, enum: enum_type(enum, ctx['feature_set'])),
            enum_value=jinja2_contextfilter(lambda ctx, enum: enum_value(enum, ctx['feature_set'])),

            interface_proc_name=interface_proc_name,
            interface_param_type=interface_param_type,
            interface_return_type=interface_return_type,
            impl_proc_name=impl_proc_name,
            impl_param_type=impl_param_type,
            impl_return_type=impl_return_type,

            format_result=format_result,
            intermediate_var=intermediate_var,
            input_arg_list=input_arg_list,
            int_arg_list=int_arg_list,
            identifier=arg_identifier,
            int_identifier=int_identifier,
            opt_identifier=opt_identifier,
            int_var_pass=int_var_pass,
            opt_type=opt_type,
            opt_pass=opt_pass,
            opt_null=opt_null,
            proc_pointer=proc_pointer,

            variants=variants,
            variant_proc_name=variant_proc_name,
            offset_param_type=offset_param_type,
            size_param_type=size_param_type,
            offset_pass=offset_pass,
            generic_procedure_list=generic_procedure_list,

            comment_wrap=comment_wrap,

        )

        self.environment.tests.update(
            returning=is_returning,
            requiring_int_var=is_requiring_int_var,
            requiring_int_result=is_requiring_int_result,
            optional=is_optional,
            offset_param=is_offset_param,
            offset_command=is_offset_command,
            generic_command=is_generic_command,
            valid_enum=is_valid_enum
        )

    @property
    def id(self):
        return 'fortran'

    def select(self, spec, api, version, profile, extensions, config, sink=LoggingSink(__name__)):
        if extensions is not None:
            extensions = set(extensions)

        # TODO
        #    if config['ALIAS']:
        #        extensions.update(find_extensions_with_aliases(spec, api, version, profile, extensions))

        return JinjaGenerator.select(self, spec, api, version, profile, extensions, config, sink=sink)

    def get_template_arguments(self, spec, feature_set, config):
        args = JinjaGenerator.get_template_arguments(self, spec, feature_set, config)

        # GL versions or extensions supporting an API, with the commands
        # they require
        def loadable(extensions, api):
            result = []
            for extension in extensions:
                if extension.supports(api):
                    commands = extension.get_requirements(spec, feature_set=feature_set).commands
                    if commands:
                        result.append((extension, commands))
            return result

        args.update(
            version=glad.__version__,
            aliases=collect_alias_information(feature_set.commands),
            loadable=loadable,
            command_names=set(command.name for command in feature_set.commands)
        )

        return args

    def get_templates(self, spec, feature_set, config):
        return [
            ('base_template.F90', 'src/{}.F90'.format(feature_set.name, spec.name)),
            ('types.h', 'include/glad/types.h'.format(feature_set.name))
        ]

    def modify_feature_set(self, spec, feature_set, config):
        self._remove_empty_enums(feature_set)
        self._fix_input_strings(feature_set)
        self._mark_handle_params(feature_set)
        self._check_name_lengths(feature_set)

        return feature_set

    def _check_name_lengths(self, feature_set):
        for enum in feature_set.enums:
            if not is_valid_name(enum.name):
                logging.getLogger('glad_fortran').warning(
                    'enumeration %s cannot be included: its name is longer than the %d character limit in Fortran',
                    enum.name, _F_MAX_NAME_LENGTH)

        # Every other generated name must fit, otherwise the module would not compile
        names = []
        for command in feature_set.commands:
            names += [impl_proc_name(command.name), proc_pointer(command.name),
                      interface_proc_name(command.name)]
            if is_generic_command(command):
                names += [variant_proc_name(command.name, v) for v in variants(command)]
            for param in command.params:
                names += [arg_identifier(param.name), opt_identifier(param.name),
                          int_identifier(param.name) + 'str']
        for extension in list(feature_set.features) + list(feature_set.extensions):
            names.append('GLAD_' + extension.name)

        too_long = sorted(set(name for name in names if not is_valid_name(name)))
        if too_long:
            raise ValueError('Generated Fortran names longer than {} characters: {}'.format(
                _F_MAX_NAME_LENGTH, ', '.join(too_long)))

    def _mark_handle_params(self, feature_set):
        # Mark the pointer parameters that are handles (see _GL_HANDLE_PARAMS)
        # so that they are passed as type(c_ptr) instead of as data.
        for command in feature_set.commands:
            names = _GL_HANDLE_PARAMS.get(command.name, [])
            for param in command.params:
                if param.name in names:
                    param.type.is_handle = True

    def _fix_input_strings(self, feature_set):
        # Some input strings are declared as non const char* in the specification,
        # which would make them output buffers. Mark them as const so that they
        # are converted to null-terminated C strings.
        for command in feature_set.commands:
            names = _GL_INPUT_STRING_PARAMS.get(command.name, [])
            for param in command.params:
                if param.name in names:
                    param.type.is_const = True

    def _remove_empty_enums(self, feature_set):
        # There are some enums which are simply empty:
        # https://github.com/KhronosGroup/Vulkan-Docs/issues/1754
        # they need to be removed, we need to also remove any type which is an alias to that empty enum.
        to_remove = set()

        for typ in (t for t in feature_set.types if isinstance(t, EnumType)):
            if typ.alias is None and not typ.enums_for(feature_set):
                to_remove.add(typ.name)

        feature_set.types = [t for t in feature_set.types if t.name not in to_remove and t.alias not in to_remove]

