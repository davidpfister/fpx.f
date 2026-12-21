!> @file
!! @defgroup group_macro Macro
!! Macro management and expansion core of the fpx Fortran preprocessor
!!
!! This module implements a complete, standards-inspired macro system supporting:
!! - Object-like and function-like macros
!! - Variadic macros (`...` and `__VA_ARGS__`)
!! - C++20/C23-style `__VA_OPT__` handling for optional variadic content
!! - Parameter stringification (`#param`) and token pasting (`##`)
!! - Built-in predefined macros: `__FILE__`, `__FILENAME__`, `__LINE__`, `__DATE__`, `__TIME__`, `__TIMESTAMP__`, `__FUNC__`
!! - Recursive expansion, where a macro is disabled while its own result is rescanned (C11 6.10.3.4)
!! - Dynamic macro table of `macro` objects with efficient addition, lookup, removal
!! - Full support for nested macro calls and proper argument handling
!!
!! The design allows safe, repeated expansion while preventing infinite recursion.
!! All operations are container-agnostic using allocatable dynamic arrays.
!!
!! @par Expansion Model
!! Macros are expanded recursively.
!! A macro met again inside its own expansion is left as it is, as in C.
!! Macro lookup is currently linear in the number of defined macros.
!!
!! @par Expansion Pipeline
!! Macro processing occurs in two stages:
!! - @link fpx_macro::expand_macros expand_macros @endlink performs recursive expansion of user-defined macros,
!!   including function-like macros, variadic substitutions, token
!!   pasting, stringification, and cycle detection.
!! - @link fpx_macro::expand_all expand_all @endlink subsequently substitutes predefined macros such as
!!   `__FILE__`, `__LINE__`, `__DATE__`, and related extensions.
!!
!! This separation allows internal preprocessing routines to reuse the
!! core expansion engine while selectively enabling predefined tokens.
!!
!! @section macro_examples Examples
!!
!! 1. Define and use simple macros:
!! @code{.f90}
!!    type(macro), allocatable :: macros(:)
!!    call add(macros, macro('PI', '3.1415926535'))
!!    call add(macros, macro('MSG(x)', 'print *, ″Hello ″, x'))
!!    print *, expand_all(context('area = PI * r**2', 10, './circle.F90', 'circle'), macros, stitch, .false., .false., .true., .false.)
!!    !> prints: area = 3.1415926535 * r**2
!! @endcode
!!
!! 2. Variadic macro with stringification and pasting:
!! @code{.f90}
!!    call add(macros, macro('DEBUG_PRINT(...)', 'print *, ″DEBUG[″, __FILE__, ″:″, __LINE__, ″]: ″, __VA_ARGS__'))
!!    print *, expand_all(context('DEBUG_PRINT(″value =″, x)', 42, 'test.F90', 'text'), macros, stitch, .false., .false., .true., .false.)
!!    !> prints: print *, 'DEBUG[', 'test.F90', ':', 42, ']: ', 'value =', x
!! @endcode
!!
!! 3. Token pasting with ##:
!! @code{.f90}
!!    call add(macros, macro('MAKE_VAR(name,num)', 'var_name_##num'))
!!    print *, expand_all(context('real :: MAKE_VAR(temp,42)', 5, 'file.F90', 'file'), macros, stitch, .false., .false., .false.)
!!    !> prints: real :: var_name_42
!! @endcode
module fpx_macro
    use fpx_constants
    use fpx_logging
    use fpx_path
    use fpx_string
    use fpx_date
    use fpx_logging
    use fpx_context
    use fpx_compiler

    implicit none; private

    public :: macro, &
            add, &
            get, &
            insert, &
            clear, &
            remove, &
            size_of

    public :: expand_macros, &
            expand_macros_to, &
            open_call_to, &
            remove_marks, &
            comment_start, &
            expand_all, &
            expand_all_to, &
            update_builtin_macros, &
            is_defined, &
            check_macro_name, &
            directive_name, &
            directive_name_to

    !> Representation of a preprocessor macro.
    !!
    !! A macro stores its identifier together with the metadata required
    !! during expansion:
    !! - replacement text,
    !! - formal parameter list,
    !! - variadic status,
    !! - cycle detection flags,
    !! - temporary activation state.
    !!
    !! The type extends @link fpx_string::string string @endlink so that the
    !! macro name itself behaves as a string value.
    !!
    !! @section macro_type_examples Examples
    !!
    !! Object-like macro:
    !! @code{.f90}
    !!    type(macro) :: m
    !!    m = macro('PI', '3.1415926535')
    !! ...
    !! @endcode
    !!
    !! Function-like macro:
    !! @code{.f90}
    !!    type(macro) :: m
    !!    m = macro('SQR(x)', '((x)*(x))')
    !! ...
    !! @endcode
    !!
    !! @section macro_type_constructor Constructors
    !! Initializes a new instance of the @ref macro class
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(macro) function macro(character(*) name, (optional) character(*) val) 
    !! @endcode
    !!
    !! @param[in] name 
    !!   macro name
    !! @param[in] val  
    !!   (optional) value of the macro
    !!
    !! @b Examples
    !! @code{.f90}
    !! type(macro) :: m
    !! m = macro('_WIN32')
    !! ...
    !! @endcode
    !! @return The constructed macro object.
    !!
    !! @ingroup group_macro
    type, extends(string) :: macro
        character(:), allocatable :: value  !< Value of the macro
        type(string), allocatable :: params(:)  !< List of parameter for function like macros
        logical :: is_variadic  !< Indicate whether the macro is variadic or not.
        logical :: is_function = .false. !< Function-like macro (`#define F(...)`), even without parameters.
        logical :: is_cyclic    !< Indicates whether the macro has cyclic dependencies or not.
        logical :: active = .true.
        logical :: expanding = .false. !< Set while the replacement text of the macro is being rescanned.
    end type

    !> Marker put in front of a macro name met again inside its own expansion
    !! (the C "painted blue" rule). A marked name is never expanded; the marker
    !! is removed by @ref expand_macros before the text is returned.
    character(*), parameter :: NOEXPAND = achar(1)

    !> Marker put before `__VA_ARGS__` when it is an operand of `##`, whose
    !! arguments are not expanded.
    !! @private
    character(*), parameter :: RAWARG = achar(2)

    !> Marker put before `__VA_ARGS__` when `#` makes a string of it.
    !! @private
    character(*), parameter :: STRARG = achar(4)

    !> Stands for a `##` of the replacement text while the arguments are
    !! substituted: a `##` that comes from an argument is not an operator.
    !! It has the length of `##`.
    !! @private
    character(*), parameter :: PASTE_OP = achar(5) // achar(5)

    !> Stands for an empty argument used as an operand of `##` (the C
    !! placemarker), until the operands are pasted.
    !! @private
    character(*), parameter :: PLACEMARKER = achar(3)

    !> Construct a new macro definition.
    !!
    !! Creates an initialized @ref macro object with the specified name
    !! and optional replacement text.
    !!
    !! Parameter lists are initialized to empty, variadic expansion is
    !! disabled, and direct self-references are marked as cyclic.
    !!
    !! @param[in] name Macro identifier.
    !! @param[in] val  Replacement text (default: empty).
    !!
    !! @return Initialized macro object.
    !!
    !! @ingroup group_macro
    interface macro
        !! @cond
        module procedure :: macro_new
        !! @endcond
    end interface

    !> Append macros to a macro table.
    !!
    !! Existing definitions with the same name are replaced, while new
    !! definitions are appended to the dynamic array.
    !!
    !! Overloads support:
    !! - insertion of a single @ref macro object,
    !! - insertion by name only,
    !! - insertion by name and replacement text,
    !! - insertion of a range of macros.
    !!
    !! @ingroup group_macro
    interface add
        module procedure :: add_item
        module procedure :: add_item_from_name
        module procedure :: add_item_from_name_and_value
        module procedure :: add_range
    end interface

    !> Remove all macro definitions from a table.
    !!
    !! The table remains allocated as an empty array.
    !!
    !! @ingroup group_macro
    interface clear
        module procedure  :: clear_item
    end interface

    !> Retrieve a macro by index
    !!
    !! @ingroup group_macro
    interface get
        module procedure  :: get_item
    end interface

    !> Insert a macro at a specified position.
    !!
    !! Existing elements are shifted to preserve ordering.
    !!
    !! @ingroup group_macro
    interface insert
        module procedure :: insert_item
    end interface

    !> Remove a macro definition from a table.
    !!
    !! The array is compacted after removal and cyclic dependency
    !! markers are recomputed.
    !!
    !! @ingroup group_macro
    interface remove
        module procedure :: remove_item
    end interface

    !> Return the number of stored macro definitions.
    !!
    !! Convenience wrapper around the intrinsic `size` function that
    !! safely handles non allocated arrays.
    !!
    !! @ingroup group_macro
    interface size_of
        module procedure  :: size_item
    end interface

contains

    !> Construct a new macro object
    !! @param[in] name Mandatory macro name
    !! @param[in] val  Optional replacement text (default: empty)
    !! @return Initialized macro object
    type(macro) function macro_new(name, val) result(that)
        character(*), intent(in)            :: name
        character(*), intent(in), optional  :: val

        that = trim(name)
        if (present(val)) then
            that%value = val
        else
            that%value = ''
        end if
        allocate(that%params(0))
        that%is_variadic = .false.
        that%is_cyclic = that == that%value
        that%active = .true.
    end function

    !> Expand a source line including predefined macros.
    !!
    !! This routine represents the complete user-visible expansion phase.
    !!
    !! The predefined macros are entries of the macro table, updated for the
    !! line by @ref update_builtin_macros, so they are expanded in the same
    !! single pass as the user-defined macros (@ref expand_macros), with the
    !! same rules (not inside string literals, `#` and `##`, `#if`).
    !!
    !! Supported predefined macros include:
    !! - `__FILE__`
    !! - `__LINE__`
    !! - `__DATE__`
    !! - `__TIME__`
    !! - `__FUNC__`
    !! - `__FILENAME__` (extension)
    !! - `__TIMESTAMP__` (extension)
    !!
    !! @param[in]  ctx  
    !!   Context
    !! @param[inout]  macros   
    !!   Current macro table
    !! @param[out] stitch   
    !!   Set to .true.true. if result ends with '&' (Fortran continuation)
    !! @param[in]  has_extra   
    !!   Has extra macros (non-standard) like __FILENAME__ and __TIMESTAMP__
    !! @param[in]  implicit_conti 
    !!   If .true., implicit continuation is permitted
    !! @param[in]  dollar_insert 
    !!   If .true., the syntax ${} is supported for macro insertion
    !! @param[in]  final
    !!   (optional) If .true., the line cannot be continued (end of file, or
    !!   continuation disabled), so a macro call left open is reported.
    !!   Default .false.
    !! @return Expanded line with all macros and predefined tokens replaced
    !!
    !! @ingroup group_macro
    function expand_all(ctx, macros, stitch, has_extra, implicit_conti, dollar_insert, final) result(expanded)
        type(context), intent(in)               :: ctx
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stitch
        logical, intent(in)                     :: has_extra
        logical, intent(in)                     :: implicit_conti
        logical, intent(in)                     :: dollar_insert
        logical, intent(in), optional           :: final
        character(:), allocatable :: expanded

        call expand_all_to(expanded, ctx, macros, stitch, has_extra, implicit_conti, dollar_insert, final)
    end function

    !> Same as @ref expand_all, with the expanded line returned in `expanded`.
    !!
    !! The library calls the subroutine forms (`*_to`): gfortran keeps the
    !! length of a deferred-length function result in a static variable of
    !! the caller, which threads running at the same time would share
    !! (GCC PR 113797).
    !!
    !! With `keep_marks`, the names that must not be expanded again keep their
    !! marker, for a line that is joined to others and expanded again.
    !!
    !! @ingroup group_macro
    subroutine expand_all_to(expanded, ctx, macros, stitch, has_extra, implicit_conti, dollar_insert, final, keep_marks)
        character(:), allocatable, intent(out)  :: expanded
        type(context), intent(in)               :: ctx
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stitch
        logical, intent(in)                     :: has_extra
        logical, intent(in)                     :: implicit_conti
        logical, intent(in)                     :: dollar_insert
        logical, intent(in), optional           :: final
        logical, intent(in), optional           :: keep_marks

        call update_builtin_macros(macros, ctx, has_extra)
        call expand_macros_to(expanded, ctx%content, macros, stitch, implicit_conti, dollar_insert, ctx, keep_marks, final)
    end subroutine

    !> Add the predefined macros to a macro table, or update their values,
    !! for the line of a context.
    !!
    !! The predefined macros are ordinary object-like entries of the table,
    !! so they are expanded with the user-defined macros in a single pass,
    !! and `#if`, `#ifdef` and `defined()` see them, as in C:
    !! - `__FILE__`, `__LINE__`: updated for each line (`__FILE__` only
    !!   when the file changes, e.g. in an included file or after `#line`)
    !! - `__DATE__`, `__TIME__`: the date and time of the run, taken when
    !!   they are added, at the first line; each run starts from a fresh table,
    !!   so every line of a run sees the same values. (C gives the modification
    !!   time of the source file for `__TIMESTAMP__`, which standard Fortran
    !!   cannot read: fpx gives the time of the run.)
    !! - with `has_extra`: `__FILENAME__`, `__TIMESTAMP__`, `__FUNC__`
    !!   (kept up to date while lines are expanded) and `__COMPILER__`
    !!   (when the table has none: the compiler that built fpx; the parser
    !!   adds it at the start of a run, from the standalone setting)
    !!
    !! A predefined macro removed by `#undef` comes back at the next line.
    !!
    !! @param[inout] macros    Current macro table
    !! @param[in]    ctx       Context of the line
    !! @param[in]    has_extra Whether the non-standard macros are enabled
    !!
    !! @ingroup group_macro
    subroutine update_builtin_macros(macros, ctx, has_extra)
        type(macro), allocatable, intent(inout) :: macros(:)
        type(context), intent(in)               :: ctx
        logical, intent(in)                     :: has_extra
        !private
        type(datetime) :: date
        logical :: has_date
        character(20) :: num
        character(:), allocatable :: text

        if (.not. allocated(macros)) allocate(macros(0))
        call set('__FILE__', '"' // trim(ctx%path) // '"')
        write(num, '(I0)') ctx%line
        call set('__LINE__', trim(num))
        has_date = is_defined('__DATE__', macros) .and. is_defined('__TIME__', macros)
        if (has_extra) has_date = has_date .and. is_defined('__TIMESTAMP__', macros)
        if (.not. has_date) then
            date = now()
            call date%format(text, 'MMM d yyyy')
            call set('__DATE__', '"' // text // '"')
            call date%format(text, 'HH:mm:ss')
            call set('__TIME__', '"' // text // '"')
            if (has_extra) then
                call date%format(text, 'ddd MMM d HH:mm:ss yyyy')
                call set('__TIMESTAMP__', '"' // text // '"')
            end if
        end if
        if (has_extra) then
            call filename_to(text, ctx%path, .true.)
            call set('__FILENAME__', '"' // text // '"')
            if (.not. is_defined('__FUNC__', macros)) call add(macros, '__FUNC__', '')
            if (.not. is_defined('__COMPILER__', macros)) then
                call get_compiler_to(text, .false.)
                call add(macros, '__COMPILER__', text)
            end if
        end if
    contains
        !> Define `name` as `val`, or update its value.
        subroutine set(name, val)
            character(*), intent(in) :: name
            character(*), intent(in) :: val
            !private
            integer :: k

            if (is_defined(name, macros, k)) then
                if (macros(k)%value /= val) macros(k)%value = val
            else
                call add(macros, name, val)
            end if
        end subroutine
    end subroutine

    !> Recursively expand user-defined macros.
    !!
    !! Implements the core expansion engine used throughout fpx.
    !!
    !! Supported features include:
    !! - object-like macros,
    !! - function-like macros,
    !! - variadic macros,
    !! - `__VA_ARGS__`,
    !! - `__VA_OPT__`,
    !! - parameter stringification,
    !! - token pasting,
    !! - nested expansion,
    !! - optional `${...}` substitutions,
    !! - circular dependency detection.
    !!
    !! Recursive expansion terminates automatically when cyclic
    !! dependencies are detected.
    !!
    !! @param[in]  line  
    !!   Line to be expanded
    !! @param[inout]  macros 
    !!   Current macro table
    !! @param[out] stitch 
    !!   .true. if final line ends with '&'
    !! @param[in]  implicit_conti 
    !!   If .true., implicit continuation is permitted
    !! @param[in]  dollar_insert 
    !!   If .true., ${} macro substitution is supported
    !! @param[in]  ctx  
    !!   Context
    !! @param[in]  keep_marks
    !!   (optional) If .true., names that must not be expanded again keep their
    !!   marker, so that a caller rescanning the result (e.g. `#if`) leaves them
    !!   alone. Default .false.
    !! @param[in]  final
    !!   (optional) If .true., the line cannot be continued (end of file, or
    !!   continuation disabled). A function-like macro call whose ')' is not on
    !!   the line is always left as it is; it is reported as an error when the
    !!   line is final or is not continued. Default .false.
    !! @return Line with user-defined macros expanded (predefined tokens untouched)
    !!
    !! @ingroup group_macro
    function expand_macros(line, macros, stitch, implicit_conti, dollar_insert, ctx, keep_marks, final) result(expanded)
        character(*), intent(in)                :: line
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stitch
        logical, intent(in)                     :: implicit_conti
        logical, intent(in)                     :: dollar_insert
        type(context), intent(in)               :: ctx
        logical, intent(in), optional           :: keep_marks
        logical, intent(in), optional           :: final
        character(:), allocatable               :: expanded

        call expand_macros_to(expanded, line, macros, stitch, implicit_conti, dollar_insert, ctx, keep_marks, final)
    end function

    !> Same as @ref expand_macros, with the expanded line returned in `expanded`.
    !!
    !! The library calls the subroutine forms (`*_to`): gfortran keeps the
    !! length of a deferred-length function result in a static variable of
    !! the caller, which threads running at the same time would share
    !! (GCC PR 113797).
    !!
    !! @ingroup group_macro
    subroutine expand_macros_to(expanded, line, macros, stitch, implicit_conti, dollar_insert, ctx, keep_marks, final)
        character(:), allocatable, intent(out)  :: expanded
        character(*), intent(in)                :: line
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stitch
        logical, intent(in)                     :: implicit_conti
        logical, intent(in)                     :: dollar_insert
        type(context), intent(in)               :: ctx
        logical, intent(in), optional           :: keep_marks
        logical, intent(in), optional           :: final
        !private
        integer :: paren_level, k
        logical :: keep, last, unclosed
        character(:), allocatable :: unclosed_name

        paren_level = 0
        last = .false.; if (present(final)) last = final
        stitch = .false.
        keep = .false.; if (present(keep_marks)) keep = keep_marks

        ! The comment of a continued line is dropped first: it may hold
        ! parentheses and commas, which are not part of a macro call.
        k = comment_start(line)
        if (k > 1) then
            if (tail(line(:k - 1)) /= '&') k = 0
        end if
        if (k <= 1) k = len(line) + 1
        call expand_macros_internal(expanded, line(:k - 1), macros)
        ! Checked on the final text: a call left open by an intermediate
        ! expansion may have been completed by the rest of the line.
        call open_call_to(unclosed_name, expanded, macros)
        unclosed = len(unclosed_name) > 0

        if (.not. keep) call remove_marks(expanded)

        ! A call left open is completed by the next line only if the line
        ! is continued: with '&', or always with implicit continuation.
        if (implicit_conti) then
            stitch = (tail(expanded) == '&') .or. unclosed
        else
            stitch = (tail(expanded) == '&') .and. unclosed
        end if
        if (unclosed .and. (last .or. .not. stitch)) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Unterminated macro call', &
                    label=label_type('Missing ")" in the call to macro ' // unclosed_name, &
                    max(index(line, unclosed_name), 1), len(unclosed_name)), &
                    source=trim(ctx%path)), &
                    line, ctx%line, counts=ctx%counts)
        end if
    contains
        !> @private
        recursive subroutine expand_macros_internal(expanded, line, macros)
            character(:), allocatable, intent(out)  :: expanded
            character(*), intent(in)                :: line
            type(macro), allocatable, intent(inout) :: macros(:)
            !private
            character(:), allocatable :: temp, va_args, va_expanded, part
            character(:), allocatable :: token1, token2, prefix, suffix
            type(string), allocatable :: arg_values(:)     ! Arguments as written
            type(string), allocatable :: arg_expanded(:)   ! Arguments fully expanded, when needed
            integer :: c, i, j, k, n, pos, start, arg_start, nargs
            integer :: m_start, m_end, token1_start, token2_stop, last, va_start, bracket_level
            logical :: isopened
            character :: quote, aquote

            expanded = line
            if (size(macros) == 0) return
            call update_func_macro(expanded, macros)
            if (dollar_insert) call insert_placeholders(expanded, macros)

            ! The line is read from left to right, and the call met first is
            ! replaced first, with its arguments as they are written: they are
            ! expanded when they are substituted, and not at all next to '#'
            ! and '##' (C11 6.10.3.1).
            isopened = .false.
            c = 0
            do while (c < len_trim(expanded))
                c = c + 1
                if (expanded(c:c) == '"' .or. expanded(c:c) == "'") then
                    if (.not. isopened) then
                        isopened = .true.
                        quote = expanded(c:c)
                    else
                        if (expanded(c:c) == quote) isopened = .false.
                    end if
                end if
                if (isopened) cycle

                ! Macro whose name starts here, if any
                if (c > 1) then
                    if (.not. is_boundary(expanded(c - 1:c - 1))) cycle
                end if
                last = len_trim(expanded)
                i = 0
                do k = 1, size(macros)
                    n = len_trim(macros(k))
                    if (n == 0 .or. c + n - 1 > last) cycle
                    if (.not. expanded(c:c + n - 1) == macros(k)) cycle
                    if (c + n - 1 < last) then
                        if (.not. is_boundary(expanded(c + n:c + n))) cycle
                    end if
                    i = k
                    exit
                end do
                if (i == 0) cycle
                if (macros(i)%expanding) then
                    ! Met again inside its own expansion: left as it is, without
                    ! a diagnostic, as in the C preprocessor. The marker keeps the
                    ! later rescans of this line from expanding it.
                    expanded = expanded(:c - 1) // NOEXPAND // expanded(c:)
                    c = c + n
                    cycle
                end if

                pos = c
                c = c + n - 1
                m_start = pos
                start = pos + n
                if (macros(i)%is_function) then
                    if (start <= len(expanded)) then
                        if (expanded(start:start) == '(') then
                            paren_level = 1
                            arg_start = start + 1
                            va_start = arg_start
                            nargs = 0
                            bracket_level = 0
                            if (allocated(arg_values)) deallocate(arg_values)
                            allocate(arg_values(MAX_PARAMS))
                            aquote = ' '
                            j = arg_start
                            do while (j <= len(expanded) .and. paren_level > 0)
                                ! Parentheses and commas inside a string literal
                                ! do not delimit arguments, nor do commas inside
                                ! [ ] and { }.
                                if (aquote /= ' ') then
                                    if (expanded(j:j) == aquote) aquote = ' '
                                else if (expanded(j:j) == '"' .or. expanded(j:j) == "'") then
                                    aquote = expanded(j:j)
                                else
                                    if (expanded(j:j) == '(') paren_level = paren_level + 1
                                    if (expanded(j:j) == ')') paren_level = paren_level - 1
                                    if (paren_level == 1) then
                                        if (scan(expanded(j:j), '[{') > 0) bracket_level = bracket_level + 1
                                        if (scan(expanded(j:j), ']}') > 0) bracket_level = max(bracket_level - 1, 0)
                                    end if
                                    if (paren_level == 0 .or. (paren_level == 1 .and. bracket_level == 0 .and. &
                                            expanded(j:j) == ',')) then
                                        ! The argument list grows as needed: a call
                                        ! has no limit on its number of arguments.
                                        if (nargs == size(arg_values)) arg_values = [arg_values, arg_values]
                                        nargs = nargs + 1
                                        arg_values(nargs) = trim(adjustl(expanded(arg_start:j - 1)))
                                        arg_start = j + 1
                                        if (nargs == size(macros(i)%params)) va_start = arg_start
                                    end if
                                end if
                                j = j + 1
                            end do
                            ! No ')' on this line: the call may be completed by the next
                            ! line, so it is left as it is, with its arguments, which are
                            ! only expanded with the whole call. expand_macros reports it
                            ! if the line is not continued.
                            if (paren_level > 0) exit
                            ! F() passes no argument to a macro without parameters
                            if (nargs == 1 .and. size(macros(i)%params) == 0 .and. .not. macros(i)%is_variadic) then
                                if (len(arg_values(1)%chars) == 0) nargs = 0
                            end if
                            m_end = j - 1
                            temp = trim(macros(i)%value)

                            if (macros(i)%is_variadic) then
                                if (nargs < size(macros(i)%params)) then
                                    call report(diagnostic_report(LEVEL_ERROR, &
                                            message='Variadic macro issue', &
                                            label=label_type('Too few arguments for macro ' // macros(i), start, m_end - &
                                            start), &
                                            source=trim(ctx%path)), &
                                            expanded, ctx%line, counts=ctx%counts)
                                    ! Marked, or a later rescan would report it again
                                    expanded = expanded(:m_start - 1) // NOEXPAND // expanded(m_start:)
                                    c = c + 1
                                    cycle
                                end if
                                va_args = ''
                                do j = size(macros(i)%params) + 1, nargs
                                    if (j > size(macros(i)%params) + 1) va_args = va_args // ', '
                                    va_args = va_args // arg_values(j)
                                end do
                            else if (nargs /= size(macros(i)%params)) then
                                call report(diagnostic_report(LEVEL_ERROR, &
                                        message='Function-like macro issue', &
                                        label=label_type('Incorrect number of arguments for macro ' // macros(i), start, &
                                        m_end - start), &
                                        source=trim(ctx%path)), &
                                        expanded, ctx%line, counts=ctx%counts)
                                ! Marked, or a later rescan would report it again
                                expanded = expanded(:m_start - 1) // NOEXPAND // expanded(m_start:)
                                c = c + 1
                                cycle
                            end if

                            if (allocated(arg_expanded)) deallocate(arg_expanded)
                            allocate(arg_expanded(nargs))

                            ! Substitute the parameters in a single pass over the body:
                            ! each name is replaced by its argument once, and the inserted
                            ! text is never scanned again, so an argument that looks like
                            ! another parameter (F(b,1) with F(a,b)) is kept as it is.
                            ! The argument is expanded first, except next to '#' and '##'.
                            argbck: block
                                integer :: c1, e1, r, w1
                                logical :: opened, raw
                                character(:), allocatable :: subst, word

                                subst = ''
                                opened = .false.
                                c1 = 1
                                do while (c1 <= len_trim(temp))
                                    if (temp(c1:c1) == '"') opened = .not. opened
                                    if (.not. opened .and. c1 < len_trim(temp)) then
                                        if (temp(c1:c1 + 1) == '##') then
                                            subst = subst // PASTE_OP
                                            c1 = c1 + 2
                                            cycle
                                        end if
                                    end if
                                    if (opened .or. is_boundary(temp(c1:c1)) .or. temp(c1:c1) == NOEXPAND) then
                                        subst = subst // temp(c1:c1)
                                        c1 = c1 + 1
                                        cycle
                                    end if
                                    ! A whole name (or number): [A-Za-z0-9_]+
                                    e1 = c1
                                    do while (e1 < len_trim(temp))
                                        if (is_boundary(temp(e1 + 1:e1 + 1)) .or. temp(e1 + 1:e1 + 1) == NOEXPAND) exit
                                        e1 = e1 + 1
                                    end do
                                    word = temp(c1:e1)
                                    w1 = c1
                                    c1 = e1 + 1
                                    k = 0
                                    do j = 1, size(macros(i)%params)
                                        if (word == trim(macros(i)%params(j)%chars)) then
                                            k = j
                                            exit
                                        end if
                                    end do
                                    if (len(subst) > 0) then
                                        if (subst(len(subst):) == NOEXPAND) k = 0  ! painted name
                                    end if
                                    ! An operand of '##' is used as it is written
                                    raw = starts_with(adjustl(temp(c1:)), '##')
                                    r = len_trim(temp(:w1 - 1))
                                    if (r > 1) raw = raw .or. temp(r - 1:r) == '##'
                                    if (k == 0) then
                                        if (macros(i)%is_variadic .and. word == '__VA_ARGS__') then
                                            if (raw) then
                                                subst = subst // RAWARG
                                            else if (r > 0) then
                                                ! '#' stringifies all the variable arguments, commas included
                                                if (temp(r:r) == '#') then
                                                    subst = subst(:len_trim(subst) - 1) // STRARG // word
                                                    cycle
                                                end if
                                            end if
                                        end if
                                        subst = subst // word
                                        cycle
                                    end if
                                    ! '#' before a parameter (but not '##') stringifies the argument
                                    if (r > 0 .and. .not. raw) then
                                        if (temp(r:r) == '#') then
                                            call stringize(part, arg_values(k)%chars)
                                            subst = subst(:len_trim(subst) - 1) // part
                                            cycle
                                        end if
                                    end if
                                    if (raw) then
                                        subst = subst // arg_values(k)%chars
                                        if (len(arg_values(k)%chars) == 0) subst = subst // PLACEMARKER
                                    else
                                        call expand_argument(arg_expanded(k), arg_values(k), macros)
                                        subst = subst // arg_expanded(k)%chars
                                    end if
                                end do
                                temp = trim(subst)
                            end block argbck

                            ! Handle concatenation (##) first with immediate substitution
                            block
                                pos = 1
                                do while (pos > 0)
                                    pos = index(temp, PASTE_OP)
                                    if (pos > 0) then
                                        ! Find token1 (before ##): the last word before the operator.
                                        ! The text before it keeps its spacing; the blanks around
                                        ! '##' are dropped.
                                        k = len_trim(temp(:pos - 1))
                                        if (k <= 0) then
                                            call report(diagnostic_report(LEVEL_ERROR, &
                                                    message='Syntax error', &
                                                    label=label_type('No token before ##', pos, 2), &
                                                    source=trim(ctx%path)), &
                                                    show_operators(temp), ctx%line, counts=ctx%counts)
                                            ! Drop the operator, or the same '##' is found forever.
                                            temp = trim(adjustl(temp(pos + 2:)))
                                            cycle
                                        end if

                                        token1_start = index(temp(:k), ' ', back=.true.) + 1
                                        prefix = temp(:token1_start - 1)
                                        token1 = temp(token1_start:k)

                                        ! Find token2 (after ##)
                                        k = pos + 2
                                        if (k > len_trim(temp)) then
                                            call report(diagnostic_report(LEVEL_ERROR, &
                                                    message='Syntax error', &
                                                    label=label_type('No token after ##', pos, 2), &
                                                    source=trim(ctx%path)), &
                                                    show_operators(temp), ctx%line, counts=ctx%counts)
                                            ! Drop the operator, or the same '##' is found forever.
                                            temp = trim(temp(:pos - 1))
                                            cycle
                                        end if

                                        suffix = ''
                                        token2 = adjustl(temp(k:))
                                        token2_stop = index(token2, ' ')
                                        if (token2_stop > 0) then
                                            suffix = token2(token2_stop:)
                                            token2 = token2(:token2_stop - 1)
                                        end if

                                        ! Concatenate, replacing the full 'token1 ## token2' pattern
                                        temp = trim(prefix // trim(token1) // trim(token2) // suffix)
                                    end if
                                end do
                            end block

                            ! The operands are pasted: drop the placemarkers
                            pos = index(temp, PLACEMARKER)
                            do while (pos > 0)
                                temp = temp(:pos - 1) // temp(pos + 1:)
                                pos = index(temp, PLACEMARKER)
                            end do

                            ! Substitute __VA_OPT__ and __VA_ARGS__
                            vabck: block
                                integer :: p0, q, lvl

                                if (macros(i)%is_variadic) then
                                    ! __VA_OPT__(content) gives content when variable
                                    ! arguments are passed, and nothing otherwise. The
                                    ! closing ')' is the one matching the opening '('.
                                    p0 = 1
                                    do
                                        pos = index(temp(p0:), '__VA_OPT__')
                                        if (pos == 0) exit
                                        pos = p0 + pos - 1
                                        q = pos + len('__VA_OPT__')
                                        do while (q <= len(temp))
                                            if (temp(q:q) /= ' ') exit
                                            q = q + 1
                                        end do
                                        if (q > len(temp)) exit
                                        if (temp(q:q) /= '(') then
                                            p0 = q
                                            cycle
                                        end if
                                        start = q
                                        lvl = 0
                                        do q = start, len(temp)
                                            if (temp(q:q) == '(') lvl = lvl + 1
                                            if (temp(q:q) == ')') lvl = lvl - 1
                                            if (lvl == 0) exit
                                        end do
                                        if (lvl /= 0) exit  ! unbalanced: left as it is
                                        if (len_trim(va_args) > 0) then
                                            token1 = temp(start + 1:q - 1)
                                        else
                                            token1 = ''
                                        end if
                                        prefix = trim(temp(:pos - 1))
                                        temp = prefix // token1 // temp(q + 1:)
                                        p0 = len(prefix) + len(token1) + 1
                                    end do

                                    ! Every __VA_ARGS__, keeping the text that follows it.
                                    ! The inserted arguments are not scanned again. They are
                                    ! expanded, except when they were an operand of '#' or '##'.
                                    va_expanded = ''
                                    if (index(temp, '__VA_ARGS__') > 0) then
                                        do j = size(macros(i)%params) + 1, nargs
                                            call expand_argument(arg_expanded(j), arg_values(j), macros)
                                            if (j > size(macros(i)%params) + 1) va_expanded = va_expanded // ', '
                                            va_expanded = va_expanded // arg_expanded(j)%chars
                                        end do
                                    end if
                                    p0 = 1
                                    do
                                        pos = index(temp(p0:), '__VA_ARGS__')
                                        if (pos == 0) exit
                                        pos = p0 + pos - 1
                                        q = pos + len('__VA_ARGS__')
                                        part = va_expanded
                                        if (pos > 1) then
                                            if (temp(pos - 1:pos - 1) == RAWARG) then
                                                part = va_args
                                                pos = pos - 1
                                            else if (temp(pos - 1:pos - 1) == STRARG) then
                                                call stringize(part, expanded(va_start:m_end - 1))
                                                pos = pos - 1
                                            end if
                                        end if
                                        temp = temp(:pos - 1) // part // temp(q:)
                                        p0 = pos + len(part)
                                    end do
                                    temp = trim(temp)
                                end if
                            end block vabck

                            ! Rescan the result for nested macros, while this one is disabled
                            macros(i)%expanding = .true.
                            call expand_macros_internal(part, temp, macros)
                            macros(i)%expanding = .false.
                            call move_alloc(part, temp)
                            expanded = trim(expanded(:m_start - 1) // trim(temp) // expanded(m_end + 1:))
                            ! Scan from the replacement: it is already expanded, but it may
                            ! end with the name of a function-like macro whose arguments are
                            ! in the rest of the line.
                            c = m_start - 1
                        end if
                    end if
                else
                    m_end = start - 1
                    ! Rescan the replacement text on its own while the macro is
                    ! disabled, then splice it in and scan the line from there, so that a
                    ! function-like macro name produced by the replacement can pick
                    ! up its arguments from the rest of the line.
                    macros(i)%expanding = .true.
                    call expand_macros_internal(temp, trim(macros(i)%value), macros)
                    macros(i)%expanding = .false.
                    expanded = trim(expanded(:m_start - 1) // trim(temp) // expanded(m_end + 1:))
                    call update_func_macro(expanded, macros)
                    c = m_start - 1
                end if
            end do
            ! Drop the trailing comment of a line that takes part in a
            ! continuation (its code ends with '&', or starts with '&'), so the
            ! stitched line does not carry a comment into its middle. Only a
            ! '!' outside character literals starts a comment.
            pos = comment_start(expanded)
            if (pos > 1) then
                if (tail(expanded(:pos - 1)) == '&' .or. head(adjustl(expanded(:pos - 1))) == '&') &
                        expanded = trim(expanded(:pos - 1))
            end if
        end subroutine

        !> Expand a macro argument on its own, unless it is already done.
        !! @private
        recursive subroutine expand_argument(res, arg, macros)
            type(string), intent(inout)             :: res
            type(string), intent(in)                :: arg
            type(macro), allocatable, intent(inout) :: macros(:)

            if (allocated(res%chars)) return
            call expand_macros_internal(res%chars, arg%chars, macros)
        end subroutine

        !> Replace the `${NAME}` placeholders outside string literals by the
        !! value of the macro.
        !! @private
        subroutine insert_placeholders(text, macros)
            character(:), allocatable, intent(inout)    :: text
            type(macro), intent(in)                     :: macros(:)
            !private
            integer :: c, j, k, pass
            logical :: replaced
            character :: q

            ! A value may contain placeholders: they are replaced by the next
            ! pass. The number of passes is bounded, as a value may name itself.
            do pass = 1, size(macros)
                if (index(text, '${') == 0) return
                replaced = .false.
                q = ' '
                c = 0
                do while (c < len_trim(text) - 2)
                    c = c + 1
                    if (q /= ' ') then
                        if (text(c:c) == q) q = ' '
                        cycle
                    end if
                    if (text(c:c) == '"' .or. text(c:c) == "'") then
                        q = text(c:c)
                        cycle
                    end if
                    if (text(c:c + 1) /= '${') cycle
                    j = index(text(c:), '}')
                    if (j == 0) return
                    j = c + j - 1
                    if (.not. is_defined(trim(text(c + 2:j - 1)), macros, idx=k)) cycle
                    if (len(macros(k)%value) == 0 .and. .not. macros(k)%active) then
                        c = j
                        cycle
                    end if
                    text = text(:c - 1) // macros(k)%value // text(j + 1:)
                    c = c + len_trim(macros(k)%value) - 1
                    replaced = .true.
                end do
                if (.not. replaced) return
            end do
        end subroutine
    end subroutine

    !> Remove the @ref NOEXPAND markers from an expanded text.
    !!
    !! @param[inout] text Text expanded with `keep_marks`
    !!
    !! @ingroup group_macro
    subroutine remove_marks(text)
        character(:), allocatable, intent(inout) :: text
        !private
        integer :: k

        k = index(text, NOEXPAND)
        do while (k > 0)
            text = text(:k - 1) // text(k + 1:)
            k = index(text, NOEXPAND)
        end do
    end subroutine

    !> Name of a function-like macro whose call is still open at the end
    !! of `text` (its '(' has no matching ')'), or an empty string.
    !! Names marked with @ref NOEXPAND and string literals are skipped.
    !!
    !! @param[out] name   Name of the macro, empty if no call is open
    !! @param[in]  text   Text to scan
    !! @param[in]  macros Macro table
    !!
    !! @ingroup group_macro
    subroutine open_call_to(name, text, macros)
        character(:), allocatable, intent(out)  :: name
        character(*), intent(in)                :: text
        type(macro), intent(in)                 :: macros(:)
        !private
        integer :: i, c, j, n, lvl, l
        character :: q, aq

        name = ''
        l = len_trim(text)
        do i = 1, size(macros)
            if (.not. macros(i)%is_function) cycle
            n = len_trim(macros(i)); if (n == 0) cycle
            q = ' '
            do c = 1, l - n
                if (q /= ' ') then
                    if (text(c:c) == q) q = ' '
                    cycle
                end if
                if (text(c:c) == '"' .or. text(c:c) == "'") then
                    q = text(c:c)
                    cycle
                end if
                if (text(c:c + n - 1) /= macros(i)%chars .or. text(c + n:c + n) /= '(') cycle
                if (c > 1) then
                    if (.not. is_boundary(text(c - 1:c - 1))) cycle
                end if
                lvl = 0; aq = ' '
                do j = c + n, l
                    if (aq /= ' ') then
                        if (text(j:j) == aq) aq = ' '
                    else if (text(j:j) == '"' .or. text(j:j) == "'") then
                        aq = text(j:j)
                    else if (text(j:j) == '(') then
                        lvl = lvl + 1
                    else if (text(j:j) == ')') then
                        lvl = lvl - 1
                        if (lvl == 0) exit
                    end if
                end do
                if (lvl > 0) then
                    name = macros(i)%chars
                    return
                end if
            end do
        end do
    end subroutine

    !> Return the macro name operand of a directive such as `#ifdef`,
    !! `#ifndef`, `#elifdef`, `#elifndef` or `#undef`.
    !!
    !! The name is the identifier that follows the directive keyword. A
    !! comment after it (`! ...` or `// ...`) is ignored; any other text
    !! is ignored with a warning, as in C.
    !!
    !! @param[in] ctx   Source context of the directive line
    !! @param[in] token Directive keyword, in lower case (e.g. `'ifdef'`)
    !! @return          The macro name (empty if there is none)
    !!
    !! @b Examples
    !! @code{.f90}
    !! ! ctx%content = '#ifdef X ! comment'
    !! name = directive_name(ctx, 'ifdef')  ! name = 'X'
    !! @endcode
    !!
    !! @ingroup group_macro
    function directive_name(ctx, token) result(name)
        type(context), intent(in)   :: ctx
        character(*), intent(in)    :: token
        character(:), allocatable   :: name

        call directive_name_to(name, ctx, token)
    end function

    !> Same as @ref directive_name, with the name returned in `name`.
    !!
    !! The library calls the subroutine forms (`*_to`): gfortran keeps the
    !! length of a deferred-length function result in a static variable of
    !! the caller, which threads running at the same time would share
    !! (GCC PR 113797).
    !!
    !! @ingroup group_macro
    subroutine directive_name_to(name, ctx, token)
        character(:), allocatable, intent(out)  :: name
        type(context), intent(in)               :: ctx
        character(*), intent(in)                :: token
        !private
        character(*), parameter :: ident = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
        integer :: pos, first, last, extra

        pos = index(lowercase(ctx%content), token) + len(token)
        first = pos + verify(ctx%content(pos:), ' ' // achar(9)) - 1
        if (first < pos) then  ! nothing after the keyword
            name = ''
            return
        end if
        last = first + verify(ctx%content(first:), ident) - 2
        if (last < first - 1) last = len(ctx%content)  ! the name ends the line
        name = ctx%content(first:last)
        if (last >= len_trim(ctx%content)) return
        extra = last + verify(ctx%content(last + 1:), ' ' // achar(9))
        if (ctx%content(extra:extra) == '!') return
        if (extra < len(ctx%content)) then
            if (ctx%content(extra:extra + 1) == '//') return
        end if
        call report(diagnostic_report(LEVEL_WARNING, &
                message='Extra tokens', &
                label=label_type('Extra tokens at end of #' // token // ' directive', &
                extra, len_trim(ctx%content) - extra + 1), &
                source=trim(ctx%path)), &
                trim(ctx%content), ctx%line, counts=ctx%counts)
    end subroutine

    !> Check that a string is a valid macro name.
    !!
    !! A macro name is an identifier: a letter or underscore followed by
    !! letters, digits or underscores. `defined` is reserved.
    !!
    !! @param[in]  name   Candidate macro name
    !! @param[out] errmsg Description of the problem, or an empty string
    !!                    when `name` is valid
    !!
    !! @b Examples
    !! @code{.f90}
    !! call check_macro_name('1X', errmsg)   ! errmsg = 'invalid macro name "1X"'
    !! call check_macro_name('FOO', errmsg)  ! errmsg = ''
    !! @endcode
    !!
    !! @ingroup group_macro
    pure subroutine check_macro_name(name, errmsg)
        character(*), intent(in)                :: name
        character(:), allocatable, intent(out)  :: errmsg
        !private
        character(*), parameter :: first = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_'

        if (len(name) == 0) then
            errmsg = 'missing macro name'
        else if (verify(name(1:1), first) /= 0 .or. verify(name, first // '0123456789') /= 0) then
            errmsg = 'invalid macro name "' // name // '"'
        else if (name == 'defined') then
            errmsg = '"defined" cannot be used as a macro name'
        else
            errmsg = ''
        end if
    end subroutine

    !> Text with its @ref PASTE_OP markers written as `##`, for diagnostics.
    !! @private
    pure function show_operators(text) result(res)
        character(*), intent(in)    :: text
        character(len(text))        :: res
        !private
        integer :: i

        do i = 1, len(text)
            res(i:i) = merge('#', text(i:i), text(i:i) == PASTE_OP(1:1))
        end do
    end function

    !> Build the character literal that `#` makes of a macro argument.
    !!
    !! Blanks between the tokens of the argument become one space, those at
    !! its ends are dropped, and those inside a character literal are kept.
    !! Each `"` is doubled, as in a Fortran character literal.
    !!
    !! @param[out] res Character literal, with its enclosing quotes
    !! @param[in]  arg Argument as written in the call
    !!
    !! @private
    pure subroutine stringize(res, arg)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: arg
        !private
        integer :: i
        logical :: gap
        character :: quote

        res = '"'
        gap = .false.
        quote = ' '
        do i = 1, len(arg)
            if (quote == ' ' .and. (arg(i:i) == ' ' .or. arg(i:i) == achar(9))) then
                gap = .true.
                cycle
            end if
            if (gap .and. len(res) > 1) res = res // ' '
            gap = .false.
            if (arg(i:i) == '"' .or. arg(i:i) == "'") then
                if (quote == ' ') then
                    quote = arg(i:i)
                else if (quote == arg(i:i)) then
                    quote = ' '
                end if
            end if
            res = res // arg(i:i)
            if (arg(i:i) == '"') res = res // '"'
        end do
        res = res // '"'
    end subroutine

    !> Check whether a character can delimit an identifier.
    !!
    !! A macro or parameter name only matches where the characters around
    !! it are not identifier characters (letters, digits, `_`), as in C.
    !! The @ref NOEXPAND marker is not a delimiter either, so that a name
    !! marked as not to be expanded never matches.
    !!
    !! @param[in] ch Character next to a candidate name
    !! @return `.true.` if `ch` delimits an identifier
    !!
    !! @private
    !! @ingroup group_macro
    pure logical function is_boundary(ch) result(res)
        character(*), intent(in) :: ch

        select case (ch)
        case ('a':'z', 'A':'Z', '0':'9', '_', NOEXPAND)
            res = .false.
        case default
            res = .true.
        end select
    end function

    !> Locate the start of a Fortran comment in a source line.
    !!
    !! Returns the position of the first `!` that is not inside a
    !! character literal delimited by `'` or `"`. Doubled quotes inside a
    !! literal (`'it''s'`) are handled naturally, since they close and
    !! reopen the literal.
    !!
    !! @param[in] line Source line to scan
    !! @return Position of the comment marker, or zero if there is none
    !!
    !! @private
    !! @ingroup group_macro
    pure integer function comment_start(line) result(pos)
        character(*), intent(in) :: line
        !private
        integer :: i
        character :: quote

        pos = 0; quote = ' '
        do i = 1, len_trim(line)
            if (quote /= ' ') then
                if (line(i:i) == quote) quote = ' '
            else if (line(i:i) == '"' .or. line(i:i) == "'") then
                quote = line(i:i)
            else if (line(i:i) == '!') then
                pos = i
                return
            end if
        end do
    end function

    !> Determine whether a macro is currently defined.
    !!
    !! Performs a linear search through the macro table and optionally
    !! returns the corresponding index.
    !!
    !! @param[in] name    
    !!   Macro identifier.
    !! @param[in] macros  
    !!   Macro table.
    !! @param[out] idx    
    !!   Position of the matching entry, if present.
    !! @return `.true.` if the macro exists.
    !!
    !! @ingroup group_macro
    logical function is_defined(name, macros, idx) result(res)
        character(*), intent(in)            :: name
        type(macro), intent(in)             :: macros(:)
        integer, intent(inout), optional    :: idx
        !private
        integer :: i

        res = .false.
        do i = 1, size(macros)
            if (macros(i) == trim(name)) then
                res = .true.
                if (present(idx)) idx = i
                exit
            end if
        end do
    end function

    !> Internal helper: grow dynamic macro array in chunks for efficiency
    !! Adds a new macro to the allocatable array.
    !! Also detects direct self-references (A -> A) and marks both sides as cyclic.
    !!
    subroutine add_to(array, val)
        type(macro), allocatable, intent(inout) :: array(:)
        type(macro), intent(in)                 :: val
        !private
        type(macro), allocatable :: tmp(:)
        logical :: isdef
        integer :: i, n

        n = size_of(array)
        isdef = .false.
        do i = 1, n
            if (array(i) == val) then
                array(i) = val
                isdef = .true.
            end if
        end do
        if (.not. isdef) then
            allocate(tmp(n + 1))
            if (n > 0) tmp(1:n) = array
            tmp(n + 1) = val
            call move_alloc(tmp, array)
        end if
        call mark_cyclic(array, n)
    end subroutine

    !> Internal helper: same as @ref add_to for several macros.
    !! The macros already defined are updated, the others are appended.
    subroutine add_many(array, val)
        type(macro), allocatable, intent(inout) :: array(:)
        type(macro), intent(in)                 :: val(:)
        !private
        type(macro), allocatable :: tmp(:)
        logical, allocatable :: isdef(:)
        integer :: i, j, k, n

        n = size_of(array)
        allocate(isdef(size(val)), source=.false.)
        do j = 1, size(val)
            do i = 1, n
                if (array(i) == val(j)) then
                    array(i) = val(j)
                    isdef(j) = .true.
                end if
            end do
        end do
        allocate(tmp(n + count(.not. isdef)))
        if (n > 0) tmp(1:n) = array
        k = n
        do j = 1, size(val)
            if (isdef(j)) cycle
            k = k + 1
            tmp(k) = val(j)
        end do
        call move_alloc(tmp, array)
        call mark_cyclic(array, n)
    end subroutine

    !> Internal helper: detect direct self-references (A -> A) between the
    !! macros appended after entry `n` and the others, and mark them cyclic.
    subroutine mark_cyclic(array, n)
        type(macro), intent(inout)  :: array(:)
        integer, intent(in)         :: n
        !private
        integer :: i, j

        do i = 1, size(array)
            do j = n + 1, size(array)
                if (i == j) cycle
                if (array(i) == array(j)%value .and. array(i)%value == array(j)) then
                    array(i)%is_cyclic = .true.
                end if
            end do
        end do
    end subroutine

    !> Add a complete macro object to the table
    subroutine add_item(this, m)
        type(macro), intent(inout), allocatable :: this(:)
        type(macro), intent(in)                 :: m

        call add_to(this, m)
    end subroutine

    !> Add macro by name only (value = empty)
    subroutine add_item_from_name(this, name)
        type(macro), intent(inout), allocatable :: this(:)
        character(*), intent(in)                :: name

        if (.not. allocated(this)) allocate(this(0))
        call add_to(this, macro(name))
    end subroutine

    !> Add macro with name and replacement text
    subroutine add_item_from_name_and_value(this, name, value)
        type(macro), intent(inout), allocatable :: this(:)
        character(*), intent(in)                :: name
        character(*), intent(in)                :: value

        if (.not. allocated(this)) allocate(this(0))
        call add_to(this, macro(name, value))
    end subroutine

    !> Add multiple macros at once
    subroutine add_range(this, m)
        type(macro), intent(inout), allocatable :: this(:)
        type(macro), intent(in)                 :: m(:)

        if (.not. allocated(this)) allocate(this(0))
        call add_many(this, m)
    end subroutine

    !> Remove all macros from table
    subroutine clear_item(this)
        type(macro), intent(inout), allocatable :: this(:)

        if (allocated(this)) deallocate(this)
        allocate(this(0))
    end subroutine

    !> Retrieve macro by 1-based index
    function get_item(this, key) result(res)
        type(macro), intent(inout)  :: this(:)
        integer, intent(in)         :: key
        type(macro), allocatable    :: res
        !private
        integer :: n

        n = size(this)
        if (key > 0 .and. key <= n) then
            res = this(key)
        end if
    end function

    !> Insert macro at specific position
    subroutine insert_item(this, i, m)
        type(macro), intent(inout), allocatable :: this(:)
        integer, intent(in)                     :: i
        type(macro), intent(in)                 :: m
        !private
        integer :: j, count
        type(macro) :: tmp

        if (.not. allocated(this)) allocate(this(0))
        count = size(this)
        call add_to(this, m)
        ! A macro that is already defined is replaced where it is.
        if (size(this) == count) return

        ! add_to appended it: move it to position i (clamped to the table).
        tmp = this(count + 1)
        do j = count + 1, max(1, min(i, count + 1)) + 1, -1
            this(j) = this(j - 1)
        end do
        this(max(1, min(i, count + 1))) = tmp
    end subroutine

    !> Return number of defined macros
    pure integer function size_item(x) result(res)
        class(*), dimension(..), intent(in), optional :: x
        res = 0
        if (present(x)) res = size(x)
    end function

    !> Remove macro at given index
    subroutine remove_item(this, i)
        type(macro), intent(inout), allocatable :: this(:)
        integer, intent(in)                     :: i
        !private
        type(macro), allocatable :: tmp(:)
        integer :: k, j, n

        if (.not. allocated(this)) allocate(this(0))
        n = size(this)
        if (allocated(this(i)%params)) deallocate(this(i)%params)
        if (n > 1) then
            this(i:n - 1) = this(i + 1:n)
            allocate(tmp(n - 1))
            tmp = this(:n - 1)
            deallocate(this)
            call move_alloc(tmp, this)

            this(:)%is_cyclic = .false.
            do k = 1, size(this)
                do j = 1, size(this)
                    if (this(k) == this(j)%value .and. this(k)%value == this(j)) then
                        this(k)%is_cyclic = .true.
                        this(j)%is_cyclic = .true.
                    end if
                end do
            end do
        else
            deallocate(this); allocate(this(0))
        end if
    end subroutine

    !> Update the special predefined macro __FUNC__
    !!
    !! Examines the current source line and detects whether it introduces
    !! a Fortran procedure definition (`function` or `subroutine`).
    !! When a procedure declaration is found, the macro `__FUNC__` is
    !! created or updated with the procedure name.
    !!
    !! When an `end function`, `endfunction`, `end subroutine`, or
    !! `endsubroutine` statement is encountered, the macro value is
    !! cleared.
    !!
    !! Detection is token based and therefore supports arbitrary valid
    !! Fortran declaration prefixes such as:
    !! - `recursive function foo()`
    !! - `pure elemental function bar()`
    !! - `type(string) function baz() result(res)`
    !! - `module subroutine solve()`
    !!
    !! The macro value reflects the innermost active procedure and is
    !! automatically cleared when leaving the corresponding scope.
    !!
    !! @param[in]    line    
    !!   Current source line after continuation handling
    !! @param[inout] macros  
    !!   Current macro table (updated in-place)
    !!
    !! @ingroup group_macro
    subroutine update_func_macro(line, macros)
        character(*), intent(in)                :: line
        type(macro), allocatable, intent(inout) :: macros(:)
        !private
        character(:), allocatable :: txt
        character(:), allocatable :: procname
        logical :: leaving
        integer :: imacro

        if (.not. is_defined('__FUNC__', macros, imacro)) return

        txt = lowercase(adjustl(trim(line)))
        call extract_proc_name(procname, txt, leaving)

        if (len_trim(procname) > 0) then
            macros(imacro)%value = procname
            return
        end if

        ! Leaving a procedure
        if (starts_with(txt, 'end function') .or. &
                starts_with(txt, 'endfunction') .or. &
                starts_with(txt, 'end subroutine') .or. &
                starts_with(txt, 'endsubroutine')) then

            if (.not. is_defined('__FUNC__', macros, imacro)) then
                call add(macros, '__FUNC__', '')
            else
                macros(imacro)%value = ''
            end if
        end if
    end subroutine

    !> Extract the procedure name from a Fortran procedure declaration
    !!
    !! Searches a source line for a standalone `function` or `subroutine`
    !! token and returns the identifier immediately following it.
    !!
    !! The parser is intentionally independent of declaration prefixes,
    !! allowing valid declarations such as:
    !! @code{.f90}
    !!    function foo()
    !!    recursive function foo()
    !!    pure elemental function foo()
    !!    type(string) function foo() result(res)
    !!    module subroutine solve()
    !! @endcode
    !!
    !! End statements (`end function`, `endfunction`,
    !! `end subroutine`, `endsubroutine`) are ignored and return
    !! an unallocated result.
    !!
    !! @param[in] txt 
    !!   Source line to analyze
    !! @return Extracted procedure name, or an empty string when no
    !!         procedure declaration is detected.
    !!
    !! @ingroup group_macro
    subroutine extract_proc_name(name, txt, leaving)
        character(:), allocatable, intent(out)  :: name
        character(*), intent(in)                :: txt
        logical, intent(out)                    :: leaving
        !private
        integer :: pos, istart, iend
        character(:), allocatable :: tmp

        name = ''
        tmp = lowercase(adjustl(trim(txt)))

        ! Ignore END FUNCTION / END SUBROUTINE
        if (index(tmp, 'end function') > 0) then
            leaving = .true.
            return
        elseif (index(tmp, 'endfunction') > 0) then
            leaving = .true.
            return
        elseif (index(tmp, 'end subroutine') > 0) then
            leaving = .true.
            return
        elseif (index(tmp, 'endsubroutine') > 0) then
            leaving = .true.
            return
        end if

        ! Search FUNCTION token
        pos = find_token(tmp, 'function')

        if (pos > 0) then
            istart = pos + len('function')
        else
            pos = find_token(tmp, 'subroutine')
            if (pos == 0) return
            istart = pos + len('subroutine')
        end if

        ! Skip whitespace
        do while (istart <= len(tmp))
            if (tmp(istart:istart) /= ' ') exit
            istart = istart + 1
        end do

        if (istart > len(tmp)) return

        iend = istart

        do while (iend <= len(tmp))
            select case (tmp(iend:iend))
            case ('a':'z', 'A':'Z', '0':'9', '_')
                iend = iend + 1
            case default
                exit
            end select
        end do

        name = tmp(istart:iend - 1)
    contains
        !> Locate a standalone token within a source line
        !! Searches for a token delimited by non-identifier characters.
        !! The token must not appear as part of a larger identifier.
        !!
        !! Examples:
        !! @code{.f90}
        !!    function foo()      ! match "function"
        !!    subroutine bar()    ! match "subroutine"
        !!    myfunction()        ! no match
        !!    subroutine_name     ! no match
        !! @endcode
        !!
        !! @param[in] line  Source line to search
        !! @param[in] token Token to locate
        !! @return Position of the first valid token occurrence,
        !!         or zero if not found
        !!
        !! @private
        !! @ingroup group_macro
        integer function find_token(line, token) result(pos)
            character(*), intent(in) :: line
            character(*), intent(in) :: token
            !private
            integer :: i, ltok, lline
            logical :: left_ok, right_ok

            pos = 0
            lline = len_trim(line); ltok = len_trim(token)

            if (ltok == 0 .or. lline < ltok) return

            do i = 1, lline - ltok + 1
                if (lowercase(line(i:i + ltok - 1)) /= lowercase(token)) cycle

                ! Check left boundary
                if (i == 1) then
                    left_ok = .true.
                else
                    left_ok = .not. is_ident(line(i - 1:i - 1))
                end if

                ! Check right boundary
                if (i + ltok - 1 == lline) then
                    right_ok = .true.
                else
                    right_ok = .not. is_ident(line(i + ltok:i + ltok))
                end if

                if (left_ok .and. right_ok) then
                    pos = i
                    return
                end if
            end do
        end function

        !> Determine whether a character is a valid identifier character
        !!
        !! Returns `.true.` for characters that may appear in a Fortran
        !! identifier:
        !! - letters (`A-Z`, `a-z`)
        !! - digits (`0-9`)
        !! - underscore (`_`)
        !!
        !! Used internally by token matching routines to verify identifier
        !! boundaries.
        !!
        !! @param[in] ch 
        !!   Character to test
        !! @return `.true.` if the character is a valid identifier character
        !!
        !! @private
        !! @ingroup group_macro
        logical function is_ident(ch)
            character(1), intent(in) :: ch

            select case (ch)
            case ('a':'z', 'A':'Z', '0':'9', '_')
                is_ident = .true.
            case default
                is_ident = .false.
            end select
        end function
    end subroutine
end module
