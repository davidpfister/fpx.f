!> @file
!! @defgroup group_define Define
!! Macro definition and removal directives for the fpx preprocessor.
!!
!! This module implements the `#define` and `#undef` directives used to create,
!! update, and remove preprocessor macros during source preprocessing.
!!
!! Supported macro forms include:
!!
!! - Object-like macros:
!!   `#define NAME value`
!!
!! - Function-like macros:
!!   `#define NAME(arg1,arg2,...) replacement`
!!
!! - Variadic macros:
!!   `#define LOG(level, ...) ...`
!!
!! - Empty definitions:
!!   `#define FEATURE`
!!
!! - Macro redefinition:
!!   Existing definitions are replaced by the most recent one. A different
!!   definition is reported (`#undef` the macro first).
!!
!! The parser correctly identifies matching parentheses in function-like macro
!! signatures, allowing nested parentheses inside parameter lists. Whitespace
!! surrounding parameters is ignored, and variadic arguments are detected
!! automatically through the `...` notation.
!!
!! The module also implements `#undef`, allowing previously defined symbols
!! to be removed from the active macro table. Symbols listed in
!! `global%undef` are protected from redefinition and silently ignored.
!!
!! All syntax errors are reported through the diagnostic framework, providing
!! source locations and explanatory messages.
!!
!! @note
!! Macro definitions are local to the current preprocessing context unless
!! explicitly propagated by the caller.
!!
!! @section define_examples Examples
!!
!! 1. Object-like macros:
!! @code{.f90}
!!    #define PI        3.141592653589793
!!    #define DEBUG     1
!!    #define VERSION   "1.2.0"
!! ...
!! @endcode
!!
!! 2. Empty definitions:
!! @code{.f90}
!!    #define USE_MPI
!!
!!    #ifdef USE_MPI
!!       !...
!!    #endif
!! ...
!! @endcode
!!
!! 3. Function-like macros:
!! @code{.f90}
!!    #define SQR(x)        ((x)*(x))
!!    #define MIN(a,b)      ((a)<(b)?(a):(b))
!!    #define CONCAT(a,b)   a ## b
!! ...
!! @endcode
!!
!! 4. Variadic macros:
!! @code{.f90}
!!    #define LOG(level, ...) &
!!        print *, "[", level, "]", __VA_ARGS__
!! @endcode
!!
!! 5. Removing a definition:
!! @code{.f90}
!!    #undef DEBUG
!!
!!    #ifdef DEBUG
!!       ! This block is skipped
!!    #endif
!! ...
!! @endcode
!!
!! 6. Redefinition:
!! @code{.f90}
!!    #define SIZE 128
!!    #define SIZE 256       ! warning, or error with --std
!!
!!    integer :: buf(SIZE)   ! expands to 256
!! ...
!! @endcode
!!
!! 7. Reserved names:
!! @code{.f90}
!!    #define defined(x) 1
!! ...
!! @endcode
!!
!! produces a diagnostic because `defined` is reserved for conditional
!! expressions.
!!
!! @see 
!! <a href="./group__group__macro.html">macro</a> @n
!! <a href="./group__group__global.html">global</a> @n
!! <a href="./group__group__context.html">context</a> 
module fpx_define
    use fpx_constants
    use fpx_logging
    use fpx_macro
    use fpx_string
    use fpx_global
    use fpx_context

    implicit none; private

    public :: handle_define, &
            handle_undef

    character(*), parameter :: BLANKS = ' ' // achar(9)  !< Blank characters
    !> Name characters
    character(*), parameter :: IDENT_CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'

contains

    !> Process a `#define` directive.
    !!
    !! Parses the directive contained in the supplied context and updates the
    !! active macro table accordingly.
    !!
    !! The routine automatically distinguishes between:
    !!
    !! - object-like macros,
    !! - function-like macros,
    !! - variadic macros using `...`,
    !! - empty definitions.
    !!
    !! Function-like signatures are parsed using matching-parenthesis tracking,
    !! ensuring that the closing parenthesis corresponding to the opening `(`
    !! is located correctly even in the presence of nested parentheses.
    !!
    !! Existing definitions are overwritten. Symbols listed in
    !! `global%undef` are ignored.
    !!
    !! The macro is not defined, and an error is reported, if:
    !!
    !! - its name is not an identifier, or is `defined` (J3 pm12),
    !! - the parenthesis of its parameters is not closed.
    !!
    !! An error is also reported for a parameter named twice (df06) and for a
    !! `##` at the start or end of the replacement text (tp07).
    !!
    !! These are errors with `global%strict_rules`, and warnings otherwise:
    !!
    !! - no blank between the name and the replacement text (do04),
    !! - a definition that differs from the existing one (do26, df34),
    !! - the definition of a predefined macro,
    !! - `__VA_ARGS__` or `__VA_OPT__` in a macro that is not variadic
    !!   (vm03, vo01).
    !!
    !! @param[in]    ctx
    !!   Source context containing the complete `#define` directive.
    !! @param[inout] macros
    !!   Active macro table updated in place.
    !! @param[in]    token
    !!   Directive keyword, typically `"define"`.
    !!
    !! @ingroup group_define
    subroutine handle_define(ctx, macros, token)
        type(context), intent(in)                   :: ctx
        type(macro), allocatable, intent(inout)     :: macros(:)
        character(*), intent(in)                    :: token
        !private
        character(:), allocatable :: text, name, val, errmsg
        type(macro) :: m
        integer :: pos, n, i, imacro, level, strict_level
        logical :: is_new

        strict_level = merge(LEVEL_ERROR, LEVEL_WARNING, global%strict_rules)
        pos = index(lowercase(ctx%content), token) + len(token)
        call strip(text, ctx%content(pos:))

        ! Name: the identifier that follows the keyword
        n = verify(text // ' ', IDENT_CHARS) - 1
        name = text(:n)
        call check_macro_name(name, errmsg)
        if (len(errmsg) > 0) then
            if (name == 'defined') then
                call complain(LEVEL_ERROR, 'Reserved macro name', '"defined" cannot be used as a macro name', name)
            else
                call complain(LEVEL_ERROR, 'Syntax error', 'A macro name is a letter or "_", then letters, digits or "_"', text)
            end if
            return
        end if
        if (is_protected(name)) return

        ! Parameters: only if '(' comes right after the name
        pos = 0
        if (n < len(text)) then
            if (text(n + 1:n + 1) == '(') then
                level = 0
                do i = n + 1, len(text)
                    if (text(i:i) == '(') level = level + 1
                    if (text(i:i) == ')') level = level - 1
                    if (level == 0) exit
                end do
                if (level > 0) then
                    call report(diagnostic_report(LEVEL_ERROR, &
                            message='Syntax error', &
                            label=label_type('Missing closing parenthesis in macro definition', len_trim(ctx%content) + 1, 1), &
                            source=ctx%path), &
                            trim(ctx%content), ctx%line, counts=ctx%counts)
                    return
                end if
                pos = i
            else if (verify(text(n + 1:n + 1), BLANKS) /= 0) then
                call complain(strict_level, 'Missing blank after a macro name', &
                        'The name must be followed by a blank or by "("', text(n + 1:))
            end if
        end if
        call strip(val, text(max(n, pos) + 1:))
        m = macro(name, val)
        if (pos > 0) call set_parameters(m, text(n + 2:pos - 1))

        do i = 2, size(m%params)
            do n = 1, i - 1
                if (len(m%params(i)%chars) == 0) cycle
                if (m%params(i)%chars /= m%params(n)%chars) cycle
                call complain(LEVEL_ERROR, 'Duplicate macro parameter', &
                        'Parameter "' // m%params(i)%chars // '" is named twice', text(:pos))
                exit
            end do
        end do
        if (len(val) >= 2) then
            if (val(:2) == '##' .or. val(len(val) - 1:) == '##') then
                call complain(LEVEL_ERROR, 'Misplaced ## operator', &
                        '## cannot be at the start or the end of the replacement text', val)
            end if
        end if
        if (.not. m%is_variadic .and. (has_name(val, '__VA_ARGS__') .or. has_name(val, '__VA_OPT__'))) then
            call complain(strict_level, 'Misplaced variadic arguments', &
                    '__VA_ARGS__ and __VA_OPT__ need a macro with "..." as its last parameter', val)
        end if

        if (.not. allocated(macros)) allocate(macros(0))
        is_new = .not. is_defined(name, macros, imacro)
        if (is_predefined(name)) then
            call complain(strict_level, 'Predefined macro', 'A predefined macro cannot be defined', name)
        else if (.not. is_new) then
            if (.not. same_definition(macros(imacro), m)) &
                    call complain(strict_level, 'Macro redefined', &
                    'Differs from the current definition of "' // name // '"', name)
        end if
        if (is_new) then
            call add(macros, m)
        else
            macros(imacro) = m
        end if
    contains
        !> Report a problem on a part of the line.
        subroutine complain(severity, message, label, part)
            integer, intent(in)         :: severity
            character(*), intent(in)    :: message
            character(*), intent(in)    :: label
            character(*), intent(in)    :: part
            !private
            integer :: first

            ! Searched after the keyword (#define define ...)
            first = index(lowercase(ctx%content), token) + len(token)
            if (len(part) > 0) first = first + index(ctx%content(first:), part) - 1
            call report(diagnostic_report(severity, &
                    message=message, &
                    label=label_type(label, min(first, len(ctx%content)), max(len(part), 1)), &
                    source=trim(ctx%path)), &
                    trim(ctx%content), ctx%line, counts=ctx%counts)
        end subroutine
    end subroutine

    !> Set the parameters of a function-like macro.
    !!
    !! @param[inout] m    Macro
    !! @param[in]    list Text between the parentheses. A last item that ends
    !!                    with `...` makes the macro variadic.
    !!
    !! @private
    subroutine set_parameters(m, list)
        type(macro), intent(inout)  :: m
        character(*), intent(in)    :: list
        !private
        character(:), allocatable :: name
        integer :: i, n, first, last

        m%is_function = .true.
        m%is_variadic = index(list, '...') > 0
        n = 0
        if (verify(list, BLANKS) > 0) then
            n = 1
            do i = 1, len(list)
                if (list(i:i) == ',') n = n + 1
            end do
        end if
        if (m%is_variadic) n = n - 1
        if (allocated(m%params)) deallocate(m%params)
        allocate(m%params(n))
        first = 1
        do i = 1, n
            last = first + index(list(first:) // ',', ',') - 2
            call strip(name, list(first:last))
            m%params(i)%chars = name
            first = last + 2
        end do
    end subroutine

    !> Text without the blanks and tabs around it.
    !! @private
    pure subroutine strip(res, text)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: text
        !private
        integer :: first

        first = verify(text, BLANKS)
        if (first == 0) then
            res = ''
        else
            res = text(first:verify(text, BLANKS, back=.true.))
        end if
    end subroutine

    !> Whether a macro is one of those that the standard predefines.
    !! @private
    pure logical function is_predefined(name) result(res)
        character(*), intent(in) :: name

        select case (name)
        case ('__FILE__', '__LINE__', '__DATE__', '__TIME__', '__STDF__')
            res = .true.
        case default
            res = .false.
        end select
    end function

    !> Whether a name is in a replacement text, outside character literals.
    !! @private
    pure logical function has_name(text, name) result(res)
        character(*), intent(in) :: text
        character(*), intent(in) :: name
        !private
        integer :: i, first
        character :: quote

        res = .false.
        if (index(text, name) == 0) return
        quote = ' '
        first = 0   ! start of the current word
        do i = 1, len(text) + 1
            if (i <= len(text)) then
                if (quote /= ' ') then
                    if (text(i:i) == quote) quote = ' '
                    cycle
                end if
                if (verify(text(i:i), IDENT_CHARS) == 0) then
                    if (first == 0) first = i
                    cycle
                end if
                if (text(i:i) == '"' .or. text(i:i) == "'") quote = text(i:i)
            end if
            if (first > 0) then
                res = i - first == len(name)
                if (res) res = text(first:i - 1) == name
                if (res) return
            end if
            first = 0
        end do
    end function

    !> Whether two definitions are the same (J3 do26, do28, df34): same kind of
    !! macro, same parameters, and same text, where all the blanks between
    !! two tokens count as one.
    !! @private
    pure logical function same_definition(a, b) result(res)
        type(macro), intent(in) :: a
        type(macro), intent(in) :: b
        !private
        integer :: i, j
        character :: quote

        res = .false.
        if (a%is_function .neqv. b%is_function) return
        if (a%is_variadic .neqv. b%is_variadic) return
        if (a%is_function) then
            if (size(a%params) /= size(b%params)) return
            do i = 1, size(a%params)
                if (a%params(i)%chars /= b%params(i)%chars) return
            end do
        end if

        quote = ' '
        i = 1; j = 1
        do while (i <= len(a%value) .and. j <= len(b%value))
            if (quote == ' ' .and. verify(a%value(i:i), BLANKS) == 0 .and. verify(b%value(j:j), BLANKS) == 0) then
                i = i + verify(a%value(i:) // '|', BLANKS) - 1
                j = j + verify(b%value(j:) // '|', BLANKS) - 1
                cycle
            end if
            if (a%value(i:i) /= b%value(j:j)) return
            if (quote /= ' ') then
                if (a%value(i:i) == quote) quote = ' '
            else if (a%value(i:i) == '"' .or. a%value(i:i) == "'") then
                quote = a%value(i:i)
            end if
            i = i + 1
            j = j + 1
        end do
        res = verify(a%value(i:), BLANKS) == 0 .and. verify(b%value(j:), BLANKS) == 0
    end function

    !> Process a `#undef` directive.
    !!
    !! Removes the specified macro from the active macro table.
    !! Undefining a name that is not defined does nothing, as in C
    !! (`#undef X` before `#define X` is a common idiom).
    !!
    !! `defined` cannot be undefined (J3 pm12). Undefining a predefined macro
    !! (ud02) is an error with `global%strict_rules`, and a warning otherwise.
    !!
    !! @param[in]    ctx
    !!   Source context containing the complete `#undef` directive.
    !! @param[inout] macros
    !!   Active macro table updated in place.
    !! @param[in]    token
    !!   Directive keyword, typically `"undef"`.
    !!
    !! @ingroup group_define
    subroutine handle_undef(ctx, macros, token)
        type(context), intent(in)                   :: ctx
        type(macro), allocatable, intent(inout)     :: macros(:)
        character(*), intent(in)                    :: token
        !private
        character(:), allocatable :: name
        integer :: i, n

        n = size_of(macros)
        call directive_name_to(name, ctx, token)
        if (name == 'defined') then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Reserved macro name', &
                    label=label_type('"defined" cannot be undefined', index(ctx%content, name), len(name)), &
                    source=trim(ctx%path)), &
                    trim(ctx%content), ctx%line, counts=ctx%counts)
            return
        end if
        if (is_predefined(name)) then
            call report(diagnostic_report(merge(LEVEL_ERROR, LEVEL_WARNING, global%strict_rules), &
                    message='Predefined macro', &
                    label=label_type('A predefined macro cannot be undefined', index(ctx%content, name), len(name)), &
                    source=trim(ctx%path)), &
                    trim(ctx%content), ctx%line, counts=ctx%counts)
        end if
        do i = 1, n
            if (macros(i) == name) then
                call remove(macros, i)
                exit
            end if
        end do
    end subroutine
end module
