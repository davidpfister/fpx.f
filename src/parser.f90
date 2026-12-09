!> @file
!! @defgroup group_parser Parser
!! Fortran Preprocessor (fpx) - core parsing and preprocessing module
!!
!! This module implements a full-featured, modern Fortran preprocessor supporting:
!! - C-style line continuations with `\` and `\\`
!! - Fortran-style `&` continuations
!! - `#define`, `#undef`, object-like and function-like macros with variadic support
!! - `#include` with proper path resolution and recursion guard
!! - Conditional compilation: `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif`
!! - Non-standard `#for` directive
!! - C-style `/* ... */` comments (nestable aware)
!! - Macro expansion with argument substitution and stringification (`#`) / token-pasting (`##`)
!! - Interactive REPL mode when reading from stdin
!! - Multiple entry points for file-to-file, unit-to-unit, etc.
!! - Support ${x} for substituting macro name
!!
!! The preprocessor is designed to be standards-conforming where possible while adding
!! useful extensions (variadic macros, better diagnostics, include path handling).
!!
!! @par Processing Pipeline
!! Source files are processed in several stages:
!!
!! 1. Input acquisition from files, units, or stdin
!! 2. C-style continuation handling (`\`, `\\`)
!! 3. Fortran continuation handling (`&`)
!! 4. C-style block comment removal
!! 5. Directive recognition and execution
!! 6. Conditional compilation evaluation
!! 7. Macro expansion
!! 8. Emission to the output stream
!!
!! Include files recursively invoke the same processing pipeline.
!!
!! @par Parser State
!! The parser maintains module-level state describing:
!! - current source file,
!! - line continuation status,
!! - comment state,
!! - deferred reprocessing buffers,
!! - interactive mode output state.
!!
!! This state is reset at the beginning of each top-level preprocessing run.
!!
!! The parser coordinates several specialized subsystems:
!!
!! - @ref group_define     for macro definition directives,
!! - @ref group_include    for include processing,
!! - @ref group_macro      for macro expansion,
!! - @ref group_conditional for conditional compilation,
!! - @ref group_for        for non-standard loop directives,
!! - @ref group_diagnostics for reporting.
!!
!! @par fpx Extensions
!! In addition to standard preprocessing facilities, fpx provides:
!! - `#for` / `#endfor`
!! - `${NAME}` macro insertion
!! - implicit continuation support
!! - interactive REPL mode
!! - enhanced diagnostics
!! @section parser_examples Examples
!!
!! 1. Preprocess a file to stdout:
!! @code{.f90}
!!    call preprocess('input.F90')
!! @endcode
!!
!! 2. Preprocess a file and write to another file:
!! @code{.f90}
!!    call preprocess('src/main.F90', 'preprocessed/main.F90')
!! @endcode
!!
!! 3. Use in a build system with unit numbers:
!! @code{.f90}
!!    integer :: iu, ou
!!    open(newunit=iu, file='input.F90')
!!    open(newunit=ou, file='output.F90')
!!    call preprocess(iu, ou)
!!    close(iu); close(ou)
!!    ...
!! @endcode
!!
!! 4. Interactive mode (stdin to stdout):
!! @code
!!    $ ./fpx
!!     [in]  #define PI 3.1415926535
!!     [out]
!!     [in]  real :: x = PI*2
!!     [out] real :: x = 3.1415926535*2
!!     [in]  (empty line or 'quit' to exit)
!! @endcode
module fpx_parser
    use, intrinsic :: iso_fortran_env, only: stdout => output_unit, iostat_end, iostat_eor, stdin => input_unit
    use, intrinsic :: iso_c_binding, only: c_char, c_size_t, c_ptr, c_null_ptr, c_associated, c_funloc
    use fpx_constants
    use fpx_string
    use fpx_logging
    use fpx_macro
    use fpx_compiler, only: get_compiler
    use fpx_conditional
    use fpx_define
    use fpx_diagnostics
    use fpx_include
    use fpx_path
    use fpx_global
    use fpx_context
    use fpx_line
    use fpx_for

    implicit none; private

    public :: preprocess,  &
            global

    !> Generic interface to start preprocessing from various sources/sinks
    !!
    !! Allows preprocessing:
    !! - file to stdout
    !! - file to file
    !! - unit to file
    !! - unit to unit (most flexible, used internally for #include)
    !!
    !! @section preprocess_overloads Overloads
    !!
    !! @code{.f90}preprocess(character(*))@endcode
    !! Preprocess a source file and write to stdout.
    !!
    !! @code{.f90}preprocess(character(*), character(*))@endcode
    !! Preprocess a source file and write to another file.
    !!
    !! @code{.f90}preprocess(integer, integer)@endcode
    !! Preprocess an already-open input unit to an output unit.
    !!
    !! @code{.f90}preprocess(integer, character(*))@endcode
    !! Preprocess an already-open input unit to a file.
    !!
    !! @ingroup group_parser
    interface preprocess
        module procedure :: preprocess_file
        module procedure :: preprocess_file_to_unit
        module procedure :: preprocess_unit_to_file
        module procedure :: preprocess_unit_to_unit
    end interface

    character(256) :: name                              !< Current source file name (without path)
    logical        :: c_continue                        !< Flags for C-style continuation
    logical        :: f_continue                        !< Flags for Fortran-style continuation
    logical        :: in_comment                        !< Internal state flags
    logical        :: reprocess                         !< Internal state flags
    logical        :: stitch                            !< Internal state flags
    logical        :: in_block_comment                  !< Inside a C block comment `/* ... */`
    logical        :: in_loop_directive                 !< Inside a `#for` block
    logical        :: at_end_of_file                    !< Processing the lines still pending at end of file
    character(:), allocatable :: res                    !< Accumulated result line buffers
    character(:), allocatable :: tmp                    !< Accumulated temporary line buffers
    character(:), allocatable :: line                   !< Raw input line
    character(:), allocatable :: continued_line         !< Raw and continued input line
    integer :: iline                                    !< Current line number position
    integer :: icontinuation                            !< Continuation position
    character(*), parameter :: IDENT_CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_' !< Name characters

contains

    !> Preprocess a file and write result to an optional output file (default: stdout)
    !! Opens the input file, determines the base filename for error messages,
    !! opens the output file if requested, and delegates to the unit-to-unit routine.
    !! @param[in] filepath   Path to the input source file
    !! @param[in] outputfile Optional path to the output file; if absent output goes to stdout
    !!
    !! @ingroup group_parser
    subroutine preprocess_file(filepath, outputfile)
        character(*), intent(in)            :: filepath
        character(*), intent(in), optional  :: outputfile
        !private
        integer :: iunit, ierr, ounit

        call reset_diagnostics()
        open(newunit=iunit, file=filepath, status='old', action='read', iostat=ierr)
        if (ierr /= 0) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening input file: ' // trim(filepath), &
                    source=trim(filepath)), &
                    ''))
            return
        end if

        if (present(outputfile)) then
            open(newunit=ounit, file=outputfile, status='replace', action='write', iostat=ierr)
            if (ierr /= 0) then
                call printf(render(diagnostic_report(LEVEL_ERROR, &
                        message='Error opening output file: ' // trim(outputfile), &
                        source=trim(outputfile)), &
                        ''))
                close(iunit)
                return
            end if
        else
            ounit = stdout
        end if

        call preprocess_unit_to_unit(iunit, ounit, filepath)
        close(iunit)
        if (ounit /= stdout) close(ounit)
    end subroutine

    !> Preprocess from an already-open input unit and write to a file
    !! The input unit belongs to the caller and is left open.
    !! @param[in] iunit Input unit (must already be open for reading)
    !! @param[in] ofile Output filename
    !!
    !! @ingroup group_parser
    subroutine preprocess_unit_to_file(iunit, ofile)
        integer, intent(in)         :: iunit
        character(*), intent(in)    :: ofile
        !private
        integer :: ierr, ounit

        call reset_diagnostics()
        open(newunit=ounit, file=ofile, status='replace', action='write', iostat=ierr)
        if (ierr /= 0) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening output file: ' // trim(ofile), &
                    source=trim(ofile)), &
                    ''))
            return
        end if

        call preprocess(iunit, ounit)
        close(ounit)
    end subroutine

    !> Preprocess a file and write to an already-open output unit
    !! The output unit belongs to the caller and is left open.
    !! @param[in] ifile Input filename
    !! @param[in] ounit Output unit (already open for writing)
    !!
    !! @ingroup group_parser
    subroutine preprocess_file_to_unit(ifile, ounit)
        character(*), intent(in)    :: ifile
        integer, intent(in)         :: ounit
        !private
        integer :: iunit, ierr

        call reset_diagnostics()
        open(newunit=iunit, file=ifile, status='old', action='read', iostat=ierr)
        if (ierr /= 0) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening input file: ' // trim(ifile), &
                    source=trim(ifile)), &
                    ''))
            return
        end if

        call preprocess_unit_to_unit(iunit, ounit, ifile)
        close(iunit)
    end subroutine

    !> Core preprocessing routine: read from iunit, write to ounit
    !! Sets up a clean macro environment for the top-level file,
    !! resets conditional compilation state, and calls the worker routine.
    !!
    !! A local copy of the global macro table is created so that
    !! preprocessing sessions remain isolated while preserving
    !! command-line definitions.
    !!
    !! Both units belong to the caller and are left open.
    !!
    !! @param[in] iunit    Input unit
    !! @param[in] ounit    Output unit
    !! @param[in] filepath (optional) Path the input was opened with, used for
    !!                     `__FILE__` and diagnostics. By default it is asked
    !!                     from the unit (`<stdin>` for standard input).
    !!
    !! @ingroup group_parser
    subroutine preprocess_unit_to_unit(iunit, ounit, filepath)
        integer, intent(in) :: iunit
        integer, intent(in) :: ounit
        character(*), intent(in), optional :: filepath
        !private
        type(macro), allocatable :: macros(:)

        call reset_diagnostics()
        if (present(filepath)) then
            name = source_name(filepath)
        else if (iunit == stdin) then
            name = '<stdin>'
        else
            inquire(unit=iunit, name=name)
            name = source_name(name)
        end if
        if (.not. allocated(global%macros)) allocate(global%macros(0))
        allocate(macros(size_of(global%macros)), source=global%macros)
        ! __COMPILER__ is the compiler that runs fpx when fpx is the standalone
        ! preprocessor (FC, or the calling compiler), and the compiler that
        ! built fpx when it is used as a library.
        if (global%extra_macros .and. .not. is_defined('__COMPILER__', macros)) &
            call add(macros, '__COMPILER__', get_compiler(global%is_standalone))
        if (.not. allocated(global%undef)) allocate(global%undef(0))
        if (.not. allocated(global%includedir)) allocate(global%includedir(0))

        cond_depth = 0; cond_overflow = 0
        cond_stack(1)%active = .true.
        cond_stack(1)%has_met = .false.

        ! Start from a clean state, whatever a previous call left behind
        ! (for instance a file ending inside a comment or a #for block).
        reprocess = .false.;  c_continue = .false.; f_continue = .false.
        in_comment = .false.; stitch = .false.
        in_block_comment = .false.; in_loop_directive = .false.; at_end_of_file = .false.
        call reset_forloop()
        icontinuation = 1; iline = 0
        continued_line = ''; res = ''; tmp = ''; line = ''

        call preprocess_unit(iunit, ounit, macros, .false.)
        deallocate(macros)
    end subroutine

    !> Worker routine that reads lines, handles continuations, comments and directives
    !! @par Main Loop
    !! The routine repeatedly:
    !! - reads a physical line,
    !! - merges continuations,
    !! - processes directives,
    !! - performs macro expansion,
    !! - handles deferred Fortran continuation stitching,
    !! - emits output.
    !!
    !! @param[in]    iunit       Input unit
    !! @param[in]    ounit       Output unit
    !! @param[inout] macros(:)   Current macro table (passed by value between include levels)
    !! @param[in]    from_include True if called recursively from #include
    !!
    !! @ingroup group_parser
    recursive subroutine preprocess_unit(iunit, ounit, macros, from_include)
        integer, intent(in)                     :: iunit
        integer, intent(in)                     :: ounit
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(in)                     :: from_include
        !private
        integer :: ierr, n
        character(len(name)) :: parent_name
        integer :: parent_line
        logical :: double_bs

        ! An included file has its own name and line numbers (__FILE__,
        ! __LINE__, diagnostics, and the directory of its own #include).
        if (from_include) then
            parent_name = name; parent_line = iline
            inquire(unit=iunit, name=name)
            name = source_name(name)
            iline = 0
        end if

        do
            if (global%interactive) write(*, '(/a)', advance='no') ' [in]  '  ! Command line prompt
            call read_line(iunit, line, ierr)

            if (global%interactive) then
                if (line == '') exit
                if (lowercase(trim(adjustl(line))) == 'quit') exit
            end if
            if (ierr /= 0) then
                if (ierr == iostat_end .and. from_include) f_continue = tail(tmp) == '&'
                exit
            end if
            iline = iline + 1

            if (c_continue) then
                ! The backslash-newline is removed and the leading blanks of the
                ! next line are dropped, but blanks that separate two names or
                ! numbers become one space, so that they are not glued into a
                ! single token (a\ then '   b' gives 'a b', not 'ab').
                icontinuation = min(icontinuation, len(continued_line))
                if (icontinuation > 0 .and. len_trim(line) > 0 .and. verify(line(1:1), ' ' // achar(9)) == 0) then
                    if (verify(continued_line(icontinuation:icontinuation), IDENT_CHARS) == 0 .and. &
                            verify(head(adjustl(line)), IDENT_CHARS) == 0) then
                        continued_line = continued_line(:icontinuation) // ' '
                        icontinuation = icontinuation + 1
                    end if
                end if
                continued_line = continued_line(:icontinuation) // trim(adjustl(line))
            else
                continued_line = trim(adjustl(line))
            end if
            n = len_trim(continued_line); if (n == 0) cycle

            ! Check for line continuation with '\'
            if (verify(continued_line(n:n), '\') == 0) then
                ! Check for line break with '\\'
                double_bs = .false.
                if (n >= 2) double_bs = continued_line(n - 1:n) == '\\'
                if (double_bs .and. global%line_break) then
                    c_continue = .true.
                    continued_line = continued_line(:len_trim(continued_line) - 2) // new_line('A')  ! Strip '\\'
                    icontinuation = len_trim(continued_line)
                else
                    c_continue = .true.
                    icontinuation = len_trim(continued_line) - 1
                    continued_line = continued_line(:icontinuation)
                end if
                cycle
            else
                c_continue = .false.

                tmp = process_line(continued_line, ounit, name, iline, macros, stitch)
                if (len_trim(tmp) == 0) cycle

                in_comment = head(tmp) == '!'

                if (merge(head(res) == '!', in_comment, len_trim(res) > 0)) then
                    f_continue = tail(tmp) == '&'
                else
                    if (in_comment .and. f_continue) cycle
                    f_continue = .not. in_comment .and. tail(tmp) == '&'
                end if

                if ((.not. global%disable_continuation) .and. (f_continue .or. stitch)) then
                    reprocess = .true.
                    res = concat(res, tmp)
                else
                    if (reprocess) then
                        if (.not. in_comment .and. head(res) == '!') then
                            if (is_in_forloop()) then
                                call add_to_loop(res)
                            else
                                write(ounit, '(A)') res
                            end if
                            res = process_line(tmp, ounit, name, iline, macros, stitch)
                        else
                            res = process_line(concat(res, tmp), ounit, name, iline, macros, stitch)
                        end if
                        reprocess = .false.
                    else
                        res = trim(tmp)
                    end if

                    if (is_in_forloop()) then
                        call add_to_loop(res)
                    else
                        if (global%interactive) write(*, '(/a)', advance='no') ' [out] '  ! Command line prompt
                        write(ounit, '(A)') res
                    end if
                    res = ''
                end if
            end if
        end do

        ! The file ends while lines are still being joined (a last line ending
        ! with '&', or a macro call waiting for its ')'): process and write
        ! what was collected instead of dropping it. An included file leaves
        ! them to the including file, which continues after the #include.
        if (reprocess .and. .not. from_include) then
            at_end_of_file = .true.
            res = process_line(res, ounit, name, iline, macros, stitch)
            at_end_of_file = .false.
            if (len_trim(res) > 0) then
                if (is_in_forloop()) then
                    call add_to_loop(res)
                else
                    write(ounit, '(A)') res
                end if
            end if
            res = ''; reprocess = .false.
        end if
        if (in_block_comment .and. .not. from_include) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Unterminated comment at end of file', &
                    label=label_type('Missing end of comment', 1, max(len_trim(line), 1)), &
                    source=name), &
                    trim(line), iline))
        end if
        if (from_include) then
            name = parent_name; iline = parent_line
            return
        end if
        if (cond_depth > 0) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Unclosed conditional block at end of file', &
                    source=name), &
                    trim(line), iline))
        else if (c_continue) then
            call printf(render(diagnostic_report(LEVEL_ERROR, &
                    message='Unexpected character', &
                    label=label_type('Trailing new line "\"', len(trim(line)), 1), &
                    source=name), &
                    trim(line), iline))
        end if
    end subroutine

    !> Read a whole record, whatever its length.
    !!
    !! The record is read in chunks with non-advancing input. A last line
    !! without a line terminator is returned like any other line.
    !!
    !! @param[in]  iunit Input unit
    !! @param[out] line  The record, without its line terminator
    !! @param[out] ierr  0 on success, otherwise the `iostat` of the read
    !!                   (`iostat_end` at the end of the file)
    !!
    !! @ingroup group_parser
    subroutine read_line(iunit, line, ierr)
        integer, intent(in)                     :: iunit
        character(:), allocatable, intent(out)  :: line
        integer, intent(out)                    :: ierr
        !private
        character(MAX_LINE_LEN) :: chunk
        integer :: n

        line = ''
        do
            read(iunit, '(A)', advance='no', size=n, iostat=ierr) chunk
            line = line // chunk(:n)
            if (ierr /= 0) exit
        end do
        if (ierr == iostat_eor) then
            ierr = 0
        else if (ierr == iostat_end .and. len(line) > 0) then
            ierr = 0  ! last line without a line terminator
        end if
    end subroutine

    !> Process a single (possibly continued) line - handles directives and macro expansion
    !! Responsibilities:
    !! - Strip or terminate C-style block comments (`/* ... */`)
    !! - Detect and delegate preprocessor directives (`#define`, `#include`, conditionals, etc.)
    !! - Perform macro expansion when the line is in an active conditional block
    !! - Return whether the next line should be stitched (for Fortran `&` continuation inside macros)
    !! This routine acts as the dispatcher for all preprocessing
    !! directives and ordinary source lines.
    !!
    !! Directives are interpreted immediately, whereas ordinary
    !! lines undergo macro expansion only when the current
    !! conditional compilation state is active.
    !! @param[in]    current_line Input line (already continued and trimmed)
    !! @param[in]    ounit        Output unit (used only for diagnostics inside called routines)
    !! @param[in]    filepath     Current file name (for error messages)
    !! @param[in]    linenum      Current line number (for error messages)
    !! @param[inout] macros(:)    Macro table
    !! @param[out]   stch         Set to .true. if the expanded line ends with `&` (stitch next line)
    !! @return                    Processed line (directives removed, macros expanded)
    !!
    !! @see 
    !! @link fpx_macro::expand_all expand_all @endlink
    !! @link fpx_define::handle_define handle_define @endlink
    !! @link fpx_include::handle_include handle_include @endlink
    !!
    !! @ingroup group_parser
    recursive function process_line(current_line, ounit, filepath, linenum, macros, stch) result(rst)
        character(*), intent(in)                :: current_line
        integer, intent(in)                     :: ounit
        character(*), intent(inout)             :: filepath
        integer, intent(inout)                  :: linenum
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stch
        character(:), allocatable               :: rst
        !private
        character(:), allocatable :: trimmed_line
        logical :: active
        integer :: idx, n
        type(context) :: ctx

        rst = ''; stch = .false.
        trimmed_line = trim(adjustl(strip_block_comments(trim(adjustl(current_line)), in_block_comment)))
        n = len(trimmed_line); if (n == 0) return

        active = is_active()
        ctx = context(trimmed_line, linenum, filepath)
        if (head(trimmed_line) == '#') then
            ! Directives (#if, #ifdef, ...) see the predefined macros of this
            ! line; other lines get them from expand_all.
            call update_builtin_macros(macros, ctx, global%extra_macros)
            if (len(trimmed_line) == 1) then
                return  !null directive
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'for') .and. global%support_forloop .and. active) then
                ! Loops only run in active blocks, and not at all when they are
                ! disabled (--std): #for is then an unknown directive.
                in_loop_directive = .true.
                call handle_for(ctx, macros, 'for')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'endfor') .and. global%support_forloop .and. active) then
                in_loop_directive = .false.
                call handle_endfor(ctx, ounit, c_funloc(process_line), macros, 'endfor')
                in_loop_directive = is_in_forloop()
            else if (in_loop_directive) then
                rst = trimmed_line
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'define') .and. active) then
                call handle_define(ctx, macros, 'define')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'undef') .and. active) then
                call handle_undef(ctx, macros, 'undef')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'warning') .and. active) then
                call handle_warning(ctx, macros, 'warning')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'error') .and. active) then
                call handle_error(ctx, macros, 'error')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'include') .and. active) then
                call handle_include(ctx, ounit, preprocess_unit, macros, 'include')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'line') .and. active) then
                ! #line sets the number of the next line and, optionally, the
                ! file name, for __LINE__, __FILE__ and diagnostics.
                call handle_line(ctx, 'line')
                linenum = ctx%line
                filepath = ctx%path
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'ifdef')) then
                call handle_ifdef(ctx, macros, 'ifdef')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'ifndef')) then
                call handle_ifndef(ctx, macros, 'ifndef')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'elifdef')) then
                call handle_elifdef(ctx, macros, 'elifdef')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'elifndef')) then
                call handle_elifndef(ctx, macros, 'elifndef')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'if')) then
                call handle_if(ctx, macros, 'if')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'elif')) then
                call handle_elif(ctx, macros, 'elif')
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'else')) then
                call handle_else(ctx)
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'endif')) then
                call handle_endif(ctx)
            else if (starts_with(lowercase(adjustl(trimmed_line(2:))), 'pragma') .and. active) then
                rst = ctx%content
            else
                return
            end if
        else if (active) then
            if (.not. global%expand_macros .or. is_in_forloop()) then
                rst = trimmed_line
            else
                rst = adjustl(expand_all(ctx, macros, stch, global%extra_macros, global%implicit_continuation, &
                        global%implicit_continuation, &
                        final=at_end_of_file .or. global%disable_continuation))
            end if
        end if
    end function

    !> Name of a source file as shown by `__FILE__` and in diagnostics: the
    !! path relative to the current directory when the file is below it, and
    !! the path as given otherwise (without a leading `./`).
    !!
    !! @param[in] filepath Path of the file
    !! @return             Display name
    !!
    !! @ingroup group_parser
    function source_name(filepath) result(res)
        character(*), intent(in)  :: filepath
        character(:), allocatable :: res
        !private
        character(:), allocatable :: dir, prefix
        integer :: n, i

        res = strip_dot(trim(filepath))
        dir = cwd()
        n = len(dir)
        if (n == 0 .or. len(res) <= n + 1) return
        if (verify(res(n + 1:n + 1), '/\') /= 0) return
        prefix = res(:n)
        do i = 1, n
            if (prefix(i:i) == '/') prefix(i:i) = '\'
            if (dir(i:i) == '/') dir(i:i) = '\'
        end do
#ifdef _WIN32
        prefix = lowercase(prefix); dir = lowercase(dir)
#endif
        ! Some compilers give the name of an open file as the current
        ! directory joined to the name it was opened with ('<cwd>/./x.inc').
        if (prefix == dir) res = strip_dot(res(n + 2:))
    contains
        !> The path without its leading './' segments.
        pure function strip_dot(path) result(r)
            character(*), intent(in)  :: path
            character(:), allocatable :: r

            r = path
            do while (len(r) > 2)
                if (r(1:2) /= './' .and. r(1:2) /= '.\') exit
                r = r(3:)
            end do
        end function
    end function

    !> Remove the C block comments from a line.
    !!
    !! The text before and after a comment is kept, and several comments on
    !! the same line are removed. A comment that separates two tokens is
    !! replaced by a space, as in C. A comment opener inside a string literal
    !! (`'...'` or `"..."`) does not start a comment.
    !!
    !! @note The comment delimiters are never written literally in this
    !! routine: the sources of fpx are themselves run through a C
    !! preprocessor, which would take them for a comment. In a Fortran line, quotes after a
    !! `!` comment are not string delimiters (`! don't`); in a directive line
    !! `!` is the C operator.
    !!
    !! @param[in]    line   Input line
    !! @param[inout] in_cmt `.true.` when the line starts inside a comment;
    !!                      on return, `.true.` if a comment is still open
    !! @return              The line without its comments
    !!
    !! @ingroup group_parser
    function strip_block_comments(line, in_cmt) result(res)
        character(*), intent(in)    :: line
        logical, intent(inout)      :: in_cmt
        character(:), allocatable   :: res
        !private
        character(*), parameter :: COPEN = '/' // '*', CCLOSE = '*' // '/'
        integer :: i, n
        character :: quote
        logical :: directive, fortran_comment

        if (.not. in_cmt .and. index(line, COPEN) == 0) then
            res = line
            return
        end if

        n = len(line)
        res = ''; quote = ' '
        directive = head(line) == '#'
        fortran_comment = .false.
        i = 1
        do while (i <= n)
            if (in_cmt) then
                if (line(i:min(i + 1, n)) == CCLOSE) then
                    in_cmt = .false.
                    i = i + 2
                    ! One space where the comment was, never two
                    if (len(res) > 0 .and. i <= n) then
                        if (res(len(res):) /= ' ' .and. line(i:i) /= ' ') then
                            res = res // ' '
                        else if (res(len(res):) == ' ' .and. line(i:i) == ' ') then
                            i = i + 1
                        end if
                    end if
                else
                    i = i + 1
                end if
                cycle
            end if
            if (quote /= ' ') then
                if (line(i:i) == quote) quote = ' '
            else if (line(i:min(i + 1, n)) == COPEN) then
                in_cmt = .true.
                i = i + 2
                cycle
            else if ((line(i:i) == '"' .or. line(i:i) == "'") .and. .not. fortran_comment) then
                quote = line(i:i)
            else if (line(i:i) == '!' .and. .not. directive) then
                fortran_comment = .true.
            end if
            res = res // line(i:i)
            i = i + 1
        end do
        res = trim(res)
    end function
end module
