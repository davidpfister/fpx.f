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
!! - C-style `/* ... */` comments (on directive lines only when `global%block_comments` is off)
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
!! The state of a run (current source file, line continuation status,
!! comment state, deferred reprocessing buffers, open conditional and
!! `#for` blocks, include chain and diagnostic counts) is held in a
!! @link fpx_state::run_state run_state @endlink object that each
!! top-level call of @ref preprocess creates and passes down. The module
!! has no variable of its own, so that several sources can be preprocessed
!! at the same time, for instance by the threads of an OpenMP loop:
!! @code{.f90}
!!    !$omp parallel do
!!    do i = 1, size(files)
!!        call preprocess(files(i)%chars, outputs(i)%chars, counts(i))
!!    end do
!! @endcode
!! The options in @link fpx_global::global global @endlink are only read
!! during a run: set them before the parallel region.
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
    use fpx_constants
    use fpx_string
    use fpx_logging
    use fpx_macro
    use fpx_compiler, only: get_compiler_to
    use fpx_conditional
    use fpx_define
    use fpx_diagnostics
    use fpx_include
    use fpx_path
    use fpx_global
    use fpx_context
    use fpx_line
    use fpx_for
    use fpx_state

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
    !! Every overload takes an optional last argument `counts` of type
    !! @link fpx_logging::diagnostic_counts diagnostic_counts @endlink, which
    !! receives the number of errors and warnings reported by the run.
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

    character(*), parameter :: IDENT_CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_' !< Name characters

contains

    !> Preprocess a file and write result to an optional output file (default: stdout)
    !! Opens the input file, determines the base filename for error messages,
    !! opens the output file if requested, and delegates to the unit-to-unit routine.
    !! @param[in] filepath   Path to the input source file
    !! @param[in] outputfile Optional path to the output file; if absent output goes to stdout
    !! @param[out] counts   (optional) Number of errors and warnings reported
    !!
    !! @ingroup group_parser
    subroutine preprocess_file(filepath, outputfile, counts)
        character(*), intent(in)                        :: filepath
        character(*), intent(in), optional              :: outputfile
        type(diagnostic_counts), intent(out), optional  :: counts
        !private
        integer :: iunit, ierr, ounit

        open(newunit=iunit, file=filepath, status='old', action='read', iostat=ierr)
        if (ierr /= 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening input file: ' // trim(filepath), &
                    source=trim(filepath)), &
                    '', counts=counts)
            return
        end if

        if (present(outputfile)) then
            open(newunit=ounit, file=outputfile, status='replace', action='write', iostat=ierr)
            if (ierr /= 0) then
                call report(diagnostic_report(LEVEL_ERROR, &
                        message='Error opening output file: ' // trim(outputfile), &
                        source=trim(outputfile)), &
                        '', counts=counts)
                close(iunit)
                return
            end if
        else
            ounit = stdout
        end if

        call preprocess_unit_to_unit(iunit, ounit, filepath, counts)
        close(iunit)
        if (ounit /= stdout) close(ounit)
    end subroutine

    !> Preprocess from an already-open input unit and write to a file
    !! The input unit belongs to the caller and is left open.
    !! @param[in] iunit Input unit (must already be open for reading)
    !! @param[in] ofile Output filename
    !! @param[out] counts (optional) Number of errors and warnings reported
    !!
    !! @ingroup group_parser
    subroutine preprocess_unit_to_file(iunit, ofile, counts)
        integer, intent(in)                             :: iunit
        character(*), intent(in)                        :: ofile
        type(diagnostic_counts), intent(out), optional  :: counts
        !private
        integer :: ierr, ounit

        open(newunit=ounit, file=ofile, status='replace', action='write', iostat=ierr)
        if (ierr /= 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening output file: ' // trim(ofile), &
                    source=trim(ofile)), &
                    '', counts=counts)
            return
        end if

        call preprocess_unit_to_unit(iunit, ounit, counts=counts)
        close(ounit)
    end subroutine

    !> Preprocess a file and write to an already-open output unit
    !! The output unit belongs to the caller and is left open.
    !! @param[in] ifile Input filename
    !! @param[in] ounit Output unit (already open for writing)
    !! @param[out] counts (optional) Number of errors and warnings reported
    !!
    !! @ingroup group_parser
    subroutine preprocess_file_to_unit(ifile, ounit, counts)
        character(*), intent(in)                        :: ifile
        integer, intent(in)                             :: ounit
        type(diagnostic_counts), intent(out), optional  :: counts
        !private
        integer :: iunit, ierr

        open(newunit=iunit, file=ifile, status='old', action='read', iostat=ierr)
        if (ierr /= 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Error opening input file: ' // trim(ifile), &
                    source=trim(ifile)), &
                    '', counts=counts)
            return
        end if

        call preprocess_unit_to_unit(iunit, ounit, ifile, counts)
        close(iunit)
    end subroutine

    !> Core preprocessing routine: read from iunit, write to ounit
    !! Sets up a clean macro environment and a new run state for the
    !! top-level file, and calls the worker routine.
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
    !! @param[out] counts  (optional) Number of errors and warnings reported
    !!
    !! @ingroup group_parser
    subroutine preprocess_unit_to_unit(iunit, ounit, filepath, counts)
        integer, intent(in)                             :: iunit
        integer, intent(in)                             :: ounit
        character(*), intent(in), optional              :: filepath
        type(diagnostic_counts), intent(out), optional  :: counts
        !private
        type(macro), allocatable :: macros(:)
        type(run_state), target :: st
        character(:), allocatable :: text

        if (present(filepath)) then
            call source_name(text, filepath)
            st%name = text
        else if (iunit == stdin) then
            st%name = '<stdin>'
        else
            inquire(unit=iunit, name=st%name)
            call source_name(text, st%name)
            st%name = text
        end if
        ! The settings are only read, so that runs can go on at the same time.
        if (allocated(global%macros)) then
            allocate(macros(size(global%macros)), source=global%macros)
        else
            allocate(macros(0))
        end if
        ! __COMPILER__ is the compiler that runs fpx when fpx is the standalone
        ! preprocessor (FC, or the calling compiler), and the compiler that
        ! built fpx when it is used as a library.
        if (global%extra_macros .and. .not. is_defined('__COMPILER__', macros)) then
            call get_compiler_to(text, global%is_standalone)
            call add(macros, '__COMPILER__', text)
        end if

        st%continued_line = ''; st%res = ''; st%tmp = ''; st%line = ''
        call preprocess_unit(iunit, ounit, macros, .false., st)
        deallocate(macros)
        if (present(counts)) counts = st%counts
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
    !! @param[inout] st          State of the run
    !!
    !! @ingroup group_parser
    recursive subroutine preprocess_unit(iunit, ounit, macros, from_include, st)
        integer, intent(in)                     :: iunit
        integer, intent(in)                     :: ounit
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(in)                     :: from_include
        type(run_state), intent(inout), target  :: st
        !private
        integer :: ierr, n
        character(:), allocatable :: out, text, name, parent_name
        integer :: parent_line
        logical :: double_bs, indented

        indented = .false.
        ! An included file has its own name and line numbers (__FILE__,
        ! __LINE__, diagnostics, and the directory of its own #include).
        if (from_include) then
            parent_name = st%name; parent_line = st%iline
            inquire(unit=iunit, name=st%name)
            call source_name(text, st%name)
            st%name = text
            st%iline = 0
        end if

        do
            if (global%interactive) write(*, '(/a)', advance='no') ' [in]  '  ! Command line prompt
            call read_line(iunit, st%line, ierr)

            if (global%interactive) then
                if (st%line == '') exit
                if (lowercase(trim(adjustl(st%line))) == 'quit') exit
            end if
            if (ierr /= 0) then
                if (ierr == iostat_end .and. from_include) st%f_continue = tail(st%tmp) == '&'
                exit
            end if
            st%iline = st%iline + 1

            if (st%c_continue) then
                ! The backslash-newline is removed and the leading blanks of the
                ! next line are dropped, but blanks that separate two names or
                ! numbers become one space, so that they are not glued into a
                ! single token (a\ then '   b' gives 'a b', not 'ab').
                st%icontinuation = min(st%icontinuation, len(st%continued_line))
                if (st%icontinuation > 0 .and. len_trim(st%line) > 0 .and. verify(st%line(1:1), ' ' // achar(9)) == 0) then
                    if (verify(st%continued_line(st%icontinuation:st%icontinuation), IDENT_CHARS) == 0 .and. &
                            verify(head(adjustl(st%line)), IDENT_CHARS) == 0) then
                        st%continued_line = st%continued_line(:st%icontinuation) // ' '
                        st%icontinuation = st%icontinuation + 1
                    end if
                end if
                st%continued_line = st%continued_line(:st%icontinuation) // trim(adjustl(st%line))
            else
                st%continued_line = trim(adjustl(st%line))
                indented = verify(head(st%line), ' ' // achar(9)) == 0
            end if
            n = len_trim(st%continued_line); if (n == 0) cycle

            ! Check for line continuation with '\'
            if (verify(st%continued_line(n:n), '\') == 0) then
                ! Check for line break with '\\'
                double_bs = .false.
                if (n >= 2) double_bs = st%continued_line(n - 1:n) == '\\'
                if (double_bs .and. global%line_break) then
                    st%c_continue = .true.
                    st%continued_line = st%continued_line(:len_trim(st%continued_line) - 2) // new_line('A')  ! Strip '\\'
                    st%icontinuation = len_trim(st%continued_line)
                else
                    st%c_continue = .true.
                    st%icontinuation = len_trim(st%continued_line) - 1
                    st%continued_line = st%continued_line(:st%icontinuation)
                end if
                cycle
            else
                st%c_continue = .false.

                if (st%in_call) then
                    ! The arguments of a macro call are gathered as they are
                    ! written, directives included, and expanded with the call.
                    call argument_line(st%tmp, st%continued_line, st%in_block_comment)
                else
                    call process_current((st%continued_line), ounit, macros, st, out)
                    st%tmp = out
                end if
                if (len_trim(st%tmp) == 0) cycle
                if (st%in_call) then
                    call join_argument(text, st%res, st%tmp, indented)
                    call open_call_to(name, text, macros)
                    st%stitch = global%implicit_continuation .and. len(name) > 0
                end if

                st%in_comment = head(st%tmp) == '!'

                if (merge(head(st%res) == '!', st%in_comment, len_trim(st%res) > 0)) then
                    st%f_continue = tail(st%tmp) == '&'
                else
                    if (st%in_comment .and. st%f_continue) cycle
                    st%f_continue = .not. st%in_comment .and. tail(st%tmp) == '&'
                end if

                if ((.not. global%disable_continuation) .and. (st%f_continue .or. st%stitch)) then
                    st%reprocess = .true.
                    if (st%in_call) then
                        st%in_call = len(name) > 0
                    else
                        call join_line(text, st%res, st%tmp, indented)
                        call open_call_to(name, text, macros)
                        st%in_call = len(name) > 0 .and. head(text) /= '!'
                        if (st%in_call) then
                            n = comment_start(text)
                            if (n > 1) text = trim(text(:n - 1))
                        end if
                    end if
                    call move_alloc(text, st%res)
                else
                    if (st%reprocess) then
                        st%included = .false.
                        if (.not. st%in_comment .and. head(st%res) == '!') then
                            call remove_marks(st%res)
                            if (is_in_forloop(st%loop)) then
                                call add_to_loop(st%loop, st%res)
                            else
                                write(ounit, '(A)') st%res
                            end if
                            st%res = ''; st%reprocess = .false.
                            call process_current((st%tmp), ounit, macros, st, out)
                        else
                            if (.not. st%in_call) call join_line(text, st%res, st%tmp, indented)
                            st%in_call = .false.
                            ! The statement is complete: if it gives an INCLUDE
                            ! line, the file is read as a new sequence of lines
                            st%res = ''; st%reprocess = .false.
                            call process_current(text, ounit, macros, st, out)
                        end if
                        if (st%included) cycle
                        st%res = out
                    else
                        st%res = trim(st%tmp)
                    end if

                    ! Kept until here: a joined line is expanded again
                    call remove_marks(st%res)
                    if (is_in_forloop(st%loop)) then
                        call add_to_loop(st%loop, st%res)
                    else
                        if (global%interactive) write(*, '(/a)', advance='no') ' [out] '  ! Command line prompt
                        write(ounit, '(A)') st%res
                    end if
                    st%res = ''
                end if
            end if
        end do

        ! The file ends while lines are still being joined (a last line ending
        ! with '&', or a macro call waiting for its ')'): process and write
        ! what was collected instead of dropping it. An included file leaves
        ! them to the including file, which continues after the #include.
        if (st%reprocess .and. .not. from_include) then
            st%at_end_of_file = .true.
            call process_current((st%res), ounit, macros, st, out)
            st%res = out
            call remove_marks(st%res)
            st%at_end_of_file = .false.
            if (len_trim(st%res) > 0) then
                if (is_in_forloop(st%loop)) then
                    call add_to_loop(st%loop, st%res)
                else
                    write(ounit, '(A)') st%res
                end if
            end if
            st%res = ''; st%reprocess = .false.; st%in_call = .false.
        end if
        if (from_include) then
            st%name = parent_name; st%iline = parent_line
            return
        end if
        call check_end_of_file(st)
    end subroutine

    !> Report what is still open at the end of the main file.
    !!
    !! Kept out of @ref preprocess_unit, which is recursive: the temporaries of
    !! the diagnostics would take room on the stack at each level of inclusion.
    !!
    !! @param[inout] st State of the run
    !!
    !! @ingroup group_parser
    subroutine check_end_of_file(st)
        type(run_state), intent(inout) :: st

        if (st%in_block_comment) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Unterminated comment at end of file', &
                    label=label_type('Missing end of comment', 1, max(len_trim(st%line), 1)), &
                    source=st%name), &
                    trim(st%line), st%iline, counts=st%counts)
        end if
        if (st%cond%depth > 0) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Unclosed conditional block at end of file', &
                    source=st%name), &
                    trim(st%line), st%iline, counts=st%counts)
        else if (st%c_continue) then
            call report(diagnostic_report(LEVEL_ERROR, &
                    message='Unexpected character', &
                    label=label_type('Trailing new line "\"', len(trim(st%line)), 1), &
                    source=st%name), &
                    trim(st%line), st%iline, counts=st%counts)
        end if
    end subroutine

    !> Text that a line adds to the arguments of a macro call left open.
    !!
    !! The comments are removed. A line that starts with `#` is not a
    !! directive there, but text of the argument.
    !!
    !! @param[out]   res    Text of the line, empty for a comment line
    !! @param[in]    line   Input line
    !! @param[inout] in_cmt Whether a C block comment is open
    !!
    !! @ingroup group_parser
    subroutine argument_line(res, line, in_cmt)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: line
        logical, intent(inout)                  :: in_cmt
        !private
        character(:), allocatable :: text
        integer :: pos

        if (global%block_comments) then
            call strip_block_comments(text, line, in_cmt, pos)
        else
            text = line
        end if
        pos = comment_start(text)
        if (pos > 0) text = text(:pos - 1)
        res = trim(adjustl(text))
    end subroutine

    !> Join a line to the arguments of a macro call left open.
    !!
    !! The `&` that ends the first line is removed. If the next line starts
    !! with `&`, everything up to it is removed as well; otherwise its leading
    !! blanks separate two tokens, and count as one blank.
    !!
    !! @param[out] res  Joined text
    !! @param[in]  text Text collected so far
    !! @param[in]  line Next line, without its comments and leading blanks
    !! @param[in]  indented Whether the next line has leading blanks
    !!
    !! @ingroup group_parser
    subroutine join_argument(res, text, line, indented)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: text
        character(*), intent(in)                :: line
        logical, intent(in)                     :: indented
        !private
        integer :: n

        n = len_trim(text)
        if (tail(text) == '&') n = n - 1
        if (head(line) == '&') then
            res = text(:n) // line(2:)
        else if (.not. indented .or. in_literal(text(:n)) .or. tail(text(:n)) == '(') then
            res = text(:n) // line
        else
            res = trim(text(:n)) // ' ' // line
        end if
    end subroutine

    !> Join two lines of a continued statement.
    !!
    !! Same as @link fpx_string::concat_to concat_to @endlink, except that two
    !! names separated by the leading blanks of the second line are not glued:
    !! `integer&` then ` x` gives `integer x`.
    !!
    !! @param[out] res      Joined text
    !! @param[in]  text     Text collected so far
    !! @param[in]  line     Next line, without its leading blanks
    !! @param[in]  indented Whether the next line has leading blanks
    !!
    !! @ingroup group_parser
    subroutine join_line(res, text, line, indented)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: text
        character(*), intent(in)                :: line
        logical, intent(in)                     :: indented
        !private
        integer :: n

        n = len_trim(text)
        if (indented .and. n > 1 .and. head(text) /= '!') then
            if (text(n:n) == '&' .and. verify(text(n - 1:n - 1), IDENT_CHARS) == 0 .and. &
                    verify(head(line), IDENT_CHARS) == 0) then
                if (.not. in_literal(text(:n - 1))) then
                    res = text(:n - 1) // ' ' // line
                    return
                end if
            end if
        end if
        call concat_to(res, text, line)
    end subroutine

    !> Process a line of the current file.
    !!
    !! Wrapper of @ref process_line for @ref preprocess_unit: the file name,
    !! the line number (changed by `#line`) and the stitch flag of the run
    !! are passed through local copies, so that they are not also reached
    !! through `st` while the line is processed.
    !!
    !! @param[in]    text    Line to process
    !! @param[in]    ounit   Output unit
    !! @param[inout] macros  Macro table
    !! @param[inout] st      State of the run
    !! @param[out]   rst     Processed line
    !!
    !! @ingroup group_parser
    recursive subroutine process_current(text, ounit, macros, st, rst)
        character(*), intent(in)                :: text
        integer, intent(in)                     :: ounit
        type(macro), allocatable, intent(inout) :: macros(:)
        type(run_state), intent(inout), target  :: st
        character(:), allocatable, intent(out)  :: rst
        !private
        character(len(st%name)) :: filepath
        integer :: linenum
        logical :: stch

        filepath = st%name; linenum = st%iline
        call process_line(rst, text, ounit, filepath, linenum, macros, stch, st)
        st%name = filepath; st%iline = linenum; st%stitch = stch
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
    !! - Detect and delegate preprocessor directives (`#define`, `#include`, conditionals, etc.)
    !! - Remove the C comments (`/* ... */`). When `global%block_comments` is off (`--std`), they are only
    !!   recognized on directive lines, and end with the line; elsewhere they are ordinary text.
    !! - Perform macro expansion when the line is in an active conditional block
    !! - Return whether the next line should be stitched (for Fortran `&` continuation inside macros)
    !! This routine acts as the dispatcher for all preprocessing
    !! directives and ordinary source lines.
    !!
    !! Directives are interpreted immediately, whereas ordinary
    !! lines undergo macro expansion only when the current
    !! conditional compilation state is active.
    !!
    !! The name of a directive is the whole word after `#`: `#elseif` is not
    !! `#else`. Any other name than those of fpx is reported with a warning
    !! and ignored, as is a name in upper case when
    !! `global%uppercase_directives` is off (`--std`).
    !!
    !! @param[in]    current_line Input line (already continued and trimmed)
    !! @param[in]    ounit        Output unit (used only for diagnostics inside called routines)
    !! @param[in]    filepath     Current file name (for error messages)
    !! @param[in]    linenum      Current line number (for error messages)
    !! @param[inout] macros(:)    Macro table
    !! @param[out]   stch         Set to .true. if the expanded line ends with `&` (stitch next line)
    !! @param[inout] st           State of the run
    !! @param[out]   rst          Processed line (directives removed, macros expanded), with
    !!                            the markers that @link fpx_macro::remove_marks remove_marks @endlink removes
    !!
    !! @see 
    !! @link fpx_macro::expand_all expand_all @endlink
    !! @link fpx_define::handle_define handle_define @endlink
    !! @link fpx_include::handle_include handle_include @endlink
    !!
    !! @ingroup group_parser
    recursive subroutine process_line(rst, current_line, ounit, filepath, linenum, macros, stch, st)
        character(:), allocatable, intent(out)  :: rst
        character(*), intent(in)                :: current_line
        integer, intent(in)                     :: ounit
        character(*), intent(inout)             :: filepath
        integer, intent(inout)                  :: linenum
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stch
        type(run_state), intent(inout), target  :: st
        !private
        character(:), allocatable :: trimmed_line, name
        logical :: active, folded, in_comment, done
        integer :: n, opened
        type(context) :: ctx

        rst = ''; stch = .false.
        opened = 0
        if (global%block_comments) then
            call strip_block_comments(trimmed_line, trim(adjustl(current_line)), st%in_block_comment, n)
            trimmed_line = trim(adjustl(trimmed_line))
        else
            trimmed_line = trim(adjustl(current_line))
            if (head(trimmed_line) == '#') then
                in_comment = .false.
                call strip_block_comments(trimmed_line, trim(adjustl(current_line)), in_comment, opened)
            end if
        end if
        n = len(trimmed_line); if (n == 0) return

        active = is_active(st%cond)
        if (head(trimmed_line) == '#') then
            call directive_keyword(name, trimmed_line, folded)
            ctx = context(trimmed_line, linenum, filepath)
            ctx%counts => st%counts
            if (opened > 0 .and. (active .or. is_conditional(name))) then
                ! The comment ends with the line, as nothing continues it
                call report_line(LEVEL_ERROR, 'Unterminated comment', &
                        'Comment not closed at the end of the directive line', opened, 2, &
                        trim(adjustl(current_line)), linenum, filepath, st)
            end if
            if (folded .and. active .and. .not. st%in_loop_directive) then
                call report_line(LEVEL_WARNING, 'Directive name in upper case', &
                        'The standard only recognizes #' // name, 1, index(lowercase(trimmed_line), name) + len(name) - 1, &
                        trimmed_line, linenum, filepath, st)
            end if
            ! Directives (#if, #ifdef, ...) see the predefined macros of this
            ! line; other lines get them from expand_all.
            call update_builtin_macros(macros, ctx, global%extra_macros)
            if (len(trimmed_line) == 1) return  ! null directive

            ! Loops only run in active blocks, and not at all when they are
            ! disabled (--std): #for is then an unknown directive.
            if (active .and. global%support_forloop) then
                select case (name)
                case ('for')
                    st%in_loop_directive = .true.
                    call handle_for(ctx, macros, 'for', st%loop)
                    return
                case ('endfor')
                    st%in_loop_directive = .false.
                    call handle_endfor(ctx, ounit, reprocess_line, macros, 'endfor', st)
                    st%in_loop_directive = is_in_forloop(st%loop)
                    return
                end select
            end if
            if (st%in_loop_directive) then
                rst = trimmed_line
                return
            end if

            ! The conditional directives are followed in skipped blocks as well
            select case (name)
            case ('if')
                call handle_if(ctx, macros, 'if', st%cond)
            case ('ifdef')
                call handle_ifdef(ctx, macros, 'ifdef', st%cond)
            case ('ifndef')
                call handle_ifndef(ctx, macros, 'ifndef', st%cond)
            case ('elif')
                call handle_elif(ctx, macros, 'elif', st%cond)
            case ('elifdef')
                call handle_elifdef(ctx, macros, 'elifdef', st%cond)
            case ('elifndef')
                call handle_elifndef(ctx, macros, 'elifndef', st%cond)
            case ('else')
                call handle_else(ctx, st%cond)
            case ('endif')
                call handle_endif(ctx, st%cond)
            end select
            if (.not. active .or. is_conditional(name)) return

            select case (name)
            case ('define')
                call handle_define(ctx, macros, 'define')
            case ('undef')
                call handle_undef(ctx, macros, 'undef')
            case ('warning')
                call handle_warning(ctx, macros, 'warning')
            case ('error')
                call handle_error(ctx, macros, 'error')
            case ('include')
                st%stitch = .false.
                call handle_include(ctx, ounit, preprocess_unit, macros, 'include', st)
                ! A macro call left open at the end of the included file
                ! continues on the next lines of this file.
                stch = st%stitch
            case ('line')
                ! #line sets the number of the next line and, optionally, the
                ! file name, for __LINE__, __FILE__ and diagnostics.
                call handle_line(ctx, 'line')
                linenum = ctx%line
                filepath = ctx%path
            case ('pragma')
                call check_pragma(ctx, macros, st)
                rst = ctx%content
            case default
                ! The line markers of other preprocessors (# 12 "file") are
                ! dropped without a message.
                if (verify(head(name), '0123456789') == 0 .and. len(name) > 0) return
                call report_line(LEVEL_WARNING, 'Unknown directive', 'This line is ignored', 1, len(trimmed_line), &
                        trimmed_line, linenum, filepath, st)
            end select
        else if (active) then
            ctx = context(trimmed_line, linenum, filepath)
            ctx%counts => st%counts
            if (.not. global%expand_macros .or. is_in_forloop(st%loop)) then
                rst = trimmed_line
            else
                call expand_all_to(rst, ctx, macros, stch, global%extra_macros, global%implicit_continuation, &
                        global%support_dollar_insert, &
                        final=st%at_end_of_file .or. global%disable_continuation, keep_marks=.true.)
                rst = adjustl(rst)
            end if

            ! INCLUDE line, as written or given by a macro. It stands where a
            ! statement may start: not within a continued one, nor in the
            ! arguments of a macro call. Those of a loop body wait for #endfor.
            if (global%include_lines .and. scan(head(rst), 'iI') > 0 .and. &
                    .not. (stch .or. st%reprocess .or. is_in_forloop(st%loop))) then
                trimmed_line = rst
                call remove_marks(trimmed_line)
                st%stitch = .false.
                call handle_include_line(ctx, trimmed_line, ounit, preprocess_unit, macros, done, st)
                if (done) then
                    rst = ''
                    stch = st%stitch
                    st%included = .true.
                end if
            end if
        end if
    end subroutine

    !> Check the constraints on the text of a `#pragma` (J3 pr02, pr10).
    !!
    !! It cannot be empty, nor start with `STDF`, as written or once its
    !! macros are expanded.
    !!
    !! @param[in]    ctx    Context of the directive
    !! @param[inout] macros Macro table
    !! @param[inout] st     State of the run
    !!
    !! @ingroup group_parser
    subroutine check_pragma(ctx, macros, st)
        type(context), intent(in)               :: ctx
        type(macro), allocatable, intent(inout) :: macros(:)
        type(run_state), intent(inout)          :: st
        !private
        character(:), allocatable :: text, expanded
        integer :: pos, level, k
        logical :: stitch, reserved

        level = merge(LEVEL_ERROR, LEVEL_WARNING, global%strict_rules)
        pos = index(lowercase(ctx%content), 'pragma') + len('pragma')
        k = verify(ctx%content(pos:), ' ' // achar(9))
        if (k == 0) then
            call report_line(level, 'Empty #pragma directive', 'Missing text after #pragma', 1, len(ctx%content), &
                    ctx%content, ctx%line, ctx%path, st)
            return
        end if
        pos = pos + k - 1
        text = ctx%content(pos:)
        reserved = first_name_is(text, 'STDF')
        if (.not. reserved .and. global%expand_macros) then
            ! An open call is not an error: the text itself is not expanded
            call expand_macros_to(expanded, text // ' &', macros, stitch, .true., .false., ctx)
            reserved = first_name_is(expanded, 'STDF')
        end if
        if (reserved) then
            call report_line(level, 'Reserved #pragma directive', 'The text of a #pragma cannot start with STDF', &
                    pos, len(text), ctx%content, ctx%line, ctx%path, st)
        end if
    contains
        !> Whether the first word of a text is `name`.
        pure logical function first_name_is(str, name) result(res)
            character(*), intent(in) :: str
            character(*), intent(in) :: name
            !private
            integer :: i, j

            res = .false.
            i = verify(str, ' ' // achar(9))
            if (i == 0) return
            j = verify(str(i:) // ' ', IDENT_CHARS) - 1
            res = j == len(name)
            if (res) res = str(i:i + j - 1) == name
        end function
    end subroutine

    !> Report an error or a warning on a line.
    !!
    !! Kept out of @ref process_line, which is recursive (see
    !! @ref check_end_of_file).
    !!
    !! @param[in]    level   `LEVEL_ERROR` or `LEVEL_WARNING`
    !! @param[in]    message Message
    !! @param[in]    label   Text of the label
    !! @param[in]    first   Position of the first character to underline
    !! @param[in]    length  Number of characters to underline
    !! @param[in]    line    Line
    !! @param[in]    linenum Line number
    !! @param[in]    path    Source file
    !! @param[inout] st      State of the run
    !!
    !! @ingroup group_parser
    subroutine report_line(level, message, label, first, length, line, linenum, path, st)
        integer, intent(in)             :: level
        character(*), intent(in)        :: message
        character(*), intent(in)        :: label
        integer, intent(in)             :: first
        integer, intent(in)             :: length
        character(*), intent(in)        :: line
        integer, intent(in)             :: linenum
        character(*), intent(in)        :: path
        type(run_state), intent(inout)  :: st

        call report(diagnostic_report(level, &
                message=message, &
                label=label_type(label, first, length), &
                source=trim(path)), &
                line, linenum, counts=st%counts)
    end subroutine

    !> Process a line generated by a `#for` loop.
    !!
    !! Same as @ref process_line, which hands it to the loop handler. A
    !! separate procedure, because some compilers fail on a function that
    !! passes itself as an argument.
    !!
    !! @ingroup group_parser
    recursive subroutine reprocess_line(rst, current_line, ounit, filepath, linenum, macros, stch, st)
        character(:), allocatable, intent(out)  :: rst
        character(*), intent(in)                :: current_line
        integer, intent(in)                     :: ounit
        character(*), intent(inout)             :: filepath
        integer, intent(inout)                  :: linenum
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: stch
        type(run_state), intent(inout), target  :: st

        call process_line(rst, current_line, ounit, filepath, linenum, macros, stch, st)
        call remove_marks(rst)
    end subroutine

    !> Name of a source file as shown by `__FILE__` and in diagnostics: the
    !! path relative to the current directory when the file is below it, and
    !! the path as given otherwise (without a leading `./`).
    !!
    !! @param[out] res     Display name
    !! @param[in] filepath Path of the file
    !!
    !! @ingroup group_parser
    subroutine source_name(res, filepath)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: filepath
        !private
        character(:), allocatable :: dir, prefix, rest
        integer :: n, i

        call strip_dot(res, trim(filepath))
        call cwd_to(dir)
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
        if (prefix == dir) then
            call strip_dot(rest, res(n + 2:))
            call move_alloc(rest, res)
        end if
    contains
        !> The path without its leading './' segments.
        pure subroutine strip_dot(r, path)
            character(:), allocatable, intent(out)  :: r
            character(*), intent(in)                :: path

            r = path
            do while (len(r) > 2)
                if (r(1:2) /= './' .and. r(1:2) /= '.\') exit
                r = r(3:)
            end do
        end subroutine
    end subroutine

    !> Name of the directive of a line that starts with `#`.
    !!
    !! With `global%uppercase_directives`, the name of a directive written in
    !! upper or mixed case is returned in lower case.
    !!
    !! @param[out] name   Whole word after `#` (letters, digits and `_`), empty
    !!                    if something else follows
    !! @param[in]  line   Directive line, without its comments
    !! @param[out] folded Whether the name was put in lower case
    !!
    !! @ingroup group_parser
    subroutine directive_keyword(name, line, folded)
        character(:), allocatable, intent(out)  :: name
        character(*), intent(in)                :: line
        logical, intent(out)                    :: folded
        !private
        integer :: first, last

        name = ''; folded = .false.
        first = verify(line(2:), ' ' // achar(9))
        if (first == 0) return
        first = first + 1
        last = verify(line(first:), IDENT_CHARS)
        if (last == 0) then
            name = line(first:)
        else
            name = line(first:first + last - 2)
        end if
        if (.not. global%uppercase_directives .or. is_directive(name)) return
        folded = is_directive(lowercase(name))
        if (folded) name = lowercase(name)
    end subroutine

    !> Whether a name is the one of a directive that fpx handles.
    !!
    !! @param[in] name Directive name
    !!
    !! @ingroup group_parser
    logical function is_directive(name) result(res)
        character(*), intent(in) :: name

        select case (name)
        case ('define', 'undef', 'include', 'line', 'error', 'warning', 'pragma')
            res = .true.
        case ('for', 'endfor')
            res = global%support_forloop
        case default
            res = is_conditional(name)
        end select
    end function

    !> Whether a directive opens, changes or closes a conditional block.
    !!
    !! @param[in] name Directive name
    !!
    !! @ingroup group_parser
    pure logical function is_conditional(name) result(res)
        character(*), intent(in) :: name

        select case (name)
        case ('if', 'ifdef', 'ifndef', 'elif', 'elifdef', 'elifndef', 'else', 'endif')
            res = .true.
        case default
            res = .false.
        end select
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
    !! preprocessor, which would take them for a comment.
    !!
    !! In a Fortran line, the text after `!` is a Fortran comment, where
    !! nothing starts a C comment (`! see src/` followed by a `*`). In a
    !! directive line `!` is the C operator.
    !!
    !! @param[in]    line   Input line
    !! @param[inout] in_cmt `.true.` when the line starts inside a comment;
    !!                      on return, `.true.` if a comment is still open
    !! @param[out]   res    The line without its comments
    !! @param[out]   opened Position of the comment that is still open, or
    !!                      zero (1 if it was already open)
    !!
    !! @ingroup group_parser
    subroutine strip_block_comments(res, line, in_cmt, opened)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: line
        logical, intent(inout)                  :: in_cmt
        integer, intent(out)                    :: opened
        !private
        character(*), parameter :: COPEN = '/' // '*', CCLOSE = '*' // '/'
        integer :: i, n
        character :: quote
        logical :: directive

        opened = 0
        if (.not. in_cmt .and. index(line, COPEN) == 0) then
            res = line
            return
        end if

        n = len(line)
        res = ''; quote = ' '
        directive = head(line) == '#'
        if (in_cmt) opened = 1
        i = 1
        do while (i <= n)
            if (in_cmt) then
                if (line(i:min(i + 1, n)) == CCLOSE) then
                    in_cmt = .false.
                    opened = 0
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
                opened = i
                i = i + 2
                cycle
            else if (line(i:i) == '"' .or. line(i:i) == "'") then
                quote = line(i:i)
            else if (line(i:i) == '!' .and. .not. directive) then
                res = res // line(i:)
                exit
            end if
            res = res // line(i:i)
            i = i + 1
        end do
        res = trim(res)
    end subroutine
end module
