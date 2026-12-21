!> @file
!! @defgroup group_include Include
!! Include file handling and resolution for the fpx Fortran preprocessor
!!
!! This module implements robust and standard-compliant processing of `#include` directives
!! with full support for:
!! - Both forms: `#include "file.h"` (local/user) and `#include <file.h>` (system)
!! - Proper search order: quotes search source dir first, angle brackets skip source dir
!! - Relative paths resolved against the directory of the parent source file
!! - Search in user-defined include directories (`global%includedir`)
!! - Search in system INCLUDE environment variable directories
!! - Fallback to current working directory
!! - Proper error reporting with file name and line number context
!! - Macro form: `#include NAME`, where `NAME` expands to one of these forms
!! - Fortran `INCLUDE` lines (`global%include_lines`), as written or given by a macro
!! - Nesting limit (`MAX_INCLUDE_DEPTH`): a file may include itself behind a guard
!! - Seamless integration via the abstract `preprocess` procedure pointer
!!
!! The routine correctly strips quotes or angle brackets, performs path resolution,
!! checks file existence, opens the file, and recursively invokes the main preprocessing
!! engine on the included content using the same macro environment.
!!
!! @note
!! For `#include "file"`:
!! 1. Directory of the parent source file
!! 2. Directories specified by the -I option (`global%includedir`)
!! 3. Directories in INCLUDE environment variable
!! 4. Current working directory
!!
!! @note
!! For `#include <file>`:
!! 1. Directories specified by the -I option (`global%includedir`)
!! 2. Directories in INCLUDE environment variable
!! 3. Current working directory
!!
!! @note
!! Nested includes are supported. Relative paths inside included
!! files are resolved relative to the directory containing the
!! including file.
!!
!! @section include_examples Examples
!!
!! 1. Include a local header from the same directory using quotes:
!! @code{.f90}
!!    #include "config.h"
!!    !> fpx will look for ./config.h relative to the current source file first
!! @endcode
!!
!! 2. Include a system header using angle brackets:
!! @code{.f90}
!!    #include <stdlib.h>
!!    !> fpx will skip the source directory and search -I paths, then INCLUDE
!! @endcode
!!
!! 3. Using from the driver program (adding include paths):
!! @code{.f90}
!!    global%includedir = ['/usr/include', './include', './headers']
!!    call preprocess('main.F90', 'main.f90')
!!    !> All #include <...> will search these directories in order
!! @endcode
!!
!! 4. Verbose error reporting when a file is not found:
!! @code{.txt}
!!    $ fpx -v src/utils.F90
!!    Error: Cannot find include file 'missing.h' at src/utils.F90:27
!! @endcode
module fpx_include
    use iso_fortran_env, only : iostat_end
    use fpx_constants
    use fpx_logging
    use fpx_path
    use fpx_string
    use fpx_macro
    use fpx_global
    use fpx_context
    use fpx_state, only: run_state, read_unit

    implicit none; private

    public :: handle_include, &
            handle_include_line

    ! Include directive types
    integer, parameter, private :: INCLUDE_TYPE_NONE = 0  ! Neither form
    integer, parameter, private :: INCLUDE_TYPE_SYSTEM = 1  ! < >
    integer, parameter, private :: INCLUDE_TYPE_LOCAL = 2  ! " "
#ifdef _WIN32
    integer, parameter, private :: MAX_PATH_LEN = 256
#else
    integer, parameter, private :: MAX_PATH_LEN = 4096
#endif

contains

    !> Process a #include directive encountered during preprocessing
    !! Resolves the include file name (quoted or angle-bracketed), searches for the file
    !! using standard C preprocessor rules:
    !! - Quoted includes search: parent directory, -I paths, INCLUDE, cwd
    !! - Angle bracket includes search: -I paths, INCLUDE, cwd (skips parent directory)
    !! Any other text is macro-expanded first, and must then have one of these forms.
    !! Opens the file and recursively preprocesses its contents into the output unit.
    !!
    !! @param[in] ctx          Context line containing the #include directive
    !! @param[in] ounit        Output unit where preprocessed content is written
    !! @param[in] preprocess   Procedure pointer to the main line-by-line preprocessor
    !! @param[inout] macros    Current macro table (shared across recursion levels)
    !! @param[in] token        Usually 'include' - the directive keyword
    !! @param[inout] st        State of the run (include chain)
    !!
    !! @ingroup group_include
    recursive subroutine handle_include(ctx, ounit, preprocess, macros, token, st)
        type(context), intent(in)               :: ctx
        integer, intent(in)                     :: ounit
        procedure(read_unit)                    :: preprocess
        type(macro), allocatable, intent(inout) :: macros(:)
        character(*), intent(in)                :: token
        type(run_state), intent(inout), target  :: st
        !private
        character(:), allocatable :: file, text, expanded
        integer :: pos, include_type
        logical :: closed, found, stitch

        pos = index(lowercase(ctx%content), token) + len(token)
        text = trim(adjustl(ctx%content(pos:)))

        call parse_file_name(file, include_type, closed, text)
        if (include_type == INCLUDE_TYPE_NONE .and. len(text) > 0 .and. global%expand_macros) then
            call expand_macros_to(expanded, text, macros, stitch, .false., global%support_dollar_insert, ctx, final=.true.)
            call parse_file_name(file, include_type, closed, trim(adjustl(expanded)))
        end if

        if (include_type == INCLUDE_TYPE_NONE) then
            call include_error(ctx, 'Malformed #include directive', &
                    'Filepath should either be delimited by "<...>" or "..."', text, max(len(text), 1))
            return
        end if
        if (.not. closed) then
            if (include_type == INCLUDE_TYPE_LOCAL) then
                call include_error(ctx, 'Malformed #include directive', 'Missing closing quotation mark', text, 1)
            else
                call include_error(ctx, 'Malformed #include directive', 'Missing closing angle bracket', text, 1)
            end if
            return
        end if
        call include_text(ctx, ounit, preprocess, macros, file, include_type, .true., found, st)
    end subroutine

    !> Process a Fortran `INCLUDE` line.
    !!
    !! The line is replaced by the preprocessed text of the file, as with
    !! `#include "file"`: same search path and same nesting limit.
    !!
    !! If the file is not found, an error is reported with
    !! `global%require_include_lines`; otherwise the line is left to the
    !! compiler, which may look for the file elsewhere.
    !!
    !! @param[in] ctx          Context of the source line
    !! @param[in] line         Line after macro expansion
    !! @param[in] ounit        Output unit where preprocessed content is written
    !! @param[in] preprocess   Main line-by-line preprocessor
    !! @param[inout] macros    Current macro table
    !! @param[out] done        `.false.` if the line is not an `INCLUDE` line, or
    !!                         is left to the compiler
    !! @param[inout] st        State of the run
    !!
    !! @ingroup group_include
    recursive subroutine handle_include_line(ctx, line, ounit, preprocess, macros, done, st)
        type(context), intent(in)               :: ctx
        character(*), intent(in)                :: line
        integer, intent(in)                     :: ounit
        procedure(read_unit)                    :: preprocess
        type(macro), allocatable, intent(inout) :: macros(:)
        logical, intent(out)                    :: done
        type(run_state), intent(inout), target  :: st
        !private
        character(:), allocatable :: file
        logical :: found

        done = .false.
        call include_line_file(file, line)
        if (len_trim(file) == 0) return
        call include_text(ctx, ounit, preprocess, macros, file, INCLUDE_TYPE_LOCAL, global%require_include_lines, found, st)
        done = found .or. global%require_include_lines
    end subroutine

    !> File named by a Fortran `INCLUDE` line, or an empty string.
    !!
    !! The line holds the word `include`, in any case, and a character
    !! literal. Only a comment may follow (25-007, 6.4).
    !!
    !! @param[out] file File name
    !! @param[in]  line Source line
    !!
    !! @private
    subroutine include_line_file(file, line)
        character(:), allocatable, intent(out)  :: file
        character(*), intent(in)                :: line
        !private
        character(*), parameter :: BLANKS = ' ' // achar(9), KEYWORD = 'include'
        character(:), allocatable :: name
        character :: quote
        integer :: i

        file = ''
        i = verify(line, BLANKS)
        if (i == 0 .or. i + len(KEYWORD) > len(line)) return
        if (lowercase(line(i:i + len(KEYWORD) - 1)) /= KEYWORD) return
        i = i + len(KEYWORD)
        if (verify(line(i:), BLANKS) == 0) return
        i = i + verify(line(i:), BLANKS) - 1
        quote = line(i:i)
        if (quote /= '"' .and. quote /= "'") return

        name = ''
        do
            i = i + 1
            if (i > len(line)) return           ! not closed
            if (line(i:i) == quote) then
                if (i == len(line)) exit
                if (line(i + 1:i + 1) /= quote) exit
                i = i + 1                       ! doubled quote
            end if
            name = name // line(i:i)
        end do
        i = i + 1
        if (i <= len(line)) then
            if (verify(line(i:), BLANKS) > 0) then
                i = i + verify(line(i:), BLANKS) - 1
                if (line(i:i) /= '!') return
            end if
        end if
        file = name
    end subroutine

    !> Read the `"file"` or `<file>` of an `#include` directive.
    !!
    !! @param[out] file         File name, without its delimiters
    !! @param[out] include_type Form of the directive (`INCLUDE_TYPE_*`)
    !! @param[out] closed       Whether the closing delimiter is there
    !! @param[in]  text         Text after `#include`, without leading blanks
    !!
    !! @private
    subroutine parse_file_name(file, include_type, closed, text)
        character(:), allocatable, intent(out)  :: file
        integer, intent(out)                    :: include_type
        logical, intent(out)                    :: closed
        character(*), intent(in)                :: text
        !private
        integer :: closing

        file = ''
        closed = .false.
        include_type = INCLUDE_TYPE_NONE
        closing = 0
        select case (head(text))
        case ('"')
            include_type = INCLUDE_TYPE_LOCAL
            closing = index(text(2:), '"')
        case ('<')
            include_type = INCLUDE_TYPE_SYSTEM
            closing = index(text(2:), '>')
        end select
        closed = closing > 0
        if (closed) file = text(2:closing)
    end subroutine

    !> Report an error on the line of an inclusion.
    !!
    !! Kept out of the recursive procedures: the temporaries of a diagnostic
    !! would take room on the stack at each level of inclusion.
    !!
    !! @param[in] ctx     Context of the line
    !! @param[in] message Message
    !! @param[in] label   Text of the label
    !! @param[in] text    Part of the line to underline. The name of a file
    !!                    that comes from a macro is not in the line: the
    !!                    start of the line is shown.
    !! @param[in] length  Number of characters to underline
    !!
    !! @private
    subroutine include_error(ctx, message, label, text, length)
        type(context), intent(in)   :: ctx
        character(*), intent(in)    :: message
        character(*), intent(in)    :: label
        character(*), intent(in)    :: text
        integer, intent(in)         :: length

        call report(diagnostic_report(LEVEL_ERROR, &
                message=message, &
                label=label_type(label, max(index(ctx%content, text), 1), length), &
                source=trim(ctx%path)), &
                ctx%content, ctx%line, counts=ctx%counts)
    end subroutine

    !> Find a file, and write its preprocessed text to the output unit.
    !!
    !! @param[in] ctx          Context of the line that includes the file
    !! @param[in] ounit        Output unit
    !! @param[in] preprocess   Main line-by-line preprocessor
    !! @param[inout] macros    Current macro table
    !! @param[in] file         File name
    !! @param[in] include_type Form of the directive (`INCLUDE_TYPE_*`)
    !! @param[in] required     Report a file that is not found
    !! @param[out] found       Whether the file was found
    !! @param[inout] st        State of the run
    !!
    !! @private
    recursive subroutine include_text(ctx, ounit, preprocess, macros, file, include_type, required, found, st)
        type(context), intent(in)               :: ctx
        integer, intent(in)                     :: ounit
        procedure(read_unit)                    :: preprocess
        type(macro), allocatable, intent(inout) :: macros(:)
        character(*), intent(in)                :: file
        integer, intent(in)                     :: include_type
        logical, intent(in)                     :: required
        logical, intent(out)                    :: found
        type(run_state), intent(inout), target  :: st
        !private
        character(:), allocatable :: include_file
        character(:), allocatable :: dir, ifile, base
        integer :: i, iunit, ierr
        logical :: exists

        include_file = file
        found = .false.
        ! Extract the directory of the parent file
        call split_path(ctx%path, dir, base)

        ! Handle absolute/rooted paths (same for both types)
        ifile = include_file
        if (is_rooted(ifile)) then
            inquire(file=ifile, exist=exists)
        else
            ! Relative path - search according to include type
            exists = .false.
            ! For quoted includes (#include "file"), search parent directory first
            if (include_type == INCLUDE_TYPE_LOCAL) then
                call join_to(ifile, dir, include_file)
                inquire(file=ifile, exist=exists)
                if (exists) then
                    include_file = ifile
                end if
            end if

            ! If not found yet, search user-specified include directories (-I paths)
            if (.not. exists .and. allocated(global%includedir)) then
                do i = 1, size(global%includedir)
                    call join_to(ifile, global%includedir(i)%chars, include_file)
                    inquire(file=ifile, exist=exists)
                    if (exists) then
                        include_file = ifile
                        exit
                    end if
                end do
            end if

            ! If still not found, try the INCLUDE environmental variable
            if (.not. exists) then
                block
                    character(:), allocatable :: ipaths(:)

                    ipaths = get_system_paths()
                    do i = 1, size(ipaths)
                        call join_to(ifile, ipaths(i), include_file)
                        inquire(file=ifile, exist=exists)
                        if (exists) then
                            include_file = ifile
                            exit
                        end if
                    end do
                end block
            end if

            ! If still not found, try current working directory as last resort
            if (.not. exists) then
                call cwd_to(base)
                call join_to(ifile, base, include_file)
                inquire(file=ifile, exist=exists)
                if (exists) then
                    include_file = ifile
                end if
            end if
        end if

        if (.not. exists) then
            if (required) then
                call include_error(ctx, 'File not found', 'Cannot find include file ' // trim(include_file), &
                        include_file, len(include_file))
            end if
            return
        end if
        found = .true.

        ! A file may include itself (behind an include guard, for instance).
        ! Once the limit is met, nothing is included until the main file is
        ! back: a file that includes itself twice would take forever.
        if (st%include_overflow) return
        if (st%include_depth >= MAX_INCLUDE_DEPTH) then
            st%include_overflow = .true.
            call include_error(ctx, 'Too many nested include files', 'The file may include itself without end', &
                    file, len(file))
            return
        end if

        ! Open and preprocess the include file
        open(newunit=iunit, file=include_file, status='old', action='read', iostat=ierr)
        if (ierr /= 0) then
            call include_error(ctx, 'File not found', 'Cannot open include file ' // trim(include_file), &
                    file, len(file))
            return
        end if

        st%include_depth = st%include_depth + 1
        call preprocess(iunit, ounit, macros, .true., st)
        close(iunit)
        st%include_depth = st%include_depth - 1
        if (st%include_depth == 0) st%include_overflow = .false.
    end subroutine

    !> Get system include paths from INCLUDE environment variable
    !! Returns an array of directory paths found in INCLUDE
    !! @return Array of path strings, empty if INCLUDE not set
    !!
    !! @ingroup group_include
    function get_system_paths() result(paths)
        ! Not deferred-length: gfortran keeps the length of a deferred-length
        ! function result in a static variable of the caller, which threads
        ! would share (GCC PR 113797).
        character(MAX_PATH_LEN), allocatable :: paths(:)
        !private
        character(:), allocatable :: path_env, tmp(:)
        integer :: lpath, i, n_paths, start_pos, end_pos, count
        character(len=1) :: path_sep
        logical :: at_split

#ifdef _WIN32
        path_sep = ';'  ! Windows path separator
#else
        path_sep = ':'  ! Unix/Linux/Mac path separator
#endif

        ! Get INCLUDE environment variable length
        call get_environment_variable('INCLUDE', length=lpath)
        if (lpath <= 0) then
            allocate(paths(0)); return
        end if

        ! Allocate and retrieve INCLUDE value
        allocate(character(len=lpath) :: path_env)
        call get_environment_variable('INCLUDE', value=path_env)

        ! Count number of paths (number of separators + 1)
        n_paths = 1
        do i = 1, len(path_env)
            if (path_env(i:i) == path_sep) n_paths = n_paths + 1
        end do

        ! Allocate temporary array with maximum size
        allocate(character(len=MAX_PATH_LEN) :: tmp(n_paths))

        ! Split INCLUDE into individual directories
        count = 0
        start_pos = 1
        do i = 1, len(path_env) + 1
            ! Fortran does not short-circuit .or., so path_env(i:i) must not
            ! appear in the same expression as the end-of-string test.
            at_split = i > len(path_env)
            if (.not. at_split) at_split = path_env(i:i) == path_sep
            if (at_split) then
                end_pos = i - 1

                if (end_pos >= start_pos) then
                    count = count + 1
                    tmp(count) = trim(adjustl(path_env(start_pos:end_pos)))
                end if
                start_pos = i + 1
            end if
        end do

        ! Allocate result array with actual count
        if (count > 0) then
            allocate(paths(count))
            paths(:) = tmp(1:count)
        else
            allocate(paths(0))
        end if
    end function

end module
