!> @brief Main entry point and command-line driver for the fpx Fortran preprocessor
!! This is the standalone executable program that parses command-line arguments
!! and launches the fpx preprocessing engine. It supports a rich set of options
!! compatible with traditional C/Fortran preprocessors while adding modern features.
!!
!! Supported command-line options:
!! - `-Dname` or `-Dname=value` -> define macro (object-like)
!! - `-Uname`                   -> undefine macro (add to global%undef)
!! - `-Ipath`                   -> add directory to include search path
!! - `-o outfile`               -> specify output file
!! - `-v`                       -> print version and exit
!! - `-h`, `-?`                 -> display help message and exit
!!
!! Input can be a file or stdin; output can be a file or stdout.
!! The program integrates fully with the fpx library: all global settings
!! (`global%macros`, `global%includedir`, etc.) are populated here.
!!
!! <h2  class="groupheader">Examples</h2>
!!
!! 1. Basic preprocessing:
!!    $ fpx input.F90 -o output.f90
!!
!! 2. Define macros and add include path:
!!    $ fpx -DDEBUG=1 -DMPI -I./include src/main.F90
!!
!! 3. Predefine version and process from stdin:
!!    $ cat source.F90 | fpx -D_VERSION='"1.5.0"' -o preprocessed.f90
!!
!! 4. Interactive mode (stdin -> stdout):
!!    $ fpx
!!    [in]  #define PI 3.14
!!    [out]
!!    [in]  real :: r = PI
!!    [out] real :: r = 3.14
!!
!! 5. Show version or help:
!!    $ fpx -v
!!    $ fpx -h
#include <app.inc>
console(main)
    main(args)
        use, intrinsic :: iso_fortran_env, only: stdout => output_unit, stderr => error_unit, stdin => input_unit
        use fpx_macro
        use fpx_logging, only: nocolor, verbose, diagnostic_counts
        use fpx_parser
        use fpx_string
        use fpx_os

        integer :: i, j, nargs
        character(:), allocatable :: infile, outfile
        character(:), allocatable :: opt, val, name, errmsg
        character(32) :: version
        type(diagnostic_counts) :: counts
        ! The version comes as integers from the build (fpm.toml): a quoted
        ! string macro loses its quotes in the shell on Linux and macOS.
#if defined(_VERSION_MAJOR) && defined(_VERSION_MINOR) && defined(_VERSION_PATCH)
        integer, parameter :: version_numbers(3) = [_VERSION_MAJOR, _VERSION_MINOR, _VERSION_PATCH]
#else
        integer, parameter :: version_numbers(3) = [0, 0, 0]
#endif

        write(version, '(I0,".",I0,".",I0)') version_numbers
        global%is_standalone = .true.
        
        call add(global%macros, macro('__STDF__','1'))
        call add(global%macros, macro('__FPX__','1'))
        associate(os => get_os_type())
            if (os == OS_WINDOWS .or. os == OS_WINDOWSx86) then
                call add(global%macros, macro('_WIN32'))
                if (os /= OS_WINDOWSx86) call add(global%macros, macro('_WIN64'))
            end if
        end associate
        
        nargs = size(args)
        i = 1

        if (.not. allocated(global%undef)) allocate(global%undef(0))
        if (.not. allocated(global%includedir)) allocate(global%includedir(0))

        do while (i <= nargs)
            if (len(args(i)%chars) < 1) then
                i = i + 1
                cycle
            end if
            ! -D, -U and -I take a value, either attached (-DFOO=1, -Idir) or
            ! as the next argument (-D FOO=1, -I dir), as in cpp. They are
            ! applied in command-line order, so the last -D/-U of a name wins.
            if (len(args(i)%chars) >= 2) then
                if (args(i)%chars(1:1) == '-' .and. verify(args(i)%chars(2:2), 'DUI') == 0) then
                    opt = args(i)%chars(2:2)
                    if (len(args(i)%chars) > 2) then
                        val = args(i)%chars(3:)
                    else if (i < nargs) then
                        i = i + 1
                        val = args(i)%chars
                    else
                        write(stderr, '(A)') 'fpx: error: missing value after -'//opt
                        stop 1, quiet = .true.
                    end if

                    select case (opt)
                    case ('D')
                        j = index(val, '=')
                        if (j > 0) then
                            name = val(:j - 1)
                            val = val(j + 1:)
                        else
                            name = val
                            val = '1'  ! as cpp: -DFOO means -DFOO=1
                        end if
                        call check_macro_name(name, errmsg)
                        if (len(errmsg) > 0) then
                            write(stderr, '(A)') 'fpx: error: '//errmsg//' after -D'
                            stop 1, quiet = .true.
                        end if
                        call add(global%macros, macro(name, val))
                        global%undef = except(global%undef, name)
                    case ('U')
                        call check_macro_name(val, errmsg)
                        if (len(errmsg) > 0) then
                            write(stderr, '(A)') 'fpx: error: '//errmsg//' after -U'
                            stop 1, quiet = .true.
                        end if
                        if (is_defined(val, global%macros, j)) call remove(global%macros, j)
                        global%undef = [except(global%undef, val), string(val)]
                    case ('I')
                        if (len(val) == 0) then
                            write(stderr, '(A)') 'fpx: error: empty directory after -I'
                            stop 1, quiet = .true.
                        end if
                        global%includedir = [global%includedir, string(val)]
                    end select
                    i = i + 1
                    cycle
                end if
            end if
            if (args(i)%chars(1:1) == '-') then
                select case(args(i)%chars(2:))
                case ('v', '-version')
                    write(*, '(*(A,/))') 'Version:          '//trim(version), &
                                         'Description:      Fortran preprocessor in modern Fortran', &
                                         'Copyright (C):    2025 davidpfister', &
                                         'License:          MIT', &
                                         '', &
                                         'This is free software; see the source for copying conditions.  There is NO', &
                                         'warranty; not even for MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.'
                    stop 0, quiet = .true.
                case ('h', '?', '-help')
                    write(*, '(*(A,/))') '                              fpx preprocessor help', &
                                         '                             =======================', &
                                         'fpx is a extended preprocessor for modern Fortran in Fortran.', &
                                         '', &
                                         '                             Preprocessor Option List', &
                                         '                             -----------------------', &
                                         '-D<macro>             Define a <macro> as 1 (as cpp; use -D<macro>= for an empty value).', &
                                         '-D<macro>=<val>       Define a <macro> with <val> as its value.', &
                                         '-U<macro>             Undefine <macro>.', &
                                         '-I<dir>               Add <dir> to the end of the global include paths.', &
                                         '                      -D, -U and -I also accept their value as the next argument', &
                                         '                      (-D FOO=1, -I dir) and are applied from left to right.', &
                                         '-h, -?, --help        Display help messages.', &
                                         '-o, --output          Output file path with name and extension.', &
                                         '-v, --version         Display the version of the program.', &
                                         '-q, --quiet           Do not print error and warning messages.', &
                                         '--no-color            Disable ANSI coloring.', &
                                         '--implicit-conti      Activate implicit continuation line in macro expansion.', &
                                         '--no-explicit-conti   Deactivate explicit continuation line in macro expansion using & symbol.', &
                                         '--exclude-comments    Exclude comments from macro expansion.', &
                                         '--extra-macros        Support extra macros (__FILENAME__, __TIMESTAMP__ and __FUNC__);', &
                                         '                      on by default, turned off by --std.', &
                                         '--no-macros           Deactivate macros expansion.', &
                                         '--no-$                Deactivate ${} substitution in macro expansion.', &
                                         '--no-include-lines    Leave the Fortran INCLUDE lines to the compiler.', &
                                         '--std                 Enforce standard compliance.'
                    stop 0, quiet = .true.
                case ('o', '-output')
                    if (i == nargs) then
                        write(stderr, '(A)') 'fpx: error: missing file name after '//args(i)%chars
                        stop 1, quiet = .true.
                    end if
                    if (allocated(outfile)) then
                        write(stderr, '(A)') 'fpx: error: output file specified more than once'
                        stop 1, quiet = .true.
                    end if
                    i = i + 1
                    outfile = args(i)%chars
                case ('-no-color')
                    nocolor = .true.
                case ('q', '-quiet')
                    verbose = .false.
                case ('-implicit-conti')
                    global%implicit_continuation = .true.
                case ('-exclude-comments')
                    global%exclude_comments = .true.
                case ('-no-macros')
                    global%expand_macros = .false.
                case ('-no-include-lines')
                    global%include_lines = .false.
                case ('-no-$')
                    global%support_dollar_insert = .false.
                case ('-no-explicit-conti', '-no-exlicit-conti')  ! the misspelling of earlier versions is kept
                    global%disable_continuation = .true.
                case ('-extra-macros')
                    global%extra_macros = .true.
                case ('-std')
                    global%support_forloop = .false.
                    global%uppercase_directives = .false.
                    global%block_comments = .false.
                    global%strict_rules = .true.
                    global%include_lines = .true.
                    global%require_include_lines = .true.
                    global%extra_macros = .false.
                    global%support_dollar_insert = .false.
                    global%implicit_continuation = .false.
                    global%disable_continuation = .false.
                case default
                    write(stderr, '(A)') 'fpx: error: unknown option '//args(i)%chars
                    stop 1, quiet = .true.
                end select
            else
                if (.not. allocated(infile)) then
                    infile = args(i)%chars
                else if (.not. allocated(outfile)) then
                    outfile = args(i)%chars
                else
                    write(stderr, '(A)') 'fpx: error: unexpected argument '//args(i)%chars
                    stop 1, quiet = .true.
                end if
            end if
            i = i + 1
        end do

        if (allocated(infile) .and. allocated(outfile)) then
            if (same_file(infile, outfile)) then
                write(stderr, '(A)') 'fpx: error: output file is the same as the input file: '//outfile
                stop 1, quiet = .true.
            end if
        end if

        if (allocated(infile)) then
            if (allocated(outfile)) then
                call preprocess(trim(infile), trim(outfile), counts)
            else
                call preprocess(trim(infile), stdout, counts)
            end if
        else
            if (allocated(outfile)) then
                call preprocess(stdin, trim(outfile), counts)
            else
                global%interactive = .true.

                write(*, '(A)')
                write(*, '(A)') '   Welcome to fpx, the extended Fortran preprocessor. '
                write(*, '(A)') '   The program can be exited at any time by hitting'
                write(*, '(A)') '   "Enter" at the prompt without entering any data, '
                write(*, '(A)') '   or with the "quit" command.'
                write(*, '(A)')
                call preprocess(stdin, stdout)
            end if
        end if

        ! Report failure to the caller (build systems, scripts) when any error
        ! diagnostic was emitted, even if the output was written.
        if (.not. global%interactive .and. counts%errors > 0) stop 1, quiet = .true.

    endmain

    !> Check whether two paths refer to the same file.
    !!
    !! Both paths are made absolute against the current working directory and
    !! leading `./` segments are dropped. On Windows the comparison ignores case
    !! and treats `/` and `\` as the same separator. Links and `..` segments are
    !! not resolved, so this is a safety net against the common mistakes, not a
    !! full canonicalization.
    logical function same_file(path1, path2) result(res)
        use fpx_os
        character(*), intent(in) :: path1
        character(*), intent(in) :: path2
        !private
        logical :: windows

        associate(os => get_os_type())
            windows = os == OS_WINDOWS .or. os == OS_WINDOWSx86
        end associate
        res = normalize_path(path1, windows) == normalize_path(path2, windows)
    end function

    !> Copy of `list` except the entries equal to `name`.
    function except(list, name) result(res)
        use fpx_string, only: string
        type(string), intent(in)  :: list(:)
        character(*), intent(in)  :: name
        type(string), allocatable :: res(:)
        !private
        integer :: k

        allocate(res(0))
        do k = 1, size(list)
            if (list(k)%chars /= name) res = [res, list(k)]
        end do
    end function

    !> Absolute, comparable form of a path (helper for @ref same_file).
    function normalize_path(path, windows) result(res)
        use fpx_path, only: is_rooted, join, cwd
        use fpx_string, only: lowercase
        character(*), intent(in)  :: path
        logical, intent(in)       :: windows
        character(:), allocatable :: res
        !private
        integer :: i

        res = trim(adjustl(path))
        do while (len(res) > 2)
            if (res(1:2) /= './' .and. res(1:2) /= '.\') exit
            res = res(3:)
        end do
        if (.not. is_rooted(res)) res = join(cwd(), res)
        if (windows) then
            res = lowercase(res)
            do i = 1, len(res)
                if (res(i:i) == '/') res(i:i) = '\'
            end do
        end if
    end function
end

