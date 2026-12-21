#include <assertion.inc>
TESTPROGRAM(test_logging)

    ! Regression test for B04: diagnostics are shown by default, go to
    ! standard error, honour quiet mode and are counted.
    TEST('test_diagnostic_output')
        use fpx_logging
        use fpx_parser, only: preprocess
        use, intrinsic :: iso_fortran_env, only: error_unit

        type(diagnostic_counts) :: counts
        character(256) :: line
        integer :: u, ios

        EXPECT_TRUE(verbose)
        EXPECT_EQ(diagnostic_unit, error_unit)

        ! Reported diagnostics are counted in the counts given, if any
        verbose = .false.
        call report(diagnostic_report(LEVEL_ERROR, message='an error'), '', counts=counts)
        call report(diagnostic_report(LEVEL_WARNING, message='a warning'), '', counts=counts)
        call report(diagnostic_report(LEVEL_NOTE, message='a note'), '', counts=counts)
        call report(diagnostic_report(LEVEL_ERROR, message='not counted'), '')
        verbose = .true.
        EXPECT_EQ(counts%errors, 1)
        EXPECT_EQ(counts%warnings, 1)

        open(newunit=u, status='scratch', action='readwrite')
        diagnostic_unit = u
        call printf('shown')
        verbose = .false.
        call printf('hidden')
        verbose = .true.
        diagnostic_unit = error_unit
        rewind(u)
        read(u, '(A)', iostat=ios) line
        EXPECT_EQ(ios, 0)
        EXPECT_STREQ(trim(line), 'shown')
        read(u, '(A)', iostat=ios) line
        EXPECT_NE(ios, 0)
        close(u)

        ! #warning is reported as a counted diagnostic, not written as output
        open(newunit=u, file='warning_directive.F90', status='replace', action='write')
        write(u, '(A)') '#warning not part of the output'
        write(u, '(A)') 'integer :: kept'
        close(u)
        open(newunit=u, status='scratch', action='readwrite')
        diagnostic_unit = u
        nocolor = .true.
        call preprocess('warning_directive.F90', 'warning_directive.out', counts)
        diagnostic_unit = error_unit
        EXPECT_EQ(counts%warnings, 1)
        EXPECT_EQ(counts%errors, 0)
        rewind(u)
        read(u, '(A)', iostat=ios) line
        EXPECT_EQ(ios, 0)
        EXPECT_STREQ(trim(line), 'warning: not part of the output')
        close(u)
        open(newunit=u, file='warning_directive.out', status='old', action='read')
        read(u, '(A)', iostat=ios) line
        EXPECT_STREQ(trim(line), 'integer :: kept')
        read(u, '(A)', iostat=ios) line
        EXPECT_NE(ios, 0)
        close(u, status='delete')
        open(newunit=u, file='warning_directive.F90', status='old')
        close(u, status='delete')
    END_TEST

    ! Regression test for B47: a function-like macro call whose ')' never
    ! comes is reported and left as it is, whether the line is not continued
    ! or the file ends; lines still being joined at end of file are kept.
    TEST('test_unclosed_macro_call')
        use fpx_logging
        use fpx_parser, only: preprocess

        integer, parameter :: ncases = 4
        ! Input lines and expected output lines, separated by '|'
        character(*), parameter :: inputs(ncases) = [character(48) :: &
                '#define E(x) x|y = E(1,|z = 2', &
                '#define E(x) x|a = 0|y = E(1, &', &
                'a = 0|x = 1 + &', &
                '#define E(x,y) x+y|y = E(1, &|2)|w = 3']
        character(*), parameter :: outputs(ncases) = [character(48) :: &
                'y = E(1,|z = 2', &
                'a = 0|y = E(1, &', &
                'a = 0|x = 1 + &', &
                'y = 1+2|w = 3']
        integer, parameter :: errors(ncases) = [1, 1, 0, 0]
        character(256) :: line
        character(:), allocatable :: rest
        integer :: k, u, ios, bar
        logical :: verbose_saved
        type(diagnostic_counts) :: counts

        verbose_saved = verbose
        do k = 1, ncases
            open(newunit=u, file='unclosed_call.F90', status='replace', action='write')
            rest = trim(inputs(k))
            do
                bar = index(rest, '|')
                if (bar == 0) exit
                write(u, '(A)') rest(:bar - 1)
                rest = rest(bar + 1:)
            end do
            write(u, '(A)') rest
            close(u)

            verbose = .false.
            call preprocess('unclosed_call.F90', 'unclosed_call.out', counts)
            verbose = verbose_saved
            EXPECT_EQ(counts%errors, errors(k))

            open(newunit=u, file='unclosed_call.out', status='old', action='read')
            rest = trim(outputs(k))
            do
                bar = index(rest, '|')
                line = ''
                read(u, '(A)', iostat=ios) line
                EXPECT_EQ(ios, 0)
                if (bar == 0) then
                    EXPECT_STREQ(trim(line), rest)
                    exit
                end if
                EXPECT_STREQ(trim(line), rest(:bar - 1))
                rest = rest(bar + 1:)
            end do
            read(u, '(A)', iostat=ios) line
            EXPECT_NE(ios, 0)
            close(u, status='delete')
        end do
        open(newunit=u, file='unclosed_call.F90', status='old')
        close(u, status='delete')
    END_TEST

    ! Regression test for B29, B33 and B44 (src/parser.f90): units passed by
    ! the caller stay open, a failure to open the output file is reported as
    ! such, and #for is not run when loops are disabled.
    TEST('test_parser_api')
        use fpx_logging
        use fpx_parser, only: preprocess, global
        use, intrinsic :: iso_fortran_env, only: error_unit

        character(256) :: line
        integer :: u, uin, ios
        logical :: opened, verbose_saved, forloop_saved
        type(diagnostic_counts) :: counts

        open(newunit=u, file='parser_api.F90', status='replace', action='write')
        write(u, '(A)') 'kept = 1'
        close(u)

        ! B29: preprocess(file, unit) leaves the caller's output unit open
        open(newunit=u, file='parser_api.out', status='replace', action='write')
        call preprocess('parser_api.F90', u)
        inquire(unit=u, opened=opened)
        EXPECT_TRUE(opened)
        write(u, '(A)', iostat=ios) 'written after'
        EXPECT_EQ(ios, 0)
        close(u, status='delete')

        ! B29: preprocess(unit, file) leaves the caller's input unit open
        open(newunit=uin, file='parser_api.F90', status='old', action='read')
        call preprocess(uin, 'parser_api.out')
        inquire(unit=uin, opened=opened)
        EXPECT_TRUE(opened)
        rewind(uin)
        read(uin, '(A)', iostat=ios) line
        EXPECT_EQ(ios, 0)
        EXPECT_STREQ(trim(line), 'kept = 1')
        close(uin)

        ! B44: the output file is named as such in the error
        open(newunit=u, status='scratch', action='readwrite')
        diagnostic_unit = u
        nocolor = .true.
        call preprocess('parser_api.F90', 'no_such_dir/parser_api.out', counts)
        diagnostic_unit = error_unit
        EXPECT_EQ(counts%errors, 1)
        rewind(u)
        read(u, '(A)', iostat=ios) line
        EXPECT_STREQ(trim(line), 'error: Error opening output file: no_such_dir/parser_api.out')
        close(u)

        ! B33: with loops disabled, #for is an unknown directive and the
        ! directives after it are still handled
        open(newunit=u, file='parser_api.F90', status='replace', action='write')
        write(u, '(A)') '#for i in [1,2]'
        write(u, '(A)') '#define Z 2'
        write(u, '(A)') 'z = Z'
        close(u)
        forloop_saved = global%support_forloop
        verbose_saved = verbose
        global%support_forloop = .false.
        verbose = .false.
        call preprocess('parser_api.F90', 'parser_api.out')
        global%support_forloop = forloop_saved
        verbose = verbose_saved
        open(newunit=u, file='parser_api.out', status='old', action='read')
        read(u, '(A)', iostat=ios) line
        EXPECT_STREQ(trim(line), 'z = 2')
        read(u, '(A)', iostat=ios) line
        EXPECT_NE(ios, 0)
        close(u, status='delete')
        open(newunit=u, file='parser_api.F90', status='old')
        close(u, status='delete')
    END_TEST

    ! Regression test for B30: #error is reported as a counted error and
    ! preprocessing goes on; the library never stops the program.
    TEST('test_error_directive')
        use fpx_logging
        use fpx_parser, only: preprocess
        use, intrinsic :: iso_fortran_env, only: error_unit

        character(256) :: line
        integer :: u, ios
        type(diagnostic_counts) :: counts

        open(newunit=u, file='error_directive.F90', status='replace', action='write')
        write(u, '(A)') '#error"no blank   before"   the ' // achar(9) // ' message, don''t   stop'
        write(u, '(A)') 'kept = 1'
        close(u)
        open(newunit=u, status='scratch', action='readwrite')
        diagnostic_unit = u
        nocolor = .true.
        call preprocess('error_directive.F90', 'error_directive.out', counts)
        diagnostic_unit = error_unit
        EXPECT_EQ(counts%errors, 1)
        rewind(u)
        read(u, '(A)', iostat=ios) line
        EXPECT_STREQ(trim(line), 'error: "no blank   before" the message, don''t stop')
        close(u)
        open(newunit=u, file='error_directive.out', status='old', action='read')
        read(u, '(A)', iostat=ios) line
        EXPECT_STREQ(trim(line), 'kept = 1')
        close(u, status='delete')
        open(newunit=u, file='error_directive.F90', status='old')
        close(u, status='delete')
    END_TEST

    ! Regression test for B35, B46 and B48: C formats for __DATE__, __TIME__
    ! and __TIMESTAMP__, no padding after the file name of a diagnostic, and
    ! no warning for #undef of a name that is not defined.
    TEST('test_low_priority')
        use fpx_logging
        use fpx_parser, only: preprocess
        use, intrinsic :: iso_fortran_env, only: error_unit

        character(*), parameter :: months = 'JanFebMarAprMayJunJulAugSepOctNovDec'
        character(*), parameter :: days = 'SunMonTueWedThuFriSat'
        character(256) :: d, t, ts
        character(:), allocatable :: msg
        integer :: u, ios, values(8), day
        type(diagnostic_counts) :: counts

        open(newunit=u, file='low_priority.F90', status='replace', action='write')
        write(u, '(A)') '#undef NEVER_DEFINED'
        write(u, '(A)') '__DATE__'
        write(u, '(A)') '__TIME__'
        write(u, '(A)') '__TIMESTAMP__'
        close(u)
        call preprocess('low_priority.F90', 'low_priority.out', counts)
        EXPECT_EQ(counts%warnings, 0)
        EXPECT_EQ(counts%errors, 0)
        open(newunit=u, file='low_priority.out', status='old', action='read')
        read(u, '(A)', iostat=ios) d
        read(u, '(A)', iostat=ios) t
        read(u, '(A)', iostat=ios) ts
        close(u, status='delete')
        open(newunit=u, file='low_priority.F90', status='old')
        close(u, status='delete')
        call date_and_time(values=values)

        ! "Mmm dd yyyy", the day padded with a blank
        EXPECT_EQ(len_trim(d), 13)
        EXPECT_TRUE(index(months, d(2:4)) > 0)
        read(d(6:7), '(I2)', iostat=ios) day
        EXPECT_EQ(ios, 0)
        EXPECT_TRUE(abs(day - values(3)) <= 1)
        EXPECT_TRUE(d(6:6) /= '0')
        ! "hh:mm:ss"
        EXPECT_EQ(len_trim(t), 10)
        EXPECT_STREQ(t(4:4) // t(7:7), '::')
        ! "Ddd Mmm dd hh:mm:ss yyyy", consistent with __DATE__ and __TIME__
        EXPECT_EQ(len_trim(ts), 26)
        EXPECT_TRUE(index(days, ts(2:4)) > 0)
        EXPECT_STREQ(ts(6:11), d(2:7))
        EXPECT_STREQ(ts(13:20), t(2:9))
        EXPECT_STREQ(ts(22:25), d(9:12))

        ! B46: a padded file name is trimmed in the location header
        nocolor = .true.
        msg = render(diagnostic_report(LEVEL_ERROR, message='padded', &
                label=label_type('here', 1, 1), source='padded.F90' // repeat(' ', 40)), 'x', 3)
        EXPECT_TRUE(index(msg, '--> padded.F90:3:1-2') > 0)
    END_TEST

    ! Regression test for B36, B39 and B41
    TEST('test_review_priority')
        use fpx_logging
        use fpx_macro
        use fpx_operators, only: evaluate_expression
        use fpx_parser, only: preprocess

        type(macro), allocatable :: macros(:)
        character(:), allocatable :: long
        character(8000) :: buf
        integer :: u, ios, k, v
        type(diagnostic_counts) :: counts

        ! B36: insert keeps every element and puts the new one in place
        allocate(macros(0))
        call add(macros, 'a', '1'); call add(macros, 'b', '2'); call add(macros, 'c', '3')
        call insert(macros, 2, macro('x', '9'))
        EXPECT_EQ(size(macros), 4)
        if (size(macros) == 4) then
            EXPECT_STREQ(macros(1)%chars // macros(2)%chars // macros(3)%chars // macros(4)%chars, 'axbc')
        end if
        ! inserting a defined name replaces it where it is
        call insert(macros, 1, macro('b', '5'))
        EXPECT_EQ(size(macros), 4)
        if (size(macros) == 4) then
            EXPECT_STREQ(macros(3)%chars, 'b')
            EXPECT_STREQ(macros(3)%value, '5')
        end if

        ! B39: 64-bit arithmetic, clamped when returned as a default integer
        call clear(macros)
        EXPECT_TRUE(evaluate_expression('2147483647 + 1 > 0', macros))
        EXPECT_TRUE(evaluate_expression('4294967296 * 4', macros, v))
        EXPECT_EQ(v, huge(v))
        EXPECT_TRUE(evaluate_expression('1L + 2u', macros, v))
        EXPECT_EQ(v, 3)

        ! B39: a line longer than 4096 characters is kept whole
        long = "s = '" // repeat('x', 5000) // "'"
        open(newunit=u, file='review_priority.F90', status='replace', action='write')
        write(u, '(A)') long
        close(u)
        call preprocess('review_priority.F90', 'review_priority.out')
        open(newunit=u, file='review_priority.out', status='old', action='read')
        read(u, '(A)', iostat=ios) buf
        close(u, status='delete')
        EXPECT_EQ(len_trim(buf), len(long))

        ! B41: a comment after the name is ignored, other text is warned about
        open(newunit=u, file='review_priority.F90', status='replace', action='write')
        write(u, '(A)') '#ifdef X ! comment'
        write(u, '(A)') '#endif'
        write(u, '(A)') '#undef X // comment'
        close(u)
        call preprocess('review_priority.F90', 'review_priority.out', counts)
        EXPECT_EQ(counts%warnings, 0)
        open(newunit=u, file='review_priority.F90', status='replace', action='write')
        write(u, '(A)') '#ifdef X Y'
        write(u, '(A)') '#endif'
        close(u)
        verbose = .false.
        call preprocess('review_priority.F90', 'review_priority.out', counts)
        verbose = .true.
        EXPECT_EQ(counts%warnings, 1)
        open(newunit=u, file='review_priority.out', status='old')
        close(u, status='delete')
        open(newunit=u, file='review_priority.F90', status='old')
        close(u, status='delete')
    END_TEST

    ! Used as a library, fpx gives the compiler that built it as __COMPILER__
    TEST('test_compiler_macro')
        use fpx_global
        use fpx_compiler, only: get_compiler
        use fpx_parser, only: preprocess

        character(256) :: line
        integer :: u, ios

        EXPECT_TRUE(.not. global%is_standalone)
        open(newunit=u, file='compiler_macro.F90', status='replace', action='write')
        write(u, '(A)') 'c = __COMPILER__'
        close(u)
        call preprocess('compiler_macro.F90', 'compiler_macro.out')
        open(newunit=u, file='compiler_macro.out', status='old', action='read')
        read(u, '(A)', iostat=ios) line
        close(u, status='delete')
        open(newunit=u, file='compiler_macro.F90', status='old')
        close(u, status='delete')
        EXPECT_STREQ(trim(line), 'c = ' // get_compiler(.false.))
    END_TEST

    ! A file named '<cwd>/./name' (as INQUIRE gives it with ifx on Linux) is
    ! shown as 'name' by __FILE__ and diagnostics
    TEST('test_source_name')
        use fpx_path, only: cwd
        use fpx_parser, only: preprocess

        character(256) :: line
        integer :: u, ios

        open(newunit=u, file='source_name.F90', status='replace', action='write')
        write(u, '(A)') 'f = __FILE__'
        close(u)
        call preprocess(cwd() // '/./source_name.F90', 'source_name.out')
        open(newunit=u, file='source_name.out', status='old', action='read')
        read(u, '(A)', iostat=ios) line
        close(u, status='delete')
        open(newunit=u, file='source_name.F90', status='old')
        close(u, status='delete')
        EXPECT_STREQ(trim(line), 'f = "source_name.F90"')
    END_TEST

    ! Directive names are matched as whole words, in lower case (J3 di00,
    ! cs01); a comment ends with the directive line (J3 co05), and
    ! C comments are ordinary text elsewhere (J3 cm07), as set by --std.
    TEST('test_directive_names')
        use fpx_logging
        use fpx_parser, only: preprocess
        use fpx_global, only: global
        use test_utils, only: getlines

        character(*), parameter :: src(10) = [character(32) :: &
                '#errors are fine', &       ! unknown
                '#if 0', &
                '#unknown', &               ! skipped: no message
                '#define X /' // '* open', & ! skipped: no message
                '#endif /' // '* open', &   ! error
                'a = 1', &
                '#DEFINE X 2', &            ! upper case
                '# 12 "file.f90"', &        ! line marker: no message
                'b = X /' // '* c *' // '/ + 3', &
                'c = 4 /' // '* d']
        character(256), allocatable :: lines(:)
        type(diagnostic_counts) :: counts
        logical :: verbose_saved, upper_saved, comments_saved
        integer :: k, u

        open(newunit=u, file='names.F90', status='replace', action='write')
        do k = 1, size(src)
            write(u, '(A)') trim(src(k))
        end do
        close(u)
        verbose_saved = verbose; verbose = .false.
        upper_saved = global%uppercase_directives
        comments_saved = global%block_comments
        global%block_comments = .false.
        do k = 1, 2
            global%uppercase_directives = k == 1
            call preprocess('names.F90', 'names.out', counts)
            call getlines('names.out', lines, keepall=.true.)
            EXPECT_EQ(counts%errors, 1)
            EXPECT_EQ(counts%warnings, 2)
            EXPECT_EQ(size(lines), 3)
            if (size(lines) == 3) then
                EXPECT_STREQ(trim(lines(1)), 'a = 1')
                EXPECT_STREQ(trim(lines(2)), merge('b = 2', 'b = X', k == 1) // ' /' // '* c *' // '/ + 3')
                EXPECT_STREQ(trim(lines(3)), 'c = 4 /' // '* d')
            end if
        end do
        global%uppercase_directives = upper_saved
        global%block_comments = comments_saved
        verbose = verbose_saved
        open(newunit=u, file='names.F90', status='old'); close(u, status='delete')
        open(newunit=u, file='names.out', status='old'); close(u, status='delete')
    END_TEST

    ! INCLUDE lines whose file is not found, and inclusions without end
    ! (J3 in18, in22, in26, ic01, ic12)
    TEST('test_include_lines')
        use fpx_logging
        use fpx_parser, only: preprocess
        use fpx_global, only: global
        use test_utils, only: getlines

        character(256), allocatable :: lines(:)
        type(diagnostic_counts) :: counts
        logical :: verbose_saved, lines_saved, require_saved
        integer :: u

        verbose_saved = verbose; verbose = .false.
        lines_saved = global%include_lines
        require_saved = global%require_include_lines

        ! The file includes itself twice, without a guard: each inclusion of
        ! the main file is reported once
        open(newunit=u, file='inclines.F90', status='replace', action='write')
        write(u, '(A)') 'a = 1'
        write(u, '(A)') 'include "inclines.F90"'
        write(u, '(A)') '#include "inclines.F90"'
        close(u)
        global%include_lines = .true.
        call preprocess('inclines.F90', 'inclines.out', counts)
        call getlines('inclines.out', lines, keepall=.true.)
        EXPECT_EQ(counts%errors, 2)
        EXPECT_EQ(size(lines), 201)

        open(newunit=u, file='inclines.F90', status='replace', action='write')
        write(u, '(A)') '#include'
        write(u, '(A)') '#define X 1'
        write(u, '(A)') '#include X'
        write(u, '(A)') "include 'not_there.inc'"
        close(u)
        global%require_include_lines = .false.
        call preprocess('inclines.F90', 'inclines.out', counts)
        call getlines('inclines.out', lines, keepall=.true.)
        EXPECT_EQ(counts%errors, 2)
        EXPECT_EQ(size(lines), 1)
        EXPECT_STREQ(trim(lines(1)), "include 'not_there.inc'")

        global%require_include_lines = .true.
        call preprocess('inclines.F90', 'inclines.out', counts)
        call getlines('inclines.out', lines, keepall=.true.)
        EXPECT_EQ(counts%errors, 3)
        EXPECT_EQ(size(lines), 0)

        global%include_lines = .false.
        call preprocess('inclines.F90', 'inclines.out', counts)
        call getlines('inclines.out', lines, keepall=.true.)
        EXPECT_EQ(counts%errors, 2)
        EXPECT_EQ(size(lines), 1)

        global%include_lines = lines_saved
        global%require_include_lines = require_saved
        verbose = verbose_saved
        open(newunit=u, file='inclines.F90', status='old'); close(u, status='delete')
        open(newunit=u, file='inclines.out', status='old'); close(u, status='delete')
    END_TEST

    ! Constructs that the standard forbids: each source gives one message, an
    ! error or a warning. Some are errors with strict_rules (--std) only.
    TEST('test_strict_rules')
        use fpx_logging
        use fpx_parser, only: preprocess
        use fpx_global, only: global

        integer, parameter :: nalways = 9, nstrict = 9, nvalid = 7
        ! Lines are separated by '|'
        character(*), parameter :: src(nalways + nstrict + nvalid) = [character(64) :: &
                '#define F(a, b, a) a', &                       ! df06
                '#define A ## x', &                             ! tp07
                '#define F(x) x ##', &                          ! tp07
                '#define defined 1', &                          ! pm12
                '#undef defined', &                             ! pm12
                '#define 1A 2', &
                '#define', &
                '#if 0|#else|#elif 1|#endif', &                 ! if15
                '#if 1|#else|#else|#endif', &                   ! if15
                '#define A+1', &                                ! do04
                '#define A 1|#define A 2', &                    ! do26
                '#define A 1|#define A() 1', &                  ! do26
                '#define F(a) a|#define F(b) b', &              ! df34
                '#undef __LINE__', &                            ! ud02
                '#define __FILE__ 1', &
                '#define F(a) __VA_ARGS__', &                   ! vm03
                '#pragma', &                                    ! pr02
                '#define P STDF x|#pragma P', &                 ! pr10
                '#define A  1 +  2|#define A 1 + 2', &          ! do28
                '#define F(a , b) a|#define F(a,b) a', &
                '#define A 1|#undef A|#define A 2', &
                '#define F(...) __VA_ARGS__ __VA_OPT__(x)', &
                '#define F(a) "__VA_ARGS__" #a', &
                '#for i in [1,2]|#define A ${i}|#endfor', &
                '#if 0|#if 0|#else|#endif|#elif 1|#else|#endif']
        type(diagnostic_counts) :: counts
        logical :: verbose_saved, strict_saved, strict
        integer :: i, k, u, start, bar

        verbose_saved = verbose; verbose = .false.
        strict_saved = global%strict_rules
        do k = 1, 2
            strict = k == 2
            global%strict_rules = strict
            do i = 1, size(src)
                open(newunit=u, file='strict.F90', status='replace', action='write')
                start = 1
                do
                    bar = index(src(i)(start:), '|')
                    if (bar == 0) exit
                    write(u, '(A)') src(i)(start:start + bar - 2)
                    start = start + bar
                end do
                write(u, '(A)') trim(src(i)(start:))
                close(u)
                call preprocess('strict.F90', 'strict.out', counts)
                if (i <= nalways) then
                    EXPECT_EQ(counts%errors, 1)
                    EXPECT_EQ(counts%warnings, 0)
                else if (i <= nalways + nstrict) then
                    EXPECT_EQ(counts%errors, merge(1, 0, strict))
                    EXPECT_EQ(counts%warnings, merge(0, 1, strict))
                else
                    EXPECT_EQ(counts%errors, 0)
                    EXPECT_EQ(counts%warnings, 0)
                end if
            end do
        end do
        global%strict_rules = strict_saved
        verbose = verbose_saved
        open(newunit=u, file='strict.F90', status='old'); close(u, status='delete')
        open(newunit=u, file='strict.out', status='old'); close(u, status='delete')
    END_TEST

    ! Runs share no state: sources preprocessed by the threads of an OpenMP
    ! loop (serially when OpenMP is off) give the same output and the same
    ! diagnostic counts as when they are preprocessed one after the other.
    TEST('test_parallel_runs')
        use fpx_logging
        use fpx_parser, only: preprocess
        use test_utils, only: getlines

        integer, parameter :: nfiles = 16, nlines = 16
        character(256) :: ref(nlines, nfiles)
        character(256), allocatable :: lines(:)
        character(32) :: src(nfiles), dst(nfiles)
        type(diagnostic_counts) :: ref_counts(nfiles), counts(nfiles)
        integer :: nref(nfiles)
        logical :: verbose_saved
        integer :: i, j, u

        do i = 1, nfiles
            write(src(i), '(A,I0,A)') 'parallel_', i, '.F90'
            write(dst(i), '(A,I0,A)') 'parallel_', i, '.out'
            open(newunit=u, file=src(i), status='replace', action='write')
            write(u, '(A,I0)') '#define N ', i
            write(u, '(A)') '#define ADD(a, b) a + b'
            write(u, '(A)') '#if N % 2 == 0'
            write(u, '(A)') 'x = ADD(N, &'
            write(u, '(A)') '        1)'
            write(u, '(A)') '#else'
            write(u, '(A)') 'y = N * ' // char(92)
            write(u, '(A)') '    2'
            write(u, '(A)') '#endif'
            write(u, '(A)') '#for k in [1, 2]'
            write(u, '(A)') 'z = ${k} + N'
            write(u, '(A)') '#endfor'
            write(u, '(A)') '#if N % 5 == 0'
            write(u, '(A)') '#error "multiple of five"'
            write(u, '(A)') '#elif N % 3 == 0'
            write(u, '(A)') '#warning "multiple of three"'
            write(u, '(A)') '#endif'
            write(u, '(A)') '#undef N /' // '* open comment'
            close(u)
        end do

        verbose_saved = verbose
        verbose = .false.
        do i = 1, nfiles
            call preprocess(src(i), dst(i), ref_counts(i))
            call getlines(dst(i), lines, keepall=.true.)
            nref(i) = min(size(lines), nlines)
            ref(:nref(i), i) = lines(:nref(i))
        end do
        !$omp parallel do schedule(dynamic)
        do i = 1, nfiles
            call preprocess(src(i), dst(i), counts(i))
        end do
        !$omp end parallel do
        verbose = verbose_saved

        do i = 1, nfiles
            call getlines(dst(i), lines, keepall=.true.)
            EXPECT_EQ(size(lines), nref(i))
            do j = 1, min(size(lines), nref(i))
                EXPECT_STREQ(trim(lines(j)), trim(ref(j, i)))
            end do
            EXPECT_EQ(counts(i)%errors, ref_counts(i)%errors)
            EXPECT_EQ(counts(i)%warnings, ref_counts(i)%warnings)
            ! the comment left open, plus the #error of multiples of five
            EXPECT_EQ(counts(i)%errors, merge(2, 1, mod(i, 5) == 0))
            EXPECT_EQ(counts(i)%warnings, merge(1, 0, mod(i, 3) == 0 .and. mod(i, 5) /= 0))
            open(newunit=u, file=dst(i), status='old')
            close(u, status='delete')
            open(newunit=u, file=src(i), status='old')
            close(u, status='delete')
        end do
        EXPECT_STREQ(trim(ref(1, 2)), 'x = 2 + 1')
        EXPECT_STREQ(trim(ref(1, 3)), 'y = 3 * 2')
        EXPECT_STREQ(trim(ref(2, 3)), 'z = 1 + 3')
    END_TEST

    TEST('test_logging')
        use fpx_logging

        character(:), allocatable :: errmsg
        character(*), parameter :: nl = new_line('A')
        
        verbose = .false.
        nocolor = .true.
        !conditionals
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                message = 'Conditional nesting too deep', &
                source = __FILE__), &
                '#if x > 0', 1)
        
        EXPECT_STREQ(errmsg, 'error: Conditional nesting too deep'//nl//' --> '//__FILE__//':1:1-10'//nl//'  |'//nl//'1 | #if x > 0'//nl//'  | ^^^^^^^^^ '//nl//'  |')
    
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                message = 'Syntax error', &
                label = label_type('#elifdef without matching #if', 1, len_trim('#elifdef _DEBUG')), &
                source = __FILE__), &
                '#elifdef _DEBUG', 5)
                
        EXPECT_STREQ(errmsg, 'error: Syntax error'//nl//' --> '//__FILE__//':5:1-16'//nl//'  |'//nl//'5 | #elifdef _DEBUG'//nl//'  | ^^^^^^^^^^^^^^^ #elifdef without matching #if'//nl//'  |')
        
        !define
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                message = 'Syntax error', &
                label = label_type('Missing closing parenthesis in macro definition', len_trim('#define FOO(x, y') + 1, 1), &
                source = __FILE__), &
                '#define FOO(x, y', 12)
                
        EXPECT_STREQ(errmsg, 'error: Syntax error'//nl//'  --> '//__FILE__//':12:17-18'//nl//'   |'//nl//'12 | #define FOO(x, y'//nl//'   |                 ^ Missing closing parenthesis in macro definition'//nl//'   |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                    message = 'Reserved macro name', &
                    label = label_type('"defined" cannot be used as a macro name', 13, len('defined')), &
                    source = __FILE__), &
                    '#if defined(defined)', 3)
        EXPECT_STREQ(errmsg, 'error: Reserved macro name'//nl//' --> '//__FILE__//':3:13-20'//nl//'  |'//nl//'3 | #if defined(defined)'//nl//'  |             ^^^^^^^ "defined" cannot be used as a macro name'//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_WARNING, &
                        message = 'Unknown macro', &
                        label = label_type('TEST' // ' not found', index('#undef test', 'test'), len('test')), &
                        source = __FILE__), &
                        '#undef TEST')
        EXPECT_STREQ(errmsg, 'warning: Unknown macro'//nl//' --> '//__FILE__//':1:8-12'//nl//'  |'//nl//'1 | #undef TEST'//nl//'  |        ^^^^ TEST not found'//nl//'  |')
        
        !include
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message = 'Malformed #include directive', &
                        label = label_type('Filepath should either be delimited by "<...>" or "..."', index('#include myfile.inc', 'myfile.inc'), len('myfile.inc')), &
                        source = __FILE__), &
                        '#include myfile.inc', 5)
        EXPECT_STREQ(errmsg, 'error: Malformed #include directive'//nl//' --> '//__FILE__//':5:10-20'//nl//'  |'//nl//'5 | #include myfile.inc'//nl//'  |          ^^^^^^^^^^ Filepath should either be delimited by "<...>" or "..."'//nl//'  |')
    
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message = 'File not found', &
                        label = label_type('Cannot find include file myfile.inc', index('#include <myfile.inc>', 'myfile.inc'), len('myfile.inc')), &
                        source = __FILE__), &
                        '#include <myfile.inc>', 12)
        EXPECT_STREQ(errmsg, 'error: File not found'//nl//'  --> '//__FILE__//':12:11-21'//nl//'   |'//nl//'12 | #include <myfile.inc>'//nl//'   |           ^^^^^^^^^^ Cannot find include file myfile.inc'//nl//'   |')

        !macro
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Variadic macro issue', &
                        label=label_type('Too few arguments for macro FOO', index('FOO(a, b)','(') + 1, index('FOO(a, b)',')') - index('FOO(a, b)','(') - 1), &
                        source=__FILE__), &
                        'FOO(a, b)', 1)
        EXPECT_STREQ(errmsg, 'error: Variadic macro issue'//nl//' --> '//__FILE__//':1:5-9'//nl//'  |'//nl//'1 | FOO(a, b)'//nl//'  |     ^^^^ Too few arguments for macro FOO'//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Function-like macro issue', &
                        label=label_type('Too few arguments for macro FOO', index('FOO(a, b)','(') + 1, index('FOO(a, b)',')') - index('FOO(a, b)','(') - 1), &
                        source=__FILE__), &
                        'FOO(a, b)', 1)
        EXPECT_STREQ(errmsg, 'error: Function-like macro issue'//nl//' --> '//__FILE__//':1:5-9'//nl//'  |'//nl//'1 | FOO(a, b)'//nl//'  |     ^^^^ Too few arguments for macro FOO'//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Syntax error', &
                        label=label_type('No token before ##', 1, 2), &
                        source=__FILE__), &
                        '## TEST', 3)
        EXPECT_STREQ(errmsg, 'error: Syntax error'//nl//' --> '//__FILE__//':3:1-3'//nl//'  |'//nl//'3 | ## TEST'//nl//'  | ^^ No token before ##'//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Failed macro expansion', &
                        label=label_type('Circular macro detected', index('#define FOO FOO', 'FOO'), len('FOO')), &
                        source=__FILE__), &
                        '#define FOO FOO', 3)
        EXPECT_STREQ(errmsg, 'error: Failed macro expansion'//nl//' --> '//__FILE__//':3:9-12'//nl//'  |'//nl//'3 | #define FOO FOO'//nl//'  |         ^^^ Circular macro detected'//nl//'  |')
        
        !operator
        
        !parser
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Error opening input file: ' // __FILE__, &
                        source=__FILE__), &
                        '')
        EXPECT_STREQ(errmsg, 'error: Error opening input file: '//__FILE__//nl//' --> '//__FILE__//':1:1-1'//nl//'  |'//nl//'1 | '//nl//'  |  '//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Unclosed conditional block at end of file', &
                        label=label_type('Missing conditional statement #endif', 1, 1), &
                        source=__FILE__), &
                        'subroutine foo(x)', 1)
        EXPECT_STREQ(errmsg, 'error: Unclosed conditional block at end of file'//nl//' --> '//__FILE__//':1:1-2'//nl//'  |'//nl//'1 | subroutine foo(x)'//nl//'  | ^ Missing conditional statement #endif'//nl//'  |')
        
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='Unexpected character', &
                        label=label_type('Trailing new line "\"', len('#define _DEBUG \'), 1), &
                        source=__FILE__), &
                        '#define _DEBUG \', 1)
        EXPECT_STREQ(errmsg, 'error: Unexpected character'//nl//' --> '//__FILE__//':1:16-17'//nl//'  |'//nl//'1 | #define _DEBUG '//char(92)//nl//'  |                ^ Trailing new line "\"'//nl//'  |')

        !token
        errmsg = render(diagnostic_report(LEVEL_ERROR, &
                        message='The maximum number of tokens has been reached', &
                        label=label_type('Too many tokens in expression.', 1, 1)), &
                        'Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum.')
        EXPECT_STREQ(errmsg, 'error: The maximum number of tokens has been reached'//nl//'  |'//nl//'1 | Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum.'//nl//'  | ^ Too many tokens in expression.'//nl//'  |')
    END_TEST
END_TESTPROGRAM