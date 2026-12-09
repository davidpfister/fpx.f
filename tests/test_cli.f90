#include <assertion.inc>
TESTPROGRAM(test_cli)
    TEST('cli')
        use test_utils
        use fpx_path
        use fpx_string, only: starts_with

        character(256), allocatable :: lines(:)
        character(:), allocatable :: fpx, fc, compilecmd
        integer :: exitstat, cmdstat, i, iline
        logical :: exists
#ifdef _WIN32
        character(*), parameter :: exe      = '.exe'
        character(*), parameter :: devnull  = ' > nul 2>&1'
#else
        character(*), parameter :: exe      = ''
        character(*), parameter :: devnull  = ' > /dev/null 2>&1'
#endif
#ifdef _FPM
#ifdef _WIN32
        character(*), parameter :: fpxcmd   = ' tests\cli\test.f90 tests\cli\test.out.f90 -Itests\cli\include'
        character(*), parameter :: srcpath  = 'tests\cli\test.out.f90'
        character(*), parameter :: exepath  = 'tests\cli\test.out.exe'
        character(*), parameter :: defcmd   = ' tests\cli\defines.F90 tests\cli\defines.out -DFOO=7 -D BAR -U_WIN32 -I tests\cli\include'
        character(*), parameter :: defout   = 'tests\cli\defines.out'
#else
        character(*), parameter :: fpxcmd   = ' tests/cli/test.f90 tests/cli/test.out.f90 -Itests/cli/include'
        character(*), parameter :: srcpath  = 'tests/cli/test.out.f90'
        character(*), parameter :: exepath  = 'tests/cli/test.out.exe'
        character(*), parameter :: defcmd   = ' tests/cli/defines.F90 tests/cli/defines.out -DFOO=7 -D BAR -U_WIN32 -I tests/cli/include'
        character(*), parameter :: defout   = 'tests/cli/defines.out'
#endif
#else
        character(*), parameter :: outpath  = 'output.txt'
        character(*), parameter :: fpxcmd   = ' cli\test.f90 cli\test.out.f90 -Icli\include'
        character(*), parameter :: srcpath  = 'cli\test.out.f90'
        character(*), parameter :: exepath  = 'cli\test.out.exe'
        character(*), parameter :: defcmd   = ' cli\defines.F90 cli\defines.out -DFOO=7 -D BAR -U_WIN32 -I cli\include'
        character(*), parameter :: defout   = 'cli\defines.out'
#endif

        ! The output of fpx is compiled with the compiler that built this test.
        fc = fortran_compiler()
#ifdef _FPM
        ! fpm builds the app next to the tests: <build>/test/test_cli and
        ! <build>/app/fpx, so the fpx under test has the same compiler and
        ! flags as this test.
        block
            character(4096) :: arg0
            call get_command_argument(0, arg0)
            fpx = join(join(dirpath(dirpath(trim(arg0))), 'app'), 'fpx' // exe)
        end block
#else
        call chdir('..')
        call execute_command_line('fpm run --runner --compiler ' // fc // ' > ' // outpath // ' 2>&1')
        call getlines(outpath, lines, keepall = .false., delete = .true.)
        iline = 0
        do i = 1, size(lines)
            if (starts_with(lines(i), 'build')) then
                iline = i
                exit
            end if
        end do
        fpx = 'fpx' // exe
        if (iline > 0) fpx = join('..', trim(lines(iline)))
#endif
        inquire(file=fpx, exist=exists)
        EXPECT_TRUE(exists)

        call execute_command_line(fpx//fpxcmd, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        compilecmd = fc // ' -o ' // exepath // ' ' // srcpath
        call execute_command_line(compilecmd // devnull, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        call execute_command_line(exepath // devnull, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)

        ! Remove what the compilation left behind (the module of test.out.f90
        ! and, with some compilers, the object file go to the current directory).
        call remove_file(exepath)
        call remove_file('test_object_type.mod')
        call remove_file('test.out.obj')
        call remove_file('test.out.o')

        ! B05: -D, -U and -I, with attached and separate values
        call execute_command_line(fpx//defcmd, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        call getlines(defout, lines, keepall = .false., delete = .true.)
        EXPECT_EQ(size(lines), 4)
        if (size(lines) == 4) then
            EXPECT_STREQ(trim(lines(1)), 'foo = 7')
            EXPECT_STREQ(trim(lines(2)), 'bar = 1')
            EXPECT_STREQ(trim(lines(3)), 'no_win32 = 1')
            EXPECT_STREQ(trim(lines(4)), 'from_include_dir = 1')
        end if

        ! B43: an unknown option is an error and no file is processed
        call execute_command_line(fpx//' --no-such-option'//defcmd//devnull, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 1)
        EXPECT_EQ(cmdstat, 0)
        inquire(file=defout, exist=exists)
        EXPECT_TRUE(.not. exists)
        ! B43: the documented options are accepted
        call execute_command_line(fpx//' --std --extra-macros --no-explicit-conti'//defcmd, &
                exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        call getlines(defout, lines, keepall = .false., delete = .true.)
        EXPECT_EQ(size(lines), 4)

        ! The standalone preprocessor gives FC as __COMPILER__
        block
            integer :: u
            open(newunit=u, file='compiler_macro.F90', status='replace', action='write')
            write(u, '(A)') 'c = __COMPILER__'
            close(u)
        end block
#ifdef _WIN32
        call execute_command_line('set "FC=myfc" && '//fpx//' compiler_macro.F90 compiler_macro.out', &
                exitstat = exitstat, cmdstat = cmdstat)
#else
        call execute_command_line('FC=myfc '//fpx//' compiler_macro.F90 compiler_macro.out', &
                exitstat = exitstat, cmdstat = cmdstat)
#endif
        EXPECT_EQ(exitstat, 0)
        call getlines('compiler_macro.out', lines, keepall = .false., delete = .true.)
        EXPECT_EQ(size(lines), 1)
        if (size(lines) == 1) then
            EXPECT_STREQ(trim(lines(1)), 'c = myfc')
        end if
        call remove_file('compiler_macro.F90')
    END_TEST

END_TESTPROGRAM
