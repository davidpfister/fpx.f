#include <assertion.inc>
TESTPROGRAM(test_cli)
    TEST('cli')
        use test_utils
        use fpx_path
        use fpx_string, only: starts_with

        character(256), allocatable :: lines(:)
        character(:), allocatable :: fpx
        integer :: exitstat, cmdstat, i, iline
        logical :: exists
#ifdef _FPM
#ifdef _WIN32
        character(*), parameter :: fpmcmd   = 'fpm run --runner > tests\output.txt'
        character(*), parameter :: fpxcmd   = ' tests\cli\test.f90 tests\cli\test.out.f90 -Itests\cli\include'
        character(*), parameter :: exepath  = 'tests\cli\test.out.exe'
        character(*), parameter :: gfortcmd = 'gfortran -o '//exepath//' tests\cli\test.out.f90'
        character(*), parameter :: execmd   =  exepath//' > nul 2>& 1'
        character(*), parameter :: outpath  = 'tests\output.txt'
        character(*), parameter :: defcmd   = ' tests\cli\defines.F90 tests\cli\defines.out -DFOO=7 -D BAR -U_WIN32 -I tests\cli\include'
        character(*), parameter :: defout   = 'tests\cli\defines.out'
#else
        character(*), parameter :: fpmcmd   = 'fpm run --runner > tests/output.txt'
        character(*), parameter :: fpxcmd   = ' tests/cli/test.f90 tests/cli/test.out.f90 -Itests/cli/include'
        character(*), parameter :: exepath  = 'tests/cli/test.out.exe'
        character(*), parameter :: gfortcmd = 'gfortran -o '//exepath//' tests/cli/test.out.f90'
        character(*), parameter :: execmd   =  exepath//' > /dev/null 2>& 1'
        character(*), parameter :: outpath  = 'tests/output.txt'
        character(*), parameter :: defcmd   = ' tests/cli/defines.F90 tests/cli/defines.out -DFOO=7 -D BAR -U_WIN32 -I tests/cli/include'
        character(*), parameter :: defout   = 'tests/cli/defines.out'
#endif
#else
        character(*), parameter :: fpmcmd   = 'fpm run --runner > output.txt 2>&1'
        character(*), parameter :: fpxcmd   = ' cli\test.f90 cli\test.out.f90 -Icli\include'
        character(*), parameter :: exepath  = 'cli\test.out.exe'
        character(*), parameter :: gfortcmd = 'gfortran -o '//exepath//' cli\test.out.f90'
        character(*), parameter :: execmd   =  exepath//' > nul 2>&1'
        character(*), parameter :: outpath  = 'output.txt'
        character(*), parameter :: defcmd   = ' cli\defines.F90 cli\defines.out -DFOO=7 -D BAR -U_WIN32 -I cli\include'
        character(*), parameter :: defout   = 'cli\defines.out'
#endif
#ifndef _FPM
        call chdir('..')
#endif
        call execute_command_line(fpmcmd)
        call getlines(outpath, lines, keepall = .false., delete = .true.)
        do i = 1, size(lines)
            if (starts_with(lines(i), 'build')) then
                iline = i
                exit
            end if
        end do
#ifdef _FPM
        fpx = trim(lines(iline))
#else
        fpx = join('..', trim(lines(iline)))
#endif
#ifdef _FPM
        call execute_command_line(trim(lines(iline))//fpxcmd, exitstat = exitstat, cmdstat = cmdstat)
#else
        call execute_command_line(join('..', trim(lines(iline))//fpxcmd), exitstat = exitstat, cmdstat = cmdstat)
#endif
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        call execute_command_line(gfortcmd, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)
        call execute_command_line(execmd, exitstat = exitstat, cmdstat = cmdstat)
        EXPECT_EQ(exitstat, 0)
        EXPECT_EQ(cmdstat, 0)

        open(unit = 1234, iostat=exitstat, file=exepath,status='old')
        if(exitstat == 0) close(1234, status='delete')

        ! B05: -D, -U and -I, with attached and separate values
#ifdef _FPM
        call execute_command_line(trim(lines(iline))//defcmd, exitstat = exitstat, cmdstat = cmdstat)
#else
        call execute_command_line(join('..', trim(lines(iline))//defcmd), exitstat = exitstat, cmdstat = cmdstat)
#endif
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
        call execute_command_line(fpx//' --no-such-option'//defcmd, exitstat = exitstat, cmdstat = cmdstat)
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
    END_TEST
END_TESTPROGRAM