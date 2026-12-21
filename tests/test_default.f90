#include <assertion.inc>
TESTPROGRAM(test_default)
    block
        use fpx_parser
        use test_utils
        use fpx_path
        use fpx_macro

        character(256), allocatable  :: files(:)
        character(:), allocatable :: ref
        integer :: i, j

        TEST_PRINT('fpx_unit_test')

#ifdef _FPM
        call chdir(join('tests','default'))
#endif
        call getfiles('', files)
        
        global%support_forloop = .true.
        global%disable_continuation = .true.
        
        call add(global%macros, macro('__WINDOWS__'))
        call add(global%macros, macro('VALUE', '10'))
        call add(global%macros, macro('FEATURE_C'))

        do i = 1, size(files)
            if (filename(files(i), .true.) == 'main.f90') &
                cycle
            if (index(files(i), '.out') > 0) then
                cycle
            else if (index(files(i), '.ref') > 0) then
                cycle
            else if (index(files(i), '.f90') > 0 .or. index(files(i), '.F90') > 0 .or. index(files(i), '.c') > 0) then
                call preprocess(trim(files(i)), trim(files(i))//'.out')

                TEST(filename(files(i)))
                    logical :: exists
                    integer :: ierr, unit, cunit
                    character(256), allocatable :: actual(:), expected(:)
                    inquire(file=trim(files(i))//'.out', exist=exists)
#if defined (_DEBUG) || defined (DEBUG)
                    ASSERT_TRUE(exists)
#endif
                    ref = files(i); ref(index(ref, '.', back = .true.) + 1:) = 'ref'
                    ref = trim(ref)
                    call getlines(trim(files(i))//'.out', actual, .false.)
                    call getlines(ref, expected, .false.)

                    EXPECT_EQ(size(actual), size(expected))

                    do j = 1, min(size(actual), size(expected))
                        EXPECT_STREQ(trim(actual(j)), trim(expected(j)))
                    end do
                END_TEST
            end if
        end do
#ifdef _FPM
        call chdir(join('..','..'))
#endif
    end block

    ! Regression test for B16: a file that ends with an open comment, a
    ! #for block or a conditional block does not affect the next call.
    TEST('state_reset_between_calls')
        use fpx_parser
        use fpx_logging, only: verbose

        character(*), parameter :: unclosed(3) = [character(32) :: &
                'x = 1|#undef X /' // '* never closed', &
                '#for i in [1,2]|loop_${i}', &
                'y = 2|#ifdef UNDEFINED_NAME']
        character(*), parameter :: scratch(4) = [character(16) :: 'state_first.F90', &
                'state_first.out', 'state_next.F90', 'state_next.out']
        character(256) :: line
        integer :: k, u, ios, start, bar
        logical :: verbose_saved

        verbose_saved = verbose
        verbose = .false.  ! the unclosed constructs are reported, as they should
        open(newunit=u, file='state_next.F90', status='replace', action='write')
        write(u, '(A)') 'kept = 3'
        close(u)
        do k = 1, size(unclosed)
            open(newunit=u, file='state_first.F90', status='replace', action='write')
            start = 1
            do
                bar = index(unclosed(k)(start:), '|')
                if (bar == 0) exit
                write(u, '(A)') unclosed(k)(start:start + bar - 2)
                start = start + bar
            end do
            write(u, '(A)') trim(unclosed(k)(start:))
            close(u)
            call preprocess('state_first.F90', 'state_first.out')
            call preprocess('state_next.F90', 'state_next.out')

            open(newunit=u, file='state_next.out', status='old', action='read')
            line = ''
            read(u, '(A)', iostat=ios) line
            EXPECT_EQ(ios, 0)
            EXPECT_STREQ(trim(line), 'kept = 3')
            close(u)
        end do
        verbose = verbose_saved
        do k = 1, 4
            open(newunit=u, file=trim(scratch(k)), status='old', iostat=ios)
            if (ios == 0) close(u, status='delete')
        end do
    END_TEST
END_TESTPROGRAM