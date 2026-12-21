!> @file
!! @defgroup group_path Path
!! A modern, portable Fortran module for path manipulation and basic directory operations.
!! This module provides a clean interface for working with file system paths
!! in a platform-independent way. It correctly handles both Unix ('/') and Windows ('\') path
!! separators through conditional compilation and offers deferred-length character results
!! for maximum flexibility.
!!
!! The module builds upon the @link fpx_string fpx_string @endlink module for @link fpx_string::string string @endlink type support
!! and provides
!! overloads of key procedures to accept either intrinsic `character(*)` or `type(string)`
!! arguments.
!!
!! Features include:
!! - Detection of absolute and rooted paths
!! - Cross-platform path joining
!! - Extraction of directory and filename components
!! - Splitting paths into head/tail elements
!! - Retrieval and modification of the current working directory
!! - Support for both intrinsic CHARACTER and type(string) arguments
!! - Changing the current working directory (`chdir`)
!!
!! @note All path-returning functions return allocatable deferred-length characters.
!! @note The public generic `join` interface works with any combination of `character` and `string`.
!!
!! @section path_examples Examples
!! @code{.f90}
!! character(:), allocatable :: p1, p2, full
!!
!! p1 = '/home/user/docs'
!! p2 = 'report.pdf'
!! full = join(p1, p2)                ! => '/home/user/docs/report.pdf'
!!
!! print *, is_absolute(full)         ! .true.  (on Unix)
!! print *, filename(full)            ! 'report'
!! print *, filename(full,.true.)     ! 'report.pdf'
!! print *, dirpath(full)             ! '/home/user/docs'
!! ...
!! @endcode
!!
!! On Windows:
!! @code{.f90}
!! character(:), allocatable :: p
!! p = join('C:\Users', 'Alice', 'Documents')
!! ! p == 'C:\Users\Alice\Documents'
!! print *, is_absolute(p)   ! .true.
!! ...
!! @endcode
module fpx_path
    use, intrinsic :: iso_c_binding
    use fpx_string

    implicit none; private

    public :: join, &
          is_absolute, &
          is_rooted, &
          filename, &
          filename_to, &
          join_to, &
          dirpath, &
          dirname, &
          split_path, &
          cwd, &
          cwd_to, &
          chdir

    !! @cond
#ifdef _WIN32
    !> Platform-dependent directory separator.
    !!
    !! '/' on Unix-like systems,
    !! '\' on Windows.
    !!
    !! @ingroup group_path
    character, parameter    :: separator = '\'
    character(*), parameter :: alphabet = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'
#else
    !> Platform-dependent directory separator.
    !!
    !! '/' on Unix-like systems,
    !! '\' on Windows.
    !!
    !! @ingroup group_path
    character, parameter :: separator = '/'
#endif

#ifdef _WIN32
    interface
        function getcwd_c(buf, size) bind(C, name='_getcwd') result(r)
            import
            implicit none
            type(c_ptr) :: r
            ! allow(assumed-size, assumed-size-character-intent)
            character(kind=c_char), intent(out) :: buf(*)
            integer(kind=c_size_t), value       :: size
        end function
    end interface
#else
    interface
        function getcwd_c(buf, size) bind(C, name='getcwd') result(r)
            import
            implicit none
            type(c_ptr) :: r
            ! allow(assumed-size, assumed-size-character-intent)
            character(kind=c_char), intent(out) :: buf(*)
            integer(kind=c_size_t), value       :: size
        end function
    end interface
#endif

    interface
        integer(c_int) function chdir_c(path) bind(C, name='chdir')
            import
            implicit none
            ! allow(assumed-size)
            character(kind=c_char), intent(in) :: path(*)
        end function
    end interface
    !! @endcond

    !> Join path components using the platform separator.
    !!
    !! The generic interface accepts any combination of intrinsic
    !! `character(*)` and @link fpx_string::string string @endlink
    !! arguments.
    !!
    !! Supported overloads:
    !! - join(character, character)
    !! - join(character, string)
    !! - join(string, character)
    !! - join(string, string)
    !!
    !! @b Examples
    !! @code{.f90}
    !! character(:), allocatable :: p
    !!
    !! p = join('/usr','bin')
    !! ! '/usr/bin'
    !!
    !! p = join(string('/usr'),'local')
    !! ! '/usr/local'
    !! ...
    !! @endcode
    !! @ingroup group_path
    interface join
        module procedure :: join_character_character
        module procedure :: join_string_character
        module procedure :: join_character_string
        module procedure :: join_string_string
    end interface

contains

    !> Returns .true. if the path is absolute.
    !! On Unix a path is absolute when it starts with '/'.
    !! On Windows a path is absolute when it starts with a drive letter followed by ':\'
    !! (e.g. 'C:\', 'd:/temp').
    !!
    !! @param[in] filepath  Path to test
    !! @return res          .true. if filepath is absolute
    !!
    !! @code{.f90}
    !!    print *, is_absolute('/home/user')   ! .true.  (Unix)
    !!    print *, is_absolute('C:\\Temp')     ! .true.  (Windows)
    !!    print *, is_absolute('docs/..')      ! .false.
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_path
    pure logical function is_absolute(filepath) result(res)
        character(*), intent(in)        :: filepath
#ifdef _WIN32
        if (len(filepath) < 2) then
            res = .false.
            return
        end if
        res = scan(filepath(1:1), alphabet) /= 0 .and. filepath(2:2) == ':'
#else
        res = filepath(1:1) == separator
#endif

    end function

    !> Returns .true. if the path is rooted (starts with a separator) or is absolute.
    !! A rooted path begins with the platform separator ('\' on Windows, '/' elsewhere)
    !! even if it is not a full absolute path (e.g. '/temp' on Linux).
    !!
    !! @param[in] filepath  Path to test
    !! @return res          .true. if filepath is rooted
    !!
    !! @ingroup group_path
    pure logical function is_rooted(filepath) result(res)
        character(*), intent(in)        :: filepath
        !private
        integer :: length

        length = len(filepath)
#ifdef _WIN32
        res = (length >= 1 .and. filepath(1:1) == separator) .or. is_absolute(filepath)
#else
        res = (length > 0 .and. filepath(1:1) == separator)
#endif
    end function

    !! Returns the filename component of a path.
    !!
    !! The directory portion is discarded. By default, the final
    !! extension is removed; when `keepext=.true.` the full filename
    !! is returned unchanged.
    !! By default the extension is stripped. If keepext=.true. the full filename
    !! including extension is returned.
    !!
    !! @param[in] filepath   Full or relative path
    !! @param[in] keepext    Optional; keep extension when .true.
    !! @return res           Filename (without path)
    !!
    !! @code{f.90}
    !!    print *, filename('dir/file.txt')        ! 'file'
    !!    print *, filename('dir/file.txt',.true.) ! 'file.txt'
    !!    print *, filename('archive.tar.gz')      ! 'archive.tar'
    !! @endcode
    !!
    !! @ingroup group_path
    pure function filename(filepath, keepext) result(res)
        character(*), intent(in)        :: filepath
        character(:), allocatable       :: res
        logical, intent(in), optional   :: keepext

        call filename_to(res, filepath, keepext)
    end function

    !> Same as @ref filename, with the result returned in `res`.
    !!
    !! The library calls the subroutine forms (`*_to`): gfortran keeps the
    !! length of a deferred-length function result in a static variable of
    !! the caller, which threads running at the same time would share
    !! (GCC PR 113797).
    !!
    !! @ingroup group_path
    pure subroutine filename_to(res, filepath, keepext)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: filepath
        logical, intent(in), optional           :: keepext
        !private
        integer :: ipoint, islash

        ipoint = index(filepath, '.', back=.true.)
        islash = index(filepath, separator, back=.true.)
        if (ipoint < islash) ipoint = len_trim(filepath) + 1
        if (present(keepext)) then
            if (keepext) then
                res = filepath(islash + 1:len_trim(filepath))
            else
                res = filepath(islash + 1: ipoint - 1)
            end if
        else
            res = filepath(islash + 1: ipoint - 1)
        end if
    end subroutine

    !> Implementation of @ref join for character arguments.
    !!
    !! @copydetails join
    !!
    !! @ingroup group_path
    pure function join_character_character(path1, path2) result(res)
        character(*), intent(in) :: path1
        character(*), intent(in) :: path2
        character(:), allocatable :: res

        call join_to(res, path1, path2)
    end function

    !> Same as @ref join for character arguments, with the result returned
    !! in `res` (see @ref filename_to).
    !!
    !! @ingroup group_path
    pure subroutine join_to(res, path1, path2)
        character(:), allocatable, intent(out)  :: res
        character(*), intent(in)                :: path1
        character(*), intent(in)                :: path2
        !private
        character(:), allocatable :: temp

        temp = trim(adjustl(path1))
        if (temp(len(temp):len(temp)) == separator) temp = trim(temp(:len(temp) - 1))

        res = temp // separator // trim(adjustl(path2))
    end subroutine

    !> Implementation of @ref join for character arguments.
    !!
    !! @copydetails join
    !!
    !! @ingroup group_path
    pure function join_character_string(path1, path2) result(res)
        character(*), intent(in) :: path1
        type(string), intent(in) :: path2
        character(:), allocatable :: res
        !private
        character(:), allocatable :: temp

        temp = trim(adjustl(path1))
        if (temp(len(temp):len(temp)) == separator) temp = trim(temp(:len(temp) - 1))

        res = temp // separator // trim(adjustl(path2%chars))
    end function

    !> Implementation of @ref join for character arguments.
    !!
    !! @copydetails join
    !!
    !! @ingroup group_path
    pure function join_string_character(path1, path2) result(res)
        type(string), intent(in) :: path1
        character(*), intent(in) :: path2
        character(:), allocatable :: res
        !private
        character(:), allocatable :: temp

        temp = trim(adjustl(path1%chars))
        if (temp(len(temp):len(temp)) == separator) temp = trim(temp(:len(temp) - 1))

        res = temp // separator // trim(adjustl(path2))
    end function

    !> Implementation of @ref join for character arguments.
    !!
    !! @copydetails join
    !!
    !! @ingroup group_path
    pure function join_string_string(path1, path2) result(res)
        type(string), intent(in) :: path1
        type(string), intent(in) :: path2
        character(:), allocatable :: res
        !private
        character(:), allocatable :: temp

        temp = trim(adjustl(path1%chars))
        if (temp(len(temp):len(temp)) == separator) temp = trim(temp(:len(temp) - 1))

        res = temp // separator // trim(adjustl(path2%chars))
    end function

    !! Returns the directory component of a filesystem path.
    !!
    !! This is equivalent to the "head" returned by split_path().
    !! @param[in] filepath  Path to analyse
    !! @return res          Directory component
    !!
    !! @code {.f90}
    !!    print *, dirpath('/home/user/file.txt')  ! '/home/user'
    !! @endcode
    !!
    !! @ingroup group_path
    pure function dirpath(filepath) result(res)
        character(*), intent(in) :: filepath
        character(:), allocatable :: res
        !private
        character(:), allocatable :: temp

        call split_path(filepath, res, temp)
    end function

    !! Returns the basename component of a filesystem path.
    !!
    !! This is equivalent to the "tail" returned by split_path().
    !! @param[in] filepath  Path to analyse
    !! @return res          Base name component
    !!
    !! @code{.f90}
    !!    print *, dirname('/home/user/file.txt')  ! 'file.txt'
    !! @endcode
    !!
    !! @ingroup group_path
    pure function dirname(filepath) result(res)
        character(*), intent(in) :: filepath
        character(:), allocatable :: res
        !private
        character(:), allocatable :: temp

        call split_path(filepath, temp, res)
    end function

    !> Splits a path into head (directory) and tail (basename) components.
    !! Special cases:
    !! - Empty paths return ('.','')
    !! - A file name without directory returns ('.', name)
    !! - Root directories return the root and '' ('/' or 'C:\')
    !! - Trailing separators are ignored
    !! On Windows both '/' and '\' are separators.
    !! @param[in]  filepath  Input path
    !! @param[out] head      Directory part (without trailing separator, except for a root)
    !! @param[out] tail      Base name part
    !!
    !! @code{.f90}
    !!    call split_path('inc/hdr.inc', head, tail)  ! 'inc', 'hdr.inc'
    !!    call split_path('main.F90', head, tail)     ! '.', 'main.F90'
    !!    call split_path('/file.txt', head, tail)    ! '/', 'file.txt'
    !! @endcode
    !!
    !! @ingroup group_path
    pure subroutine split_path(filepath, head, tail)
        character(*), intent(in)                :: filepath
        character(:), allocatable, intent(out)  :: head
        character(:), allocatable, intent(out)  :: tail
        !private
        character(:), allocatable :: temp
        integer :: i
#ifdef _WIN32
        character(*), parameter :: seps = '/\'
#else
        character(*), parameter :: seps = '/'
#endif

        temp = trim(adjustl(filepath))
        if (len(temp) == 0) then
            head = '.'; tail = ''
            return
        end if

        ! Remove trailing separators, but keep a root
        do while (len(temp) > 1)
            if (scan(temp(len(temp):), seps) == 0) exit
            temp = temp(:len(temp) - 1)
        end do
        if (scan(temp, seps) == 1 .and. len(temp) == 1) then
            head = temp; tail = ''
            return
        end if
        if (is_drive(temp)) then
            head = temp // separator; tail = ''
            return
        end if

        i = scan(temp, seps, back=.true.)
        if (i == 0) then
            head = '.'; tail = temp
            return
        end if

        tail = temp(i + 1:)
        head = temp(:i - 1)
        do while (len(head) > 1)
            if (scan(head(len(head):), seps) == 0) exit
            head = head(:len(head) - 1)
        end do
        if (len(head) == 0) then
            head = temp(i:i)                ! child of the root: '/file'
        else if (is_drive(head)) then
            head = head // temp(i:i)        ! child of a drive root: 'C:\file'
        end if
    contains
        pure logical function is_drive(str)
            character(*), intent(in) :: str
#ifdef _WIN32
            is_drive = len(str) == 2
            if (is_drive) is_drive = str(2:2) == ':' .and. verify(str(1:1), alphabet) == 0
#else
            is_drive = .false.
#endif
        end function
    end subroutine

    !> Returns the current working directory as a deferred-length character string.
    !! Returns an empty string if the current directory cannot be determined.
    !!
    !! @return res  Current working directory
    !! @code{.f90}
    !!    character(:), allocatable :: here
    !!    here = cwd()
    !!    print *, 'We are in: ', here
    !! @endcode
    !!
    !! @ingroup group_path
    function cwd() result(res)
        character(:), allocatable :: res

        call cwd_to(res)
    end function

    !> Same as @ref cwd, with the directory returned in `res` (see
    !! @ref filename_to).
    !!
    !! @ingroup group_path
    subroutine cwd_to(res)
        character(:), allocatable, intent(out) :: res
        !private
        character(len=1, kind=c_char) :: buf(256)
        integer :: i, n
        integer(c_size_t) :: s

        s = size(buf, kind=c_size_t)
        if (c_associated(getcwd_c(buf, s))) then
            n = findloc(buf, achar(0), 1)
            allocate(character(n - 1) :: res)
            do i = 1, n - 1
                res(i:i) = buf(i)
            end do
        else
            res = ''
        end if
    end subroutine

    !> Changes the current working directory.
    !! This is a thin wrapper around the underlying C runtime
    !! `chdir()` implementation.
    !! @param[in]  path  Directory to change to
    !! @param[out] err   Optional integer error code (0 = success, non-zero = failure)
    !! @code{.f90}
    !!    integer :: ierr
    !!    call chdir('/tmp', ierr)
    !!    if (ierr /= 0) stop 'Failed to change directory'
    !! @endcode
    !!
    !! @ingroup group_path
    subroutine chdir(path, err)
        character(*), intent(in)        :: path
        integer, optional, intent(out)  :: err
        integer :: loc_err

        loc_err = chdir_c(path // c_null_char)

        if (present(err)) err = loc_err
    end subroutine
end module
