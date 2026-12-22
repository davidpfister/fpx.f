!> @file
!! @defgroup group_fpx_compiler Compiler
!! Retrieves compiler information at run time as the compiler's name
!! and version. It uses the intrinsic
!! functions `compiler_options` and `compiler_version` from the
!! module `iso_fortran_env`
module fpx_compiler
    use, intrinsic :: iso_fortran_env, only: compiler_version, compiler_options
    use fpx_os, only: get_os_type, OS_LINUX, OS_MACOS, OS_WINDOWS
    use fpx_string, only: lowercase
    
    implicit none; private
    
    public :: get_compiler, get_compiler_to

contains

    !> Name of the compiler, for `__COMPILER__`: the compiler that runs fpx
    !! when `is_standalone` (`FC`, or the calling compiler), otherwise the
    !! compiler that built fpx.
    !! @ingroup group_fpx_compiler 
    function get_compiler(is_standalone) result(res)
        logical, intent(in) :: is_standalone
        character(:), allocatable :: res

        call get_compiler_to(res, is_standalone)
    end function

    !> Same as @ref get_compiler, with the name returned in `res`.
    !!
    !! The library calls this form: gfortran keeps the length of a
    !! deferred-length function result in a static variable of the caller,
    !! which threads running at the same time would share (GCC PR 113797).
    !! @ingroup group_fpx_compiler 
    subroutine get_compiler_to(res, is_standalone)
        character(:), allocatable, intent(out) :: res
        logical, intent(in) :: is_standalone
        !private
        integer :: ios, l
        
        if (is_standalone) then
            call get_environment_variable('FC', length=l, status = ios, trim_name = .true.)
            select case (ios)
            case(1)
                call caller_name_to(res)
            case(2)
                res = ''
            case default
                allocate(character(len=max(l, 1)) :: res)
                call get_environment_variable('FC', res, status = ios, trim_name = .true.)
                if (ios /= 0) res = ''
            end select
        else
            call compilerinfo_to(res)
        end if
    end subroutine
    
    !> Detects current compiler and prints name, vendor, and version
    !! @ingroup group_fpx_compiler
    !! @b Remarks
    !! @ingroup group_fpx_compiler 
    subroutine compilerinfo_to(res)
        character(:), allocatable, intent(out) :: res
        !private
        integer :: os
        character(:), allocatable :: version
    
        os = get_os_type()
        version = lowercase(compiler_version())
    
        if (index(version, 'gcc') > 0) then
            res = 'gfortran'
        else if (index(version, 'intel') > 0) then
            if (index(version, 'classic') > 0) then
                if (os == OS_LINUX) then
                    res = 'ifort'
                elseif (os == OS_WINDOWS) then
                    res = merge('ia32 ', 'ifort', index(version, 'IA-32') > 0)
                elseif (os == OS_MACOS) then
                    res = 'ifort'
                end if
            else
                if (os == OS_LINUX) then
                    res = 'ifx'
                elseif (os == OS_WINDOWS) then
                    res = 'ifx'
                else
                    res = 'ifx'
                end if
            end if
        else if (index(version, 'nvfortran') > 0) then
            res = 'nvhpc'
        else if (index(version, 'nag fortran') > 0) then
            res = 'nagfor'
        else if (index(version, 'flang') > 0) then
            res = 'flang'
        else if (index(version, 'ibm xl') > 0) then
            res = 'xlf90'
        else if (index(version, 'lahey/fujitsu') > 0) then
            res = 'lf90'
        else if (index(version, 'lfortran') > 0) then
            res = 'lfortran'
        end if
        if (.not. allocated(res)) res = ''
    end subroutine
    
    !> Name of the parent process when it is a known Fortran compiler (fpx
    !! run by the compiler as its preprocessor), otherwise an empty string.
    !!
    !! Only the direct parent is inspected: the process API returns the parent
    !! of the current process, so there is no walk up the process tree.
    !! @ingroup group_fpx_compiler 
    subroutine caller_name_to(res)
#ifdef _WIN32
        use fpx_process_windows, only: get_parent_pid_windows, process_name_windows
#else
        use fpx_process_posix, only: get_parent_pid_posix, process_name_posix
#endif
        character(:), allocatable, intent(out) :: res
        !private
        integer :: pid

        res = ''
#ifdef _WIN32
        pid = get_parent_pid_windows()
        if (pid > 1) call process_name_windows(res, pid)
#else
        pid = get_parent_pid_posix()
        if (pid > 1) call process_name_posix(res, pid)
#endif
        if (.not. is_compiler(res)) res = ''
    end subroutine

    !> Return a normalized executable name.
    !!
    !! The returned name is lowercase, platform-independent and stripped of
    !! common executable suffixes. Equivalent compiler executables are mapped
    !! to a canonical name.
    !!
    !! Examples:
    !! - `gfortran.exe` to `gfortran`
    !! - `ifx.exe` to `ifx`
    !! - `flang-new` to `flang`
    !! - `NVFORTRAN.EXE` to `nvfortran`
    !!
    !! @return Canonical executable name.
    !! @ingroup group_fpx_compiler 
    subroutine normalized_name_to(res, name)
        character(:), allocatable, intent(out)  :: res
        character(:), allocatable, intent(in)   :: name
        !private 
        integer :: pos
        
        if (.not. allocated(name)) then
            res = ''
            return
        end if
        pos = index(name, '.')
        
        if (pos > 0) then
            res = name(:pos-1)
        else
            res = name
        end if
        res = lowercase(res)
    end subroutine


    !> Determine whether the executable is a known Fortran compiler.
    !!
    !! The comparison is performed using the normalized executable name.
    !!
    !! @return `.true.` if the executable corresponds to a supported Fortran
    !! compiler.
    !! @ingroup group_fpx_compiler
    logical function is_compiler(name)
        character(:), allocatable, intent(in)   :: name
        !private
        character(:), allocatable       :: exe

        call normalized_name_to(exe, name)

        select case (exe)
        case ('gfortran',      &
              'caf',           &
              'ifort',         &
              'ifx',           &
              'ia32',          &
              'pgfortran',     &   
              'nvfortran',     &
              'f95',           &
              'f18',           &
              'flang-new',     &
              'flang',         &
              'lfortran',      &
              'nagfor',        &
              'xlf90',         &
              'lf95',          &
              'crayftn')

            is_compiler = .true.
        case default
            is_compiler = .false.
        end select
    end function
end module
