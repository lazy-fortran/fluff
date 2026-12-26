program test_directory_check
    ! Test directory argument support for check command (issue #207)
    use fluff_cli, only: expand_file_arguments
    implicit none

    logical :: all_passed

    print *, "Testing directory argument support (issue #207)..."

    all_passed = .true.

    call test_expand_file_arguments(all_passed)

    if (all_passed) then
        print *, "[OK] All directory check tests passed!"
    else
        error stop "Some directory check tests failed"
    end if

contains

    subroutine test_expand_file_arguments(all_passed)
        logical, intent(inout) :: all_passed
        character(len=:), allocatable :: input_files(:), expanded(:)

        call setup_test_directory()

        allocate (character(len=100) :: input_files(1))
        input_files(1) = "/tmp/fluff_test_dir_207"

        call expand_file_arguments(input_files, expanded)

        if (.not. allocated(expanded)) then
            print *, "[FAIL] expand_file_arguments should return files"
            all_passed = .false.
            call cleanup_test_directory()
            return
        end if

        if (size(expanded) /= 3) then
            print *, "[FAIL] Expected 3 Fortran files, got ", size(expanded)
            all_passed = .false.
        else
            print *, "[OK] Found ", size(expanded), " Fortran files in test directory"
        end if
        if (.not. any(expanded == "/tmp/fluff_test_dir_207/subdir/test3.f90")) then
            print *, "[FAIL] The file in the inner folder is missing"
            all_passed = .false.
        end if

        call cleanup_test_directory()

    end subroutine test_expand_file_arguments

    subroutine setup_test_directory()
        call execute_command_line("mkdir -p /tmp/fluff_test_dir_207/subdir", wait=.true.)
        call execute_command_line("echo 'program test1' > /tmp/fluff_test_dir_207/test1.f90", &
            wait=.true.)
        call execute_command_line("echo 'program test2' > /tmp/fluff_test_dir_207/test2.F90", &
            wait=.true.)
        call execute_command_line("echo 'program test3' > /tmp/fluff_test_dir_207/subdir/test3.f90", &
            wait=.true.)
        call execute_command_line("echo 'not fortran' > /tmp/fluff_test_dir_207/readme.txt", &
            wait=.true.)
    end subroutine setup_test_directory

    subroutine cleanup_test_directory()
        call execute_command_line("rm -rf /tmp/fluff_test_dir_207", wait=.true.)
    end subroutine cleanup_test_directory

end program test_directory_check
