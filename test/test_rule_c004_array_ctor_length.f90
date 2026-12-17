program test_rule_c004_array_ctor_length
    ! C004: character array constructor whose elements may differ in length
    ! from its type-spec (GCC PR85547).
    use fluff_diagnostics, only: diagnostic_t
    use fluff_linter, only: create_linter_engine, linter_engine_t
    use test_support, only: make_temp_fortran_path, write_text_file, &
        delete_file_if_exists, assert_has_diagnostic_code, lint_file_checked
    implicit none

    print *, "Testing C004: character array constructor length..."

    call check("literals with constant length", &
        '    print *, [character(len=8) :: "ab", "cde"]', .false.)
    call check("variable of the same declared length", &
        '    print *, [character(len=3) :: sh, sh]', .false.)
    call check("literals with a named constant length", &
        '    print *, [character(len=nl) :: "ab", "cde"]', .false.)
    call check("deferred-length element", &
        '    print *, [character(len=8) :: dfr]', .true.)
    call check("shorter element", &
        '    print *, [character(8) :: sh, "q"]', .true.)
    call check("non-constant type-spec length", &
        '    print *, [character(len=n) :: "ab", "cde"]', .true.)
    call check("function result element", &
        '    print *, [character(len=8) :: trim(sh)]', .true.)

    print *, "[OK] All C004 tests passed!"

contains

    subroutine check(label, statement, expected)
        character(len=*), intent(in) :: label, statement
        logical, intent(in) :: expected

        type(linter_engine_t) :: linter
        type(diagnostic_t), allocatable :: diagnostics(:)
        character(len=:), allocatable :: test_code, tmpfile

        test_code = "program test"//new_line('a')// &
            "    implicit none"//new_line('a')// &
            "    character(len=:), allocatable :: dfr"//new_line('a')// &
            "    character(len=3) :: sh"//new_line('a')// &
            "    integer :: n"//new_line('a')// &
            "    integer, parameter :: nl = 8"//new_line('a')// &
            "    n = 8"//new_line('a')// &
            '    sh = "abc"'//new_line('a')// &
            '    dfr = "xyz"'//new_line('a')// &
            statement//new_line('a')// &
            "end program test"

        call make_temp_fortran_path("fluff_test_c004", tmpfile)
        linter = create_linter_engine()
        call write_text_file(tmpfile, test_code)
        call lint_file_checked(linter, tmpfile, diagnostics)
        call assert_has_diagnostic_code(diagnostics, "C004", expected, &
            "C004: "//label)
        call delete_file_if_exists(tmpfile)

        print *, "[OK] ", label
    end subroutine check

end program test_rule_c004_array_ctor_length
