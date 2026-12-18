module fluff_rule_c004
    ! C004: a character array constructor with a type-spec, such as
    ! [character(len=n) :: s], whose elements may differ in length from the
    ! type-spec. gfortran up to 16 gives such a constructor the length of its
    ! first element when it becomes a temporary, for example as an actual
    ! argument, and then writes past that temporary (GCC PR85547).
    use fluff_ast, only: fluff_ast_context_t
    use fluff_diagnostics, only: diagnostic_t, create_diagnostic, SEVERITY_WARNING
    use fluff_rule_diagnostic_utils, only: push_diagnostic, to_lower_ascii
    use fluff_rule_file_context, only: current_filename
    use fortfront_ast, only: array_literal_node, declaration_node, identifier_node, &
        literal_node
    implicit none
    private

    public :: check_c004_array_ctor_length

contains

    subroutine check_c004_array_ctor_length(ctx, node_index, violations)
        type(fluff_ast_context_t), intent(in) :: ctx
        integer, intent(in) :: node_index
        type(diagnostic_t), allocatable, intent(out) :: violations(:)

        type(diagnostic_t), allocatable :: tmp(:)
        character(len=:), allocatable :: length
        integer :: i, violation_count

        allocate (tmp(16))
        violation_count = 0

        do i = 1, ctx%arena%size
            if (.not. allocated(ctx%arena%entries(i)%node)) cycle
            select type (n => ctx%arena%entries(i)%node)
            type is (array_literal_node)
                if (.not. allocated(n%type_spec)) cycle
                if (.not. typespec_length(n%type_spec, length)) cycle
                if (elements_fit(ctx, i, n, length)) cycle
                call push_diagnostic(tmp, violation_count, create_diagnostic( &
                    code="C004", &
                    message="Elements of [character(len="//length// &
                    ") :: ...] may differ in length from the type-spec; "// &
                    "gfortran <= 16 then gives the constructor the wrong "// &
                    "length (GCC PR85547). Assign it to a character(len="// &
                    length//") array first.", &
                    file_path=current_filename, &
                    location=ctx%get_node_location(i), &
                    severity=SEVERITY_WARNING))
            end select
        end do

        allocate (violations(violation_count))
        if (violation_count > 0) violations = tmp(1:violation_count)
    end subroutine check_c004_array_ctor_length

    ! Extract the length from a character type-spec such as "character(len=8)",
    ! "character(8)", "character(len=n,kind=ck)" or "character*8".
    logical function typespec_length(spec, length) result(found)
        character(len=*), intent(in) :: spec
        character(len=:), allocatable, intent(out) :: length

        character(len=:), allocatable :: s, inner
        integer :: comma

        found = .false.
        length = ""
        s = to_lower_ascii(remove_blanks(spec))
        if (index(s, "character") /= 1) return
        s = s(len("character") + 1:)
        if (len(s) == 0) then
            length = "1"
        else if (s(1:1) == "*") then
            length = s(2:)
            if (len(length) > 2) then
                if (length(1:1) == "(" .and. length(len(length):) == ")") &
                    length = length(2:len(length) - 1)
            end if
        else if (s(1:1) == "(" .and. s(len(s):) == ")") then
            inner = s(2:len(s) - 1)
            comma = index(inner, ",")
            if (index(inner, "len=") > 0) then
                length = inner(index(inner, "len=") + 4:)
                comma = index(length, ",")
                if (comma > 0) length = length(1:comma - 1)
            else if (index(inner, "kind=") == 1) then
                length = "1"
            else if (comma > 0) then
                length = inner(1:comma - 1)
            else
                length = inner
            end if
        else
            return
        end if
        found = len(length) > 0
    end function typespec_length

    ! True if every element of the constructor provably has the type-spec
    ! length: the length is an integer literal or a named integer constant
    ! declared in the file, and each element is a string literal or a
    ! variable declared with that same length.
    recursive logical function elements_fit(ctx, ctor_index, ctor, length) &
        result(fit)
        type(fluff_ast_context_t), intent(in) :: ctx
        integer, intent(in) :: ctor_index
        type(array_literal_node), intent(in) :: ctor
        character(len=*), intent(in) :: length

        integer :: k, e

        fit = .false.
        if (.not. is_constant_length(ctx, ctor_index, length)) return
        if (.not. allocated(ctor%element_indices)) then
            fit = .true.
            return
        end if
        do k = 1, size(ctor%element_indices)
            e = ctor%element_indices(k)
            if (e <= 0) return
            if (.not. allocated(ctx%arena%entries(e)%node)) return
            select type (el => ctx%arena%entries(e)%node)
            type is (literal_node)
                if (.not. is_string_literal(el)) return
            type is (identifier_node)
                if (.not. allocated(el%name)) return
                if (declared_length(ctx, ctor_index, el%name) /= length) return
            type is (array_literal_node)
                if (allocated(el%type_spec)) return
                if (.not. elements_fit(ctx, ctor_index, el, length)) return
            class default
                return
            end select
        end do
        fit = .true.
    end function elements_fit

    logical function is_string_literal(lit) result(is_str)
        type(literal_node), intent(in) :: lit

        is_str = .false.
        if (allocated(lit%literal_type)) then
            is_str = to_lower_ascii(trim(lit%literal_type)) == "character"
        end if
        if (.not. is_str .and. allocated(lit%value)) then
            if (len(lit%value) > 0) is_str = lit%value(1:1) == '"' .or. &
                lit%value(1:1) == "'"
        end if
    end function is_string_literal

    ! Declared character length of NAME in the nearest preceding declaration,
    ! ":" for deferred, "*" for assumed and "" if unknown or not character.
    function declared_length(ctx, before, name) result(length)
        type(fluff_ast_context_t), intent(in) :: ctx
        integer, intent(in) :: before
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: length

        character(len=:), allocatable :: lname
        integer :: i

        length = ""
        lname = to_lower_ascii(trim(name))
        do i = min(before, ctx%arena%size), 1, -1
            if (.not. allocated(ctx%arena%entries(i)%node)) cycle
            select type (d => ctx%arena%entries(i)%node)
            type is (declaration_node)
                if (.not. declares(d, lname)) cycle
                if (.not. allocated(d%type_name)) return
                if (index(to_lower_ascii(trim(d%type_name)), "character") /= 1) &
                    return
                if (d%has_character_length .and. &
                    allocated(d%character_length_expr)) then
                    length = to_lower_ascii(remove_blanks( &
                        d%character_length_expr))
                    if (index(length, "len=") == 1) length = length(5:)
                else
                    length = "1"
                end if
                return
            end select
        end do
    end function declared_length

    logical function is_constant_length(ctx, before, length) result(is_const)
        type(fluff_ast_context_t), intent(in) :: ctx
        integer, intent(in) :: before
        character(len=*), intent(in) :: length

        integer :: i

        is_const = is_integer_literal(length)
        if (is_const) return
        do i = min(before, ctx%arena%size), 1, -1
            if (.not. allocated(ctx%arena%entries(i)%node)) cycle
            select type (d => ctx%arena%entries(i)%node)
            type is (declaration_node)
                if (.not. declares(d, length)) cycle
                if (.not. allocated(d%type_name)) return
                is_const = d%is_parameter .and. &
                    index(to_lower_ascii(trim(d%type_name)), "integer") == 1
                return
            end select
        end do
    end function is_constant_length

    logical function declares(d, lname) result(found)
        type(declaration_node), intent(in) :: d
        character(len=*), intent(in) :: lname
        integer :: j

        found = .false.
        if (d%is_multi_declaration .and. allocated(d%var_names)) then
            do j = 1, size(d%var_names)
                if (to_lower_ascii(trim(d%var_names(j))) == lname) then
                    found = .true.
                    return
                end if
            end do
        else if (allocated(d%var_name)) then
            found = to_lower_ascii(trim(d%var_name)) == lname
        end if
    end function declares

    pure logical function is_integer_literal(s) result(is_int)
        character(len=*), intent(in) :: s
        is_int = len(s) > 0 .and. verify(s, "0123456789") == 0
    end function is_integer_literal

    pure function remove_blanks(s) result(out)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: out
        integer :: i

        out = ""
        do i = 1, len(s)
            if (s(i:i) /= " ") out = out//s(i:i)
        end do
    end function remove_blanks

end module fluff_rule_c004
