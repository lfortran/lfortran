module intrinsics_loc_01_mod
    use, intrinsic :: iso_c_binding, only: c_intptr_t
    implicit none

    type :: agrif_var_t
        integer :: iarray0
        real(8) :: rarray0
        logical :: larray0
        character(len=16) :: carray0
    end type

    type :: agrif_grid_t
        type(agrif_var_t), allocatable :: tabvars(:)
    end type

    type(agrif_grid_t), target :: curgrid
    integer, target :: mod_var = 123

contains

    subroutine helper_sub()
    end subroutine

    integer function find_integer(ivar) result(idx)
        integer, intent(in) :: ivar
        integer :: i
        idx = -1
        do i = 1, size(curgrid%tabvars)
            if (loc(ivar) == loc(curgrid%tabvars(i)%iarray0)) then
                idx = i
                return
            end if
        end do
    end function

    integer function find_real(rvar) result(idx)
        real(8), intent(in) :: rvar
        integer :: i
        idx = -1
        do i = 1, size(curgrid%tabvars)
            if (loc(rvar) == loc(curgrid%tabvars(i)%rarray0)) then
                idx = i
                return
            end if
        end do
    end function

    integer function find_logical(lvar) result(idx)
        logical, intent(in) :: lvar
        integer :: i
        idx = -1
        do i = 1, size(curgrid%tabvars)
            if (loc(lvar) == loc(curgrid%tabvars(i)%larray0)) then
                idx = i
                return
            end if
        end do
    end function

    integer function find_character(cvar) result(idx)
        character(len=*), intent(in) :: cvar
        integer :: i
        idx = -1
        do i = 1, size(curgrid%tabvars)
            if (loc(cvar) == loc(curgrid%tabvars(i)%carray0)) then
                idx = i
                return
            end if
        end do
    end function

    subroutine check_scalar_dummy(x, expected)
        integer, intent(in) :: x
        integer(c_intptr_t), intent(in) :: expected
        if (loc(x) /= expected) error stop 101
    end subroutine

    subroutine check_char_dummy(c, expected)
        character(len=*), intent(in) :: c
        integer(c_intptr_t), intent(in) :: expected
        if (loc(c) /= expected) error stop 102
    end subroutine

    subroutine check_assumed_shape(a, expected)
        integer, intent(in) :: a(:)
        integer(c_intptr_t), intent(in) :: expected
        if (loc(a) /= expected) error stop 103
        if (loc(a(1)) /= expected) error stop 104
    end subroutine

    subroutine check_explicit_shape(a, n, expected)
        integer, intent(in) :: n
        integer, intent(in) :: a(n)
        integer(c_intptr_t), intent(in) :: expected
        if (loc(a) /= expected) error stop 105
        if (loc(a(1)) /= expected) error stop 106
    end subroutine

    subroutine check_assumed_size(a, expected)
        integer, intent(in) :: a(*)
        integer(c_intptr_t), intent(in) :: expected
        if (loc(a) /= expected) error stop 107
        if (loc(a(1)) /= expected) error stop 108
    end subroutine

    subroutine check_class_dummy(p, expected)
        class(agrif_var_t), intent(in) :: p
        integer(c_intptr_t), intent(in) :: expected
        if (loc(p) /= expected) error stop 109
    end subroutine

    subroutine check_unlimited_poly_dummy(p, expected)
        class(*), intent(in) :: p
        integer(c_intptr_t), intent(in) :: expected
        if (loc(p) /= expected) error stop 110
    end subroutine

end module intrinsics_loc_01_mod

program intrinsics_loc_01
    use, intrinsic :: iso_c_binding, only: c_intptr_t, c_loc, c_f_pointer, c_ptr, c_associated
    use intrinsics_loc_01_mod
    implicit none

    integer, target :: x, arr(6), mat(3, 4)
    integer, save :: saved_var = 7
    real(8) :: r
    logical :: l
    complex(8) :: z
    character(len=8), target :: s
    character(len=:), allocatable, target :: sa
    character(len=8), pointer :: sp
    character(len=8), target :: sarr(3)
    character(len=8), allocatable, target :: sa_arr(:)
    character(len=8), pointer :: sp_arr(:)
    integer, pointer :: ip, parr(:), q_sec(:)
    integer, allocatable, target :: ia, aarr(:)
    type(agrif_var_t), target :: st
    type(c_ptr) :: cp
    integer(c_intptr_t) :: a1, a2, elem_bytes
    integer :: i

    ! Return kind matches pointer size (c_intptr_t)
    if (kind(loc(x)) /= c_intptr_t) error stop 1

    ! Scalar identity and integer(c_intptr_t) assignment
    x = 42
    r = 3.5d0
    l = .true.
    z = (1.0d0, 2.0d0)
    a1 = loc(x)
    a2 = loc(x)
    if (a1 == 0_c_intptr_t) error stop 2
    if (a1 /= a2) error stop 3
    if (loc(r) /= loc(r)) error stop 4
    if (loc(l) /= loc(l)) error stop 5
    if (loc(z) /= loc(z)) error stop 6
    if (loc(saved_var) /= loc(saved_var)) error stop 7
    if (loc(mod_var) /= loc(mod_var)) error stop 8
    if (loc(x) == loc(mod_var)) error stop 9

    ! Dummy argument receives actual's address
    call check_scalar_dummy(x, loc(x))
    call check_scalar_dummy(mod_var, loc(mod_var))

    ! NEMO AGRIF pattern: LOC(dummy) == LOC(struct%comp) in a loop
    allocate(curgrid%tabvars(4))
    do i = 1, 4
        curgrid%tabvars(i)%iarray0 = i * 10
        curgrid%tabvars(i)%rarray0 = real(i, 8)
        curgrid%tabvars(i)%larray0 = (mod(i, 2) == 0)
        curgrid%tabvars(i)%carray0 = "grid_var"
    end do
    if (find_integer(curgrid%tabvars(3)%iarray0) /= 3) error stop 10
    if (find_real(curgrid%tabvars(2)%rarray0) /= 2) error stop 11
    if (find_logical(curgrid%tabvars(4)%larray0) /= 4) error stop 12
    if (find_character(curgrid%tabvars(1)%carray0) /= 1) error stop 13

    ! Repeated LOC inside a loop (verifies no stack overflow / per-iteration alloca)
    a1 = loc(x)
    do i = 1, 100000
        if (loc(x) /= a1) error stop 14
    end do

    ! Character variables, dummies, pointers, allocatables, arrays, substrings
    s = "abcdefgh"
    sa = "12345678"
    sp => s
    if (loc(s) /= loc(s)) error stop 15
    if (loc(sp) /= loc(s)) error stop 16
    if (loc(sa) /= loc(sa)) error stop 17
    call check_char_dummy(s, loc(s))
    call check_char_dummy(sa, loc(sa))
    call check_char_dummy(sp, loc(s))
    call check_char_dummy(curgrid%tabvars(2)%carray0, loc(curgrid%tabvars(2)%carray0))
    if (loc(s(3:5)) - loc(s) /= 2_c_intptr_t) error stop 18

    sarr = ["aaa     ", "bbb     ", "ccc     "]
    if (loc(sarr) /= loc(sarr(1))) error stop 19
    if (loc(sarr(3)) - loc(sarr(1)) /= 16_c_intptr_t) error stop 20
    if (loc(sarr(2:3)) /= loc(sarr(2))) error stop 36
    if (.not. c_associated(c_loc(sarr(2:3)), c_loc(sarr(2)))) error stop 37
    allocate(sa_arr(3))
    sa_arr = ["xxx     ", "yyy     ", "zzz     "]
    sp_arr => sa_arr
    if (loc(sa_arr) /= loc(sa_arr(1))) error stop 21
    if (loc(sp_arr) /= loc(sa_arr)) error stop 22
    if (.not. c_associated(c_loc(sp_arr), c_loc(sa_arr(1)))) error stop 38

    ! Arrays: fixed-size, allocatable, pointer, dummies, elements, sections
    arr = [1, 2, 3, 4, 5, 6]
    elem_bytes = int(storage_size(arr(1)) / 8, c_intptr_t)
    if (loc(arr) /= loc(arr(1))) error stop 23
    if (loc(arr(4)) - loc(arr(2)) /= 2_c_intptr_t * elem_bytes) error stop 24
    if (loc(arr(2:4)) /= loc(arr(2))) error stop 25
    cp = c_loc(arr(2:4))
    if (.not. c_associated(cp, c_loc(arr(2)))) error stop 39
    call c_f_pointer(cp, q_sec, [3])
    q_sec(1) = 77
    if (arr(2) /= 77) error stop 40
    arr(2) = 2

    mat = 0
    if (loc(mat(2:3, 2)) /= loc(mat(2, 2))) error stop 26

    call check_assumed_shape(arr, loc(arr))
    call check_assumed_shape(arr(2:5), loc(arr(2)))
    call check_explicit_shape(arr, 6, loc(arr))
    call check_assumed_size(arr, loc(arr))

    allocate(aarr(5))
    aarr = [10, 20, 30, 40, 50]
    if (loc(aarr) /= loc(aarr(1))) error stop 27
    if (loc(aarr(5)) - loc(aarr(1)) /= 4_c_intptr_t * elem_bytes) error stop 28
    if (loc(aarr(3:5)) /= loc(aarr(3))) error stop 29

    parr => arr
    if (loc(parr) /= loc(arr)) error stop 30
    if (loc(parr(3)) /= loc(arr(3))) error stop 31

    ! Scalar pointer and scalar allocatable
    ip => x
    if (loc(ip) /= loc(x)) error stop 32

    allocate(ia)
    ia = 99
    call check_scalar_dummy(ia, loc(ia))
    ip => ia
    if (loc(ip) /= loc(ia)) error stop 33
    cp = c_loc(ia)
    call c_f_pointer(cp, ip)
    if (ip /= 99) error stop 41

    ! Derived type and polymorphic dummies
    st%iarray0 = 1
    st%carray0 = "struct_c"
    if (loc(st) /= loc(st)) error stop 34
    call check_class_dummy(st, loc(st))
    call check_unlimited_poly_dummy(st, loc(st))

    ! Procedure address
    if (loc(helper_sub) == 0_c_intptr_t) error stop 35

    print *, "PASS"
end program intrinsics_loc_01
