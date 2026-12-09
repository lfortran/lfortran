! Test CONTIGUOUS statement before type declarations (module, subroutine,
! function, interface, block, with DIMENSION) and issue #2979 scenarios
! (assumed-shape/rank type(*) contiguous dummy with BIND(C) derived type
! strided section, matmul with contiguous dummies, pointer bounds remapping,
! optional contiguous dummy).
module contig_stmt_02_m
    use iso_c_binding, only: c_int, c_ptr, c_loc, c_f_pointer
    implicit none

    ! Pending CONTIGUOUS statement before type declaration at module scope.
    ! Also ensure a derived-type component with the same name is unaffected.
    contiguous :: mod_p

    type, bind(c) :: point
        integer(c_int) :: x
        integer(c_int) :: y
    end type point

    type :: holder
        real, pointer :: mod_p(:) => null()
    end type holder

    real, pointer :: mod_p(:)

    interface
        subroutine ext_contig_sub(a)
            contiguous :: a
            real, intent(inout) :: a(:)
        end subroutine ext_contig_sub
    end interface

contains

    ! CONTIGUOUS statement before and after declarations (with and without ::)
    subroutine sub_stmt_order(a, b)
        contiguous :: a
        real, intent(in) :: a(:)
        real, intent(out) :: b(:)
        contiguous b
        if (.not. is_contiguous(a)) error stop 1
        if (.not. is_contiguous(b)) error stop 2
        b = a * 2.0
    end subroutine sub_stmt_order

    ! Multiple entities in one CONTIGUOUS statement before declarations (mixed case)
    subroutine sub_multi_contig(a, b)
        CONTIGUOUS :: A, B
        real, intent(in) :: a(:)
        real, intent(inout) :: b(:)
        if (.not. is_contiguous(a)) error stop 3
        if (.not. is_contiguous(b)) error stop 301
        b = b + a
    end subroutine sub_multi_contig

    ! Function dummy and pointer result with CONTIGUOUS before declarations
    function func_contig_res(a) result(r)
        contiguous :: a, r
        real, intent(in) :: a(:)
        real, pointer :: r(:)
        real, target, save :: buf(3)
        if (.not. is_contiguous(a)) error stop 4
        buf = a * 3.0
        r => buf
    end function func_contig_res

    ! Issue #2979: type(*), intent(inout), target, contiguous assumed-shape dummy
    subroutine verify_section(a)
        type(*), intent(inout), target, contiguous :: a(:,:)
        type(point), pointer :: flat_view(:)
        type(c_ptr) :: ptr
        integer :: total_elements, i

        if (rank(a) /= 2) error stop 5
        if (.not. is_contiguous(a)) error stop 6
        total_elements = size(a)
        if (total_elements /= 4) error stop 7

        ptr = c_loc(a)
        call c_f_pointer(ptr, flat_view, [total_elements])

        if (flat_view(1)%x /= 1 .or. flat_view(1)%y /= 1) error stop 8
        if (flat_view(2)%x /= 3 .or. flat_view(2)%y /= 1) error stop 9
        if (flat_view(3)%x /= 1 .or. flat_view(3)%y /= 3) error stop 10
        if (flat_view(4)%x /= 3 .or. flat_view(4)%y /= 3) error stop 11

        do i = 1, total_elements
            flat_view(i)%x = flat_view(i)%x * 10
            flat_view(i)%y = flat_view(i)%y * 10
        end do
    end subroutine verify_section

    ! Issue #2979 variant: assumed-rank type(*), contiguous dummy
    subroutine verify_rank(a)
        type(*), intent(inout), target, contiguous :: a(..)
        type(point), pointer :: flat_view(:)
        integer :: i

        if (rank(a) /= 2) error stop 12
        if (.not. is_contiguous(a)) error stop 13
        if (size(a) /= 4) error stop 14

        call c_f_pointer(c_loc(a), flat_view, [4])
        do i = 1, 4
            flat_view(i)%x = flat_view(i)%x + 1
            flat_view(i)%y = flat_view(i)%y + 2
        end do
    end subroutine verify_rank

    ! Issue #2979: matmul with contiguous 2D dummies
    subroutine matmul_contig(a, b, c)
        real, dimension(:,:), intent(in), contiguous :: a
        real, dimension(:,:), intent(in), contiguous :: b
        real, dimension(:,:), intent(out), contiguous :: c
        if (.not. is_contiguous(a)) error stop 15
        if (.not. is_contiguous(b)) error stop 16
        if (.not. is_contiguous(c)) error stop 17
        c = matmul(a, b)
    end subroutine matmul_contig

    ! Pointer bounds remapping on a 2D contiguous assumed-shape dummy
    subroutine remap_2d(a)
        real, target, contiguous, intent(inout) :: a(:,:)
        real, pointer :: flat(:)
        if (.not. is_contiguous(a)) error stop 18
        flat(1:size(a)) => a
        flat = flat * 10.0
    end subroutine remap_2d

    ! Optional contiguous dummy
    subroutine opt_contig(a)
        real, contiguous, optional, intent(inout) :: a(:)
        if (present(a)) then
            if (.not. is_contiguous(a)) error stop 19
            a = a * 2.0
        end if
    end subroutine opt_contig

end module contig_stmt_02_m

subroutine ext_contig_sub(a)
    contiguous :: a
    real, intent(inout) :: a(:)
    if (.not. is_contiguous(a)) error stop 20
    a = a + 1.0
end subroutine ext_contig_sub

program contig_stmt_02
    use contig_stmt_02_m
    implicit none

    real, target :: x(6), y(6)
    real, pointer :: q(:)
    type(holder) :: h
    type(point) :: grid(4, 4)
    real :: ma(4, 4), mb(4, 4), mc(4, 4), g(4, 4)
    integer :: r, c

    ! 1. Module-scope CONTIGUOUS pointer before declaration & holder%mod_p
    x = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    mod_p => x(2:4)
    if (.not. is_contiguous(mod_p)) error stop 21
    if (any(mod_p /= [2.0, 3.0, 4.0])) error stop 22
    h%mod_p => x(1::2)
    if (any(h%mod_p /= [1.0, 3.0, 5.0])) error stop 23

    ! 2. CONTIGUOUS before/after declaration in subroutine
    y = 0.0
    call sub_stmt_order(x(1::2), y(2::2))
    if (any(y /= [0.0, 2.0, 0.0, 6.0, 0.0, 10.0])) error stop 24

    ! 3. Multiple entities in one CONTIGUOUS statement before declarations
    x = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    y = [10.0, 20.0, 30.0, 40.0, 50.0, 60.0]
    call sub_multi_contig(x(1::2), y(2::2))
    if (any(y /= [10.0, 21.0, 30.0, 43.0, 50.0, 65.0])) error stop 25

    ! 4. External subroutine with CONTIGUOUS before declaration in interface
    x = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    call ext_contig_sub(x(1::2))
    if (any(x /= [2.0, 2.0, 4.0, 4.0, 6.0, 6.0])) error stop 26

    ! 5. Function dummy and pointer result with CONTIGUOUS before declaration
    q => func_contig_res(x(2::2))
    if (.not. is_contiguous(q)) error stop 27
    if (any(q /= [6.0, 12.0, 18.0])) error stop 28

    ! 6. CONTIGUOUS statement before declaration inside BLOCK
    block
        contiguous :: bp
        real, pointer :: bp(:)
        bp => x(3:5)
        if (.not. is_contiguous(bp)) error stop 29
        if (any(bp /= [4.0, 4.0, 6.0])) error stop 30
    end block

    ! 7. Issue #2979: type(*), target, contiguous assumed-shape with BIND(C) derived type
    do c = 1, 4
        do r = 1, 4
            grid(r, c) = point(r, c)
        end do
    end do
    call verify_section(grid(1:4:2, 1:4:2))
    if (grid(1, 1)%x /= 10 .or. grid(1, 1)%y /= 10) error stop 31
    if (grid(3, 1)%x /= 30 .or. grid(3, 1)%y /= 10) error stop 32
    if (grid(1, 3)%x /= 10 .or. grid(1, 3)%y /= 30) error stop 33
    if (grid(3, 3)%x /= 30 .or. grid(3, 3)%y /= 30) error stop 34
    if (grid(2, 2)%x /= 2 .or. grid(2, 2)%y /= 2) error stop 35

    ! 8. Assumed-rank type(*), target, contiguous with BIND(C) derived type
    call verify_rank(grid(1:4:2, 1:4:2))
    if (grid(1, 1)%x /= 11 .or. grid(1, 1)%y /= 12) error stop 36
    if (grid(3, 3)%x /= 31 .or. grid(3, 3)%y /= 32) error stop 37
    if (grid(2, 2)%x /= 2 .or. grid(2, 2)%y /= 2) error stop 38

    ! 9. Issue #2979: matmul with contiguous dummies on strided slices
    ma = 1.0
    mb = 2.0
    mc = 0.0
    call matmul_contig(ma(1:4:2, 1:4:2), mb(1:4:2, 1:4:2), mc(1:4:2, 1:4:2))
    if (any(abs(mc(1:4:2, 1:4:2) - 4.0) > 1e-6)) error stop 39
    if (any(mc(2:4:2, :) /= 0.0)) error stop 40

    ! 10. Pointer bounds remapping on 2D contiguous assumed-shape dummy
    do c = 1, 4
        do r = 1, 4
            g(r, c) = real(r + 10 * c)
        end do
    end do
    call remap_2d(g(1:4:2, 1:4:2))
    if (abs(g(1, 1) - 110.0) > 1e-5) error stop 41
    if (abs(g(3, 3) - 330.0) > 1e-5) error stop 42
    if (abs(g(2, 2) - 22.0) > 1e-5) error stop 43

    ! 11. Optional contiguous dummy (absent and present)
    x = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    call opt_contig()
    call opt_contig(x(2::2))
    if (any(x /= [1.0, 4.0, 3.0, 8.0, 5.0, 12.0])) error stop 44

    print *, "ok"
end program contig_stmt_02
