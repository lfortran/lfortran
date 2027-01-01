! The compiler copies an object of a type with a FINAL procedure through a
! temporary object. Zeroing that temporary must not take time at compile time
! that depends on the size of the components (#21694).
module copy_final_large_01_mod
    implicit none
    integer, parameter :: n = 300
    integer :: finalized = 0

    type :: node
        integer, allocatable :: idx(:)
        real(8) :: table(n, n)
        character(5) :: label
    contains
        final :: clean
    end type

contains

    subroutine clean(x)
        type(node), intent(inout) :: x
        if (allocated(x%idx)) then
            finalized = finalized + 1
            deallocate(x%idx)
        end if
    end subroutine

end module

program copy_final_large_01
    use copy_final_large_01_mod
    implicit none
    type(node), allocatable :: a, b
    integer :: i

    allocate(a, b)
    allocate(a%idx(3))
    a%idx = [5, 6, 7]
    a%label = "first"
    do i = 1, n
        a%table(:, i) = i
    end do
    allocate(b%idx(1))
    b%idx = -1
    b%label = "other"
    b%table = 0

    b = a
    if (finalized /= 1) error stop 1
    if (size(b%idx) /= 3) error stop 2
    if (any(b%idx /= [5, 6, 7])) error stop 3
    if (b%label /= "first") error stop 4
    if (any(b%table(1, :) /= [(real(i, 8), i=1, n)])) error stop 5
    if (any(b%table /= a%table)) error stop 6

    ! The copy is independent of the original
    a%idx(2) = 60
    a%table(4, 4) = 0
    if (b%idx(2) /= 6 .or. b%table(4, 4) /= 4) error stop 7
    deallocate(a, b)
    if (finalized /= 3) error stop 8
    print *, "ok"
end program
