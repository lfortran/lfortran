program derived_types_array_section_member_01
    implicit none

    type :: sub_t
        integer :: z
        integer, allocatable :: buf(:)
    end type

    type :: big_t
        integer :: x
        integer :: b(2)
        character(len=4) :: s
        type(sub_t) :: sub
        integer, allocatable :: a(:)
    end type

    type(big_t) :: arr(4)
    type(big_t), allocatable :: darr(:)
    type(big_t) :: arr2d(2, 3)
    integer :: y(4), y2(2), y3(3), y2d(2, 3)
    character(len=4) :: cs(3)
    integer :: idx(3)
    integer :: m, n, i, j

    n = 3
    do i = 1, 4
        arr(i)%x = i * 10
        arr(i)%b = [i, i + 100]
        arr(i)%sub%z = i * 100
        allocate(arr(i)%a(2))
        arr(i)%a = [i, -i]
    end do
    arr(1)%s = "abcd"
    arr(2)%s = "efgh"
    arr(3)%s = "ijkl"
    arr(4)%s = "mnop"

    ! 1. Full section
    y(:) = arr(:)%x
    if (any(y /= [10, 20, 30, 40])) error stop 1

    ! 2. Sub-section 1:n
    y3(:) = arr(1:n)%x
    if (any(y3 /= [10, 20, 30])) error stop 2

    ! 3. Strided section 1:n:2
    y2(:) = arr(1:n:2)%x
    if (any(y2 /= [10, 30])) error stop 3

    ! 4. Reduction maxval(arr(1:n)%x) and size(arr(1:n))
    m = maxval(arr(1:n)%x)
    if (m /= 30) error stop 4
    if (size(arr(1:n)) /= 3) error stop 5

    ! 5. Nested struct member arr(:)%sub%z
    y(:) = arr(:)%sub%z
    if (any(y /= [100, 200, 300, 400])) error stop 6

    ! 6. Elementwise binary op on section members
    y(:) = arr(:)%x + arr(:)%sub%z
    if (any(y /= [110, 220, 330, 440])) error stop 7

    ! 7. Element of array component arr(1:n)%b(2)
    y3(:) = arr(1:n)%b(2)
    if (any(y3 /= [101, 102, 103])) error stop 8

    ! 8. Character component
    cs(:) = arr(1:n)%s
    if (cs(1) /= "abcd" .or. cs(2) /= "efgh" .or. cs(3) /= "ijkl") error stop 9

    ! 9. Passing arr(1:n)%x as argument
    call check_arg(arr(1:n)%x, [10, 20, 30])

    ! 10. Assumed-shape dummy derived-type array
    call check_dummy(arr, [10, 20, 30, 40])

    ! 11. Allocatable derived-type array
    allocate(darr(4))
    do i = 1, 4
        darr(i)%x = i * 5
    end do
    y(:) = darr(:)%x
    if (any(y /= [5, 10, 15, 20])) error stop 11
    deallocate(darr)

    ! 12. 2D derived-type array section
    do j = 1, 3
        do i = 1, 2
            arr2d(i, j)%x = i * 10 + j
        end do
    end do
    y2d(:, :) = arr2d(:, :)%x
    if (y2d(1, 1) /= 11 .or. y2d(2, 1) /= 21 .or. &
        y2d(1, 2) /= 12 .or. y2d(2, 2) /= 22 .or. &
        y2d(1, 3) /= 13 .or. y2d(2, 3) /= 23) error stop 12

    ! 13. WHERE with section member
    y(:) = 0
    where (arr(:)%x > 15)
        y(:) = arr(:)%x
    end where
    if (any(y /= [0, 20, 30, 40])) error stop 13

    ! 14. Vector subscript
    idx = [4, 2, 1]
    y3(:) = arr(idx)%x
    if (any(y3 /= [40, 20, 10])) error stop 14

    ! 15. Aliasing: section LHS = overlapping section RHS
    arr(2:3)%x = arr(1:2)%x
    if (any(arr%x /= [10, 10, 20, 40])) error stop 15

    ! 16. Aliasing: section LHS = overlapping section RHS in BinOp
    arr(1:3)%x = arr(2:4)%x + 1
    if (any(arr%x /= [11, 21, 41, 40])) error stop 16

    ! 17. Aliasing: whole-array LHS = reversed section RHS
    arr%x = arr(4:1:-1)%x
    if (any(arr%x /= [40, 41, 21, 11])) error stop 17

    ! 18. Aliasing: whole-array LHS = reversed section RHS in BinOp
    arr%x = arr(4:1:-1)%x + 2
    if (any(arr%x /= [13, 23, 43, 42])) error stop 18

    ! 19. Aliasing: nested struct member
    arr(2:3)%sub%z = arr(1:2)%sub%z
    if (any(arr%sub%z /= [100, 100, 200, 400])) error stop 19
    arr%sub%z = arr(4:1:-1)%sub%z
    if (any(arr%sub%z /= [400, 200, 100, 100])) error stop 20

    ! 20. Aliasing: element of array component
    arr(2:3)%b(2) = arr(1:2)%b(2)
    if (any(arr%b(2) /= [101, 101, 102, 104])) error stop 21
    arr%b(2) = arr(4:1:-1)%b(2)
    if (any(arr%b(2) /= [104, 102, 101, 101])) error stop 22

    print *, "PASS"
contains
    subroutine check_arg(v, expected)
        integer, intent(in) :: v(:), expected(:)
        if (any(v /= expected)) error stop 10
    end subroutine

    subroutine check_dummy(a, expected)
        type(big_t), intent(in) :: a(:)
        integer, intent(in) :: expected(:)
        integer :: tmp(size(a))
        tmp(:) = a(:)%x
        if (any(tmp /= expected)) error stop 100
    end subroutine
end program
