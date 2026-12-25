! An element of an array component below a part of nonzero rank, as in
! `rows(2:4)%cell(2)%mass`, is shaped like that part.
module derived_types_array_section_member_02_mod
    implicit none
    integer, parameter :: dp = kind(1.d0)

    type :: cell_t
        real(dp) :: mass
        integer :: tag
        integer :: codes(2)
        character(3) :: name
    end type

    type :: row_t
        type(cell_t) :: cell(2)
        type(cell_t) :: grid(2, 3)
    end type

    type :: sheet_t
        type(row_t) :: rows(5)
        type(row_t), allocatable :: more(:)
    end type
contains
    integer function total(v)
        integer, intent(in) :: v(:)
        total = size(v)*1000 + sum(v)
    end function

    elemental integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function

    subroutine add_one(v)
        integer, intent(inout) :: v(:)
        v = v + 1
    end subroutine

    integer function tag_of(i, j)
        integer, intent(in) :: i, j
        tag_of = 10*i + j
    end function
end module

program derived_types_array_section_member_02
    use derived_types_array_section_member_02_mod
    implicit none
    type(sheet_t), allocatable :: book(:)
    type(row_t) :: r(5), r2(2, 3)
    integer :: i, j, k, m, n
    integer :: v(3), w(5), idx(2)
    integer, allocatable :: a(:)
    character(3) :: names(2)
    logical :: mask(5)

    allocate(book(2))
    do k = 1, 2
        allocate(book(k)%more(4))
        do i = 1, 5
            do j = 1, 2
                book(k)%rows(i)%cell(j)%mass = 100*k + tag_of(i, j)
                book(k)%rows(i)%cell(j)%tag = 100*k + tag_of(i, j)
            end do
        end do
        do i = 1, 4
            book(k)%more(i)%cell(2)%tag = 1000*k + i
        end do
    end do
    do i = 1, 5
        do j = 1, 2
            r(i)%cell(j)%tag = tag_of(i, j)
            r(i)%cell(j)%codes = [tag_of(i, j), -tag_of(i, j)]
            write(r(i)%cell(j)%name, "(i3)") tag_of(i, j)
            do m = 1, 3
                r(i)%grid(j, m)%tag = 100*i + tag_of(j, m)
            end do
        end do
    end do
    do j = 1, 3
        do i = 1, 2
            r2(i, j)%cell(2)%tag = tag_of(i, j)
        end do
    end do

    ! Sections with constant and variable bounds, strides, empty sections
    v = r(2:4)%cell(2)%tag
    if (any(v /= [22, 32, 42])) error stop 1
    n = 1
    m = 5
    v = r(m:n:-2)%cell(n)%tag
    if (any(v /= [51, 31, 11])) error stop 2
    if (size(r(m:n)%cell(1)%tag) /= 0) error stop 3
    if (size(r(n:m)%cell(1)%tag) /= 5) error stop 4
    allocate(a(2))
    a = r(n + 1:3)%cell(2)%tag
    if (any(a /= [22, 32])) error stop 5

    ! Whole arrays, and a section of a component of a scalar
    w = r%cell(2)%tag
    if (any(w /= [12, 22, 32, 42, 52])) error stop 6
    k = 2
    mask = [.true., .false., .true., .false., .true.]
    if (abs(sum(book(k)%rows(:)%cell(1)%mass, mask) - 693) > 1e-12_dp) error stop 7
    if (maxval(book(1)%rows(2:3)%cell(2)%mass) /= 132) error stop 8
    if (sum(book(k)%more(2:3)%cell(2)%tag) /= 4005) error stop 9

    ! Vector subscripts
    idx = [4, 2]
    if (any(r(idx)%cell(2)%tag /= [42, 22])) error stop 10

    ! More than one component below, more than one dimension
    if (any(r(2:3)%grid(2, 3)%tag /= [223, 323])) error stop 11
    if (any(r(2:3)%cell(1)%codes(2) /= [-21, -31])) error stop 12
    if (any(shape(r2(:, 2:3)%cell(2)%tag) /= [2, 2])) error stop 13
    if (sum(r2(:, 2:3)%cell(2)%tag) /= 70) error stop 14
    if (any(r2(2, :)%cell(2)%tag /= [21, 22, 23])) error stop 15

    ! Expressions, procedure arguments, characters, bounds
    v = 2*r(1:3)%cell(1)%tag + r(3:5)%cell(2)%tag
    if (any(v /= [54, 84, 114])) error stop 16
    if (total(r(1:3)%cell(1)%tag) /= 3063) error stop 17
    v = twice(r(1:3)%cell(1)%tag)
    if (any(v /= [22, 42, 62])) error stop 18
    names = r(4:5)%cell(1)%name
    if (names(1) /= " 41" .or. names(2) /= " 51") error stop 19
    if (lbound(r(3:4)%cell(1)%tag, 1) /= 1) error stop 20
    if (ubound(r(3:4)%cell(1)%tag, 1) /= 2) error stop 21

    ! Definitions
    r(2:4)%cell(2)%tag = [7, 8, 9]
    if (any(r%cell(2)%tag /= [12, 7, 8, 9, 52])) error stop 22
    if (any(r%cell(1)%tag /= [11, 21, 31, 41, 51])) error stop 23
    r(:)%cell(1)%tag = 0
    if (any(r%cell(1)%tag /= 0)) error stop 24
    if (any(r%cell(2)%tag /= [12, 7, 8, 9, 52])) error stop 25
    r(1:3)%cell(1)%tag = r(3:5)%cell(2)%tag
    if (any(r%cell(1)%tag /= [8, 9, 52, 0, 0])) error stop 26
    call add_one(r(2:4)%cell(1)%tag)
    if (any(r%cell(1)%tag /= [8, 10, 53, 1, 0])) error stop 27
    book(1)%rows(1:5:2)%cell(2)%mass = 0
    if (sum(book(1)%rows%cell(2)%mass) /= 264) error stop 28
    where (mask)
        w = r(:)%cell(2)%tag
    elsewhere
        w = -r(:)%cell(2)%tag
    end where
    if (any(w /= [12, -7, 8, -9, 52])) error stop 29
    print *, "ok"
end program
