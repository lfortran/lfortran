program component_vector_subscript_section_01
! A component of a section with both a subscript triplet and a vector
! subscript has a dimension for each of them
implicit none
type :: cell
    integer :: weight = 1
    logical :: open = .false.
    real :: flux(2) = [0.5, 1.5]
end type
type(cell), allocatable :: mesh(:, :, :)
integer :: pick(2), order(3), copied(3, 2), i, j

allocate(mesh(3, 5, 2))
pick = [4, 2]
order = [5, 2, 4]
do j = 1, 5
    do i = 1, 3
        mesh(i, j, 1)%weight = 10*i + j
    end do
end do
mesh(3, 2, 1)%open = .true.

if (.not. any(mesh(:, pick, 1)%open)) error stop 1
if (any(mesh(:, pick, 2)%open)) error stop 2
if (any(mesh(:, pick(:1), 1)%open)) error stop 3
if (count(mesh(2:, order(:), 1)%open) /= 1) error stop 4

if (any(shape(mesh(:, pick, 1)%weight) /= [3, 2])) error stop 5
if (any(shape(mesh(pick/2, 1:4:3, 1)%weight) /= [2, 2])) error stop 6
if (any(shape(mesh(1:2, order, :)%weight) /= [2, 3, 2])) error stop 7

if (sum(mesh(:, pick, 1)%weight) /= 138) error stop 8
if (maxval(mesh(:2, order(2:3), 1)%weight) /= 24) error stop 9
copied = mesh(:, pick, 1)%weight
if (any(copied /= reshape([14, 24, 34, 12, 22, 32], [3, 2]))) error stop 10
copied = 2*mesh(3:1:-1, pick, 1)%weight + 1
if (any(copied /= reshape([69, 49, 29, 65, 45, 25], [3, 2]))) error stop 11
if (abs(sum(mesh(:, pick, 1)%flux(2)) - 9.0) > 1e-6) error stop 12

mesh(2:3, pick, 1)%weight = reshape([1, 2, 3, 4], [2, 2])
if (any(mesh(2:3, 4, 1)%weight /= [1, 2])) error stop 13
if (any(mesh(2:3, 2, 1)%weight /= [3, 4])) error stop 14
if (any(mesh(1, :, 1)%weight /= [11, 12, 13, 14, 15])) error stop 15
mesh(:, pick, 2)%weight = 0
if (sum(mesh(:, :, 2)%weight) /= 9) error stop 16
deallocate(mesh)
print *, "ok"
end program
