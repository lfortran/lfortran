program array_in_place_sections_02
! A nested integer operation of an assignment that reads array sections of
! rank two in place, such as `n*abs(c(:,1:2))` in `1 + n*abs(c(:,1:2))`
implicit none
integer, parameter :: m = 3
integer :: c(m,m), d(m,m), e(m,m), n, i, j
logical :: lg(m,m)

n = 2
do j = 1, m
    do i = 1, m
        c(i,j) = (-1)**(i + j)*(10*i + j)
    end do
end do

d = 0
d(:,1:2) = 1 + n*abs(c(:,1:2))
call expect(d(:,1:2), 1 + n*abs(c(:,1:2)), 1)
if (any(d(:,3) /= 0)) error stop 2

d = 0
d(1:2,1:2) = c(1:2,1:2) + n*sign(1, c(1:2,1:2))
do j = 1, 2
    do i = 1, 2
        if (d(i,j) /= c(i,j) + n*sign(1, c(i,j))) error stop 3
    end do
end do
if (d(3,1) /= 0 .or. d(1,3) /= 0) error stop 4

d(:,1:2) = abs(n*abs(c(:,1:2)))
do j = 1, 2
    do i = 1, m
        if (d(i,j) /= n*abs(c(i,j))) error stop 5
    end do
end do

d(:,1:2) = max(1, n*abs(c(:,1:2)) - 25)
do j = 1, 2
    do i = 1, m
        if (d(i,j) /= max(1, n*abs(c(i,j)) - 25)) error stop 6
    end do
end do

d(:,1:2) = n*(abs(c(:,1:2)) + 1) - c(:,2:3)/n
do j = 1, 2
    do i = 1, m
        if (d(i,j) /= n*(abs(c(i,j)) + 1) - c(i,j+1)/n) error stop 7
    end do
end do

lg = .false.
lg(:,1:2) = 1 + n*abs(c(:,1:2)) > 50
do j = 1, 2
    do i = 1, m
        if (lg(i,j) .neqv. (1 + n*abs(c(i,j)) > 50)) error stop 8
    end do
end do

! The value reads the target at the assigned element
d = c
d(:,1:2) = d(:,1:2) + n*abs(d(:,1:2))
do j = 1, 2
    do i = 1, m
        if (d(i,j) /= c(i,j) + n*abs(c(i,j))) error stop 9
    end do
end do

! The value reads other elements of the target than the assigned one
d = c
d(:,2:3) = d(:,1:2) + n*abs(d(:,1:2))
do j = 1, 2
    do i = 1, m
        if (d(i,j+1) /= c(i,j) + n*abs(c(i,j))) error stop 10
    end do
end do

d = c
e = c
d(:,1:2) = d(1,1) + n*abs(d(:,1:2))
do j = 1, 2
    do i = 1, m
        if (d(i,j) /= e(1,1) + n*abs(e(i,j))) error stop 11
    end do
end do

contains

    subroutine expect(actual, whole, code)
    integer, intent(in) :: actual(:,:), whole(:,:), code
    integer :: i, j
    do j = 1, 2
        do i = 1, m
            if (actual(i,j) /= 1 + n*abs(c(i,j)) .or. &
                whole(i,j) /= actual(i,j)) error stop code
        end do
    end do
    end subroutine

end program
