! A function reference with a coindexed actual argument that it may
! define, in the head of IF, SELECT CASE, DO and DO WHILE and in the value
! of an assignment to a coindexed object: what the function defines is
! written back before the construct runs, and an argument it only reads
! is left as it is. An array-valued function is not moved, and what it
! defines is written back after its statement.
module coarrays_100_m
    implicit none
contains
    integer function peek(v)
        integer :: v
        peek = v
    end function

    integer function bump(v)
        integer, intent(inout) :: v
        v = v + 1
        bump = v
    end function

    function pair(v) result(r)
        integer, intent(inout) :: v
        integer :: r(2)
        v = v * 10
        r = [v, v + 1]
    end function
end module

program coarrays_100
    use coarrays_100_m
    implicit none
    integer :: a(7)[*], n, k, m, r(2)
    character(len=8) :: c[*]
    n = num_images()
    a = 1
    c = "--------"
    sync all
    if (this_image() == 1) then
        if (peek(a(1)[n]) > 0) then
            a(1)[n] = 100
        end if
        select case (peek(a(2)[n]))
        case (1)
            a(2)[n] = 200
        end select
        do k = 1, peek(a(3)[n])
            a(3)[n] = 300
        end do
        m = 0
        do while (bump(a(4)[n]) < 4)
            m = m + 1
        end do
        if (m /= 2) error stop 1
        a(5)[n] = bump(a(6)[n]) + 1
        write(c[n], '(a)') "hi"
        r = pair(a(7)[n])
        if (any(r /= [10, 11])) error stop 4
    end if
    sync all
    if (this_image() == n) then
        if (any(a /= [100, 200, 300, 4, 3, 2, 10])) error stop 2
        if (c /= "hi") error stop 3
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
