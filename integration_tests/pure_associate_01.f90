! A pure procedure may read a saved variable through an associate name: the
! associate name itself is not a saved local variable
module pure_associate_01_m
    implicit none
    type :: t
        integer :: c(3) = [4, 5, 6]
        integer :: n = 7
    end type
    type, extends(t) :: e
        integer :: q = 8
    end type
    integer :: modv = 3
    integer, save :: arr(4) = [10, 20, 30, 40]
    type(t), save :: s
    class(t), allocatable, save :: poly
contains
    pure integer function scalar() result(r)
        associate (w => modv)
            r = w
        end associate
    end function

    pure integer function whole_array() result(r)
        associate (whole => arr)
            r = sum(whole)
        end associate
    end function

    pure integer function section(i) result(r)
        integer, intent(in) :: i
        associate (part => arr(2:3), element => arr(i))
            r = part(1) + part(2) + element
        end associate
    end function

    pure integer function component() result(r)
        associate (array => s%c, number => s%n, object => s)
            r = array(2) + number + object%c(3)
        end associate
    end function

    pure integer function nested() result(r)
        associate (w => modv)
            associate (inner => w, item => arr(4))
                r = inner + item
            end associate
        end associate
    end function

    pure integer function in_block() result(r)
        block
            integer :: k
            associate (w => modv, v => s%n)
                block
                    integer :: j
                    j = w
                    k = j + v
                end block
            end associate
            r = k
        end block
    end function

    pure integer function polymorphic() result(r)
        r = 0
        select type (w => poly)
        type is (t)
            r = w%n
        class is (e)
            r = w%q
        end select
    end function

    elemental subroutine add_saved(x)
        integer, intent(inout) :: x
        associate (y => x, w => modv)
            y = y + w
        end associate
    end subroutine

    pure integer function host() result(r)
        r = internal()
    contains
        pure integer function internal() result(q)
            associate (w => arr(1))
                q = w
            end associate
        end function
    end function
end module

program pure_associate_01
    use pure_associate_01_m
    implicit none
    integer :: x(2)
    if (scalar() /= 3) error stop
    modv = 2
    if (scalar() /= 2) error stop
    if (whole_array() /= 100) error stop
    if (section(4) /= 90) error stop
    if (component() /= 18) error stop
    if (nested() /= 42) error stop
    if (in_block() /= 9) error stop
    allocate(t :: poly)
    if (polymorphic() /= 7) error stop
    deallocate(poly)
    allocate(e :: poly)
    if (polymorphic() /= 8) error stop
    x = [1, 2]
    call add_saved(x)
    if (any(x /= [3, 4])) error stop
    if (host() /= 10) error stop
end program
