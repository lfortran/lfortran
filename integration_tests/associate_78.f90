! An associate name is local to each execution of the construct, also if its
! selector is a saved or module variable: a recursive call does not change the
! association of its caller, and two procedures can use the same name.
module associate_78_m
    use associate_78_data
    implicit none
contains
    recursive integer function section(n) result(r)
        integer, intent(in) :: n
        associate (w => a(n:n))
            r = 0
            if (n < 4) r = section(n + 1)
            r = r*100 + w(1)
        end associate
    end function

    recursive integer function column(n) result(r)
        integer, intent(in) :: n
        associate (w => grid(:, n))
            r = 0
            if (n < 3) r = column(n + 1)
            r = r*100 + 10*w(1) + w(2)
            w(1) = -w(1)
        end associate
    end function

    recursive integer function saved_local(n) result(r)
        integer, intent(in) :: n
        integer, save :: b(3) = [7, 8, 9]
        associate (w => b(n:))
            r = 0
            if (n < 3) r = saved_local(n + 1)
            r = r*100 + 10*size(w) + w(1)
        end associate
    end function

    ! The name stays associated with the first target
    recursive integer function pointer_selector(n) result(r)
        integer, intent(in) :: n
        ptr => tgt(n:)
        associate (w => ptr)
            r = 0
            if (n < 3) r = pointer_selector(n + 1)
            r = r*100 + 10*size(w) + w(1)
        end associate
    end function

    recursive integer function vector_subscript(n) result(r)
        integer, intent(in) :: n
        associate (w => a([n, 5 - n]))
            r = 0
            if (n < 2) r = vector_subscript(n + 1)
            r = r*10000 + 100*w(1) + w(2)
        end associate
    end function

    recursive function substrings(n) result(r)
        integer, intent(in) :: n
        character(:), allocatable :: r
        associate (w => str(n:n), v => names(n:n), u => names(:)(n:n))
            r = ""
            if (n < 3) r = substrings(n + 1)
            r = r // w // v(1) // u(1)
        end associate
    end function

    recursive integer function structures(n) result(r)
        integer, intent(in) :: n
        associate (w => sa(n:n), v => sa(n)%c(n:), u => s%c(n))
            r = 0
            if (n < 3) r = structures(n + 1)
            r = r*1000 + 100*w(1)%n + 10*v(1) + u
        end associate
    end function

    recursive integer function nested(n) result(r)
        integer, intent(in) :: n
        associate (w => a(n:n + 1))
            block
                integer :: k
                associate (w => w(2:2), v => i)
                    k = 0
                    if (n < 3) k = nested(n + 1)
                    r = k*100 + w(1) + v
                end associate
            end block
            r = r + w(1)/10
        end associate
    end function

    recursive integer function common_selector(n) result(r)
        integer, intent(in) :: n
        integer :: c
        common /associate_78_c/ c(3)
        c(n) = n
        associate (w => c(n:n))
            r = 0
            if (n < 3) r = common_selector(n + 1)
            r = r*10 + w(1)
        end associate
    end function

    recursive integer function values(n, x) result(r)
        integer, intent(in) :: n, x(:)
        integer, parameter :: p(3) = [4, 5, 6]
        associate (w => p(n), v => p, u => x(n:), q => a(n) + 1, z => (i))
            r = 0
            if (n < 3) r = values(n + 1, x)
            r = r*1000 + 100*w + 10*u(1) + q/10 + size(v) - z
        end associate
    end function

    recursive integer function polymorphic(n) result(r)
        integer, intent(in) :: n
        if (allocated(poly)) deallocate(poly)
        if (n == 1) then
            allocate(t :: poly)
        else
            allocate(e :: poly)
        end if
        r = 0
        associate (w => poly)
            select type (w)
            type is (t)
                w%n = 6
                r = w%n
            class is (e)
                r = w%q
            end select
        end associate
        select type (w => poly)
        type is (e)
            associate (v => w%c(2:))
                r = r*10 + v(1)
            end associate
        end select
        if (n < 2) r = r*100 + polymorphic(n + 1)
    end function

    ! The same associate name with other types
    integer function whole_scalar() result(r)
        associate (w => i)
            w = w + 1
            r = w
        end associate
    end function

    integer function whole_array() result(r)
        associate (w => a)
            w(2) = 21
            r = sum(w)
        end associate
    end function

    integer function whole_allocatable() result(r)
        associate (w => al)
            r = sum(w) + lbound(w, 1)
        end associate
    end function

    integer function whole_string() result(r)
        associate (w => str, v => text)
            r = len(w) + 10*len(v) + index(v, "z")
        end associate
    end function

    integer function whole_structure() result(r)
        associate (w => s)
            w%n = 9
            r = w%n + w%c(4)
        end associate
    end function

    integer function unlimited() result(r)
        r = 0
        associate (w => any_value)
            select type (w)
            type is (integer)
                r = w
            type is (character(*))
                r = len(w)
            end select
        end associate
    end function

    integer function ranks(x) result(r)
        integer, intent(in) :: x(..)
        select rank (x)
        rank (1)
            associate (w => a(2:3), v => x)
                r = sum(w) + size(v)
            end associate
        rank (2)
            associate (w => grid)
                r = sum(abs(w)) + size(x)
            end associate
        rank default
            r = -1
        end select
    end function

    pure integer function pure_reader(n) result(r)
        integer, intent(in) :: n
        associate (w => a(n:))
            r = w(1)
        end associate
    end function

    ! Two instances of the construct at the same time
    recursive subroutine both(n, outer)
        integer, intent(in) :: n
        integer, intent(inout), optional :: outer(:)
        associate (w => a(n:n + 1))
            if (n == 1) then
                call both(3, w)
                if (any(w /= [1, 2])) error stop
            else
                if (size(w) /= 2) error stop
                outer = [1, 2]
                if (any(w /= [30, 40])) error stop
            end if
        end associate
    end subroutine
end module

program associate_78
    use associate_78_m
    implicit none
    integer :: k, res(4)
    integer, save :: main_saved(3) = [1, 2, 3]
    if (section(1) /= 40302010) error stop
    if (section(3) /= 4030) error stop
    if (column(1) /= 563412) error stop
    if (any(grid(1, :) /= [-1, -3, -5])) error stop
    if (saved_local(1) /= 192837) error stop
    if (pointer_selector(1) /= 233241) error stop
    if (vector_subscript(1) /= 20301040) error stop
    if (substrings(1) /= "cghicbdefbaabca") error stop
    if (structures(1) /= 133122111) error stop
    if (nested(1) /= 463524) error stop
    if (nested(3) /= 46) error stop
    if (nested(2) /= 4635) error stop
    if (common_selector(1) /= 321) error stop
    if (values(1, [1, 2, 3]) /= 633522411) error stop
    if (polymorphic(1) /= 652) error stop
    if (pure_reader(3) /= 30) error stop
    do concurrent (k = 1:4)
        associate (w => a(k:k), v => i)
            res(k) = w(1) + v
        end associate
    end do
    if (any(res /= [13, 23, 33, 43])) error stop
    do k = 1, 3
        associate (w => main_saved(k:))
            if (size(w) /= 4 - k .or. w(1) /= k) error stop
            w(1) = 5*k
        end associate
    end do
    if (any(main_saved /= [5, 10, 15])) error stop
    call both(1)
    if (any(a /= [1, 2, 30, 40])) error stop
    a = [10, 20, 30, 40]
    if (whole_scalar() /= 4 .or. i /= 4) error stop
    if (whole_array() /= 101 .or. a(2) /= 21) error stop
    allocate(al(5:6))
    al = [3, 4]
    if (whole_allocatable() /= 12) error stop
    text = "xyz"
    if (whole_string() /= 37) error stop
    if (whole_structure() /= 13 .or. s%n /= 9) error stop
    allocate(any_value, source=8)
    if (unlimited() /= 8) error stop
    deallocate(any_value)
    allocate(any_value, source="hello")
    if (unlimited() /= 5) error stop
    if (ranks(a) /= 55) error stop
    if (ranks(grid) /= 27) error stop
end program
