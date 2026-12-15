! Finalization of a len-parameterized type through a final subroutine whose
! dummy has the len parameter assumed: at the end of a subprogram and of a
! BLOCK, on DEALLOCATE, on an INTENT(OUT) dummy at entry, and on the
! variable of an intrinsic assignment before it is redefined or reallocated,
! with the final subroutine seeing the old len and value (7.5.6, C791).
module pdt_len_66_m
    implicit none
    type :: rec(n)
        integer, len :: n
        integer :: a(n)
    contains
        final :: fin
    end type
    integer :: nfin = 0, last_n = -1, last_sum = -1
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine fin(x)
        type(rec(*)), intent(inout) :: x
        nfin = nfin + 1
        last_n = x%n
        last_sum = sum(x%a)
    end subroutine
    subroutine expect(count, n, s, msg)
        integer, intent(in) :: count, n, s
        character(*), intent(in) :: msg
        if (nfin /= count .or. last_n /= n .or. last_sum /= s) then
            print *, msg, nfin, last_n, last_sum
            error stop "finalization mismatch"
        end if
    end subroutine
    subroutine local_scope(n)
        integer, intent(in) :: n
        type(rec(n)) :: loc
        loc%a = 2
    end subroutine
    subroutine reset_out(x)
        type(rec(*)), intent(out) :: x
        call expect(4, x%n, 12, "intent(out) at entry")
        x%a = 0
    end subroutine
end module

program pdt_len_66
    use pdt_len_66_m
    implicit none
    type(rec(:)), allocatable :: p, q
    type(rec(4)) :: w
    integer :: n, k

    n = rt(3)
    k = rt(5)
    call local_scope(n)
    call expect(1, n, 2*n, "end of subprogram")

    block
        type(rec(k)) :: b
        b%a = 1
    end block
    call expect(2, 5, 5, "end of block")

    allocate(rec(n) :: p)
    p%a = 7
    deallocate(p)
    call expect(3, n, 7*n, "deallocate")

    w%a = 3
    call reset_out(w)
    if (nfin /= 4 .or. any(w%a /= 0)) error stop "after intent(out)"

    allocate(rec(6) :: p)
    p%a = 1
    allocate(rec(2) :: q)
    q%a = 9
    p = q
    call expect(5, 6, 6, "assignment finalizes old value")
    if (p%n /= 2 .or. any(p%a /= 9)) error stop "reallocated value"
    p = q
    call expect(6, 2, 18, "assignment with same len")
    deallocate(p, q)
    if (nfin /= 8) error stop "deallocate two"
    print *, "ok"
end program
