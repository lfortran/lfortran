! A pointer of a BLOCK with a null() initializer has the SAVE attribute: it keeps
! its association when the BLOCK is executed again
module block_40_mod
    implicit none
    type :: item
        integer :: k = 0
    end type
    abstract interface
        integer function func(i)
            integer, intent(in) :: i
        end function
    end interface
contains
    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function

    recursive subroutine count(k, n)
        integer, intent(in) :: k
        integer, intent(inout) :: n
        block
            integer, pointer, save :: q => null()
            if (.not. associated(q)) then
                allocate(q)
                q = 0
            end if
            q = q + 1
            if (k > 1) call count(k - 1, n)
            n = q
            if (k == 0) deallocate(q)
        end block
    end subroutine
end module

program block_40
    use block_40_mod
    implicit none
    integer, target :: x = 3, a(3) = [1, 2, 3]
    character(4), target :: c = "abcd"
    type(item), target :: t
    integer :: i, n
    do i = 1, 3
        block
            integer, pointer :: p => null()
            integer, pointer :: pa(:) => null()
            character(4), pointer :: pc => null()
            character(:), pointer :: pd => null()
            type(item), pointer :: pt => null()
            class(item), pointer :: pp => null()
            procedure(func), pointer :: pf => null()
            integer, pointer :: other
            nullify(other)
            if (i == 1) then
                if (associated(p) .or. associated(pa)) error stop
                if (associated(pc) .or. associated(pd)) error stop
                if (associated(pt) .or. associated(pp)) error stop
                if (associated(pf)) error stop
                p => x
                pa => a
                pc => c
                pd => c
                pt => t
                pp => t
                pf => twice
            else
                if (.not. associated(p, x)) error stop
                if (.not. associated(pa, a)) error stop
                if (.not. associated(pc) .or. .not. associated(pd)) error stop
                if (.not. associated(pt, t) .or. .not. associated(pp)) error stop
                if (.not. associated(pf)) error stop
                if (p /= 3 .or. sum(pa) /= 6) error stop
                if (pc /= "abcd" .or. pd /= "abcd") error stop
                pt%k = pt%k + 1
                if (pp%k /= i - 1) error stop
                if (pf(i) /= 2*i) error stop
            end if
            if (associated(other)) error stop
        end block
    end do
    call count(3, n)
    if (n /= 3) error stop
    call count(2, n)
    if (n /= 5) error stop
    call count(0, n)
    if (n /= 6) error stop
end program
