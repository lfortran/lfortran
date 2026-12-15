! Module-level variables of len PDT type with constant len values
! (scalar, array and SAVE), accessed and modified by module procedures and
! by the main program, including default initialization of a non-len
! component; and two modules defining a len PDT of the same name, one
! accessed with a rename in a USE ONLY (8.2, 8.5.16, 10.1.11, 14.2.2).
module pdt_len_10_m
    implicit none
    type :: buf(n)
        integer, len :: n
        integer :: a(n)
        integer :: count = 0
    end type
    type(buf(4)) :: module_buf
    type(buf(n=2)), save :: module_pair(3)
contains
    subroutine push(v)
        integer, intent(in) :: v
        module_buf%count = module_buf%count + 1
        module_buf%a(module_buf%count) = v
    end subroutine

    integer function module_total()
        integer :: i
        module_total = sum(module_buf%a(1:module_buf%count))
        do i = 1, size(module_pair)
            module_total = module_total + sum(module_pair(i)%a)
        end do
    end function
end module

module pdt_len_10_other
    implicit none
    type :: buf(n)
        integer, len :: n
        integer :: ints(n + 1)
    end type
end module

program pdt_len_10
    use pdt_len_10_m
    use pdt_len_10_other, only: ibuf => buf
    implicit none
    type(ibuf(2)) :: iv
    integer :: i

    if (module_buf%n /= 4 .or. size(module_buf%a) /= 4) error stop "module_buf"
    if (module_buf%count /= 0) error stop "module_buf%count"
    if (module_pair(2)%n /= 2 .or. size(module_pair(3)%a) /= 2) error stop "module_pair"
    if (module_pair(3)%count /= 0) error stop "module_pair%count"
    module_buf%a = 0
    call push(10)
    call push(20)
    do i = 1, 3
        module_pair(i)%a = i
    end do
    if (module_buf%count /= 2) error stop "count"
    if (any(module_buf%a /= [10, 20, 0, 0])) error stop "module_buf%a"
    if (module_total() /= 30 + 2*(1 + 2 + 3)) error stop "module_total"

    if (iv%n /= 2 .or. size(iv%ints) /= 3) error stop "renamed type from the other module"
    iv%ints = [1, 2, 3]
    if (sum(iv%ints) /= 6) error stop "iv%ints"

    print *, "ok"
end program
