! Elemental type-bound procedures applied to arrays of a len-parameterized
! type: an elemental function binding returning a value per element, an
! elemental subroutine binding updating every element, with constant and
! run-time len values and array sections (7.5.5, 15.8, 15.5.2.5).
module pdt_len_65_m
    implicit none
    type :: bag(n)
        integer, len :: n
        integer :: items(n)
    contains
        procedure :: weight
        procedure :: bump
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    elemental integer function weight(self)
        class(bag(*)), intent(in) :: self
        weight = sum(self%items) + self%n
    end function
    elemental subroutine bump(self, by)
        class(bag(*)), intent(inout) :: self
        integer, intent(in) :: by
        self%items = self%items + by
    end subroutine
    subroutine run(n, m)
        integer, intent(in) :: n, m
        type(bag(n)) :: bs(m)
        integer :: i, w(m)
        do i = 1, m
            bs(i)%items = i
        end do
        w = bs%weight()
        do i = 1, m
            if (w(i) /= n*i + n) error stop "elemental weight runtime"
        end do
        call bs%bump([(i, i = 1, m)])
        do i = 1, m
            if (any(bs(i)%items /= 2*i)) error stop "elemental bump runtime"
        end do
        call bs(2:m:2)%bump(100)
        if (any(bs(2)%items /= 104) .or. any(bs(1)%items /= 2)) error stop "section bump"
    end subroutine
end module

program pdt_len_65
    use pdt_len_65_m
    implicit none
    type(bag(3)) :: b(4)
    integer :: i, w(4)

    do i = 1, 4
        b(i)%items = [i, i, i]
    end do
    w = b%weight()
    if (any(w /= [6, 9, 12, 15])) error stop "weight"
    call b%bump(1)
    if (any(b(4)%items /= 5)) error stop "bump"
    if (b(1)%weight() /= 9) error stop "scalar call"
    call run(rt(2), rt(5))
    call run(rt(7), rt(3))
    print *, "ok"
end program
