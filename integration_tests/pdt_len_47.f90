! Allocatable and pointer dummy arguments with deferred (:) lengths. The callee
! chooses the length; "allocation of an allocatable variable establishes values
! for the deferred type parameters of all associated allocatable variables"
! (9.7.1.3), so the actual argument gets the new length. An intent(out)
! allocatable dummy is deallocated on entry and can then get a new length.
module pdt_len_47_m
    implicit none
    type :: str(n)
        integer, len :: n
        character(len=n) :: s
        integer :: codes(n)
    end type
contains
    subroutine fill(x, word)
        type(str(:)), allocatable, intent(inout) :: x
        character(len=*), intent(in) :: word
        integer :: i
        if (allocated(x)) deallocate(x)
        allocate(str(len(word)) :: x)
        x%s = word
        x%codes = [(iachar(word(i:i)), i = 1, len(word))]
    end subroutine

    subroutine reset(x, m)
        type(str(n=:)), allocatable, intent(out) :: x
        integer, intent(in) :: m
        if (allocated(x)) error stop "intent(out) dummy still allocated"
        allocate(str(n=m) :: x)
        x%s = repeat("-", m)
        x%codes = 0
    end subroutine

    subroutine point(p, m)
        type(str(:)), pointer, intent(out) :: p
        integer, intent(in) :: m
        allocate(str(m) :: p)
        p%s = repeat("p", m)
        p%codes = m
    end subroutine

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_47
    use pdt_len_47_m
    implicit none
    type(str(:)), allocatable :: a
    type(str(:)), pointer :: p

    call fill(a, "hello")
    if (a%n /= 5) error stop "a%n /= 5"
    if (a%s /= "hello") error stop "a%s"
    if (a%codes(1) /= iachar("h")) error stop "a%codes"

    call fill(a, "hi")
    if (a%n /= 2 .or. len(a%s) /= 2) error stop "a%n /= 2"
    if (a%s /= "hi" .or. size(a%codes) /= 2) error stop "a after refill"

    call reset(a, rt(7))
    if (a%n /= 7 .or. a%s /= "-------") error stop "a after reset"
    if (any(a%codes /= 0)) error stop "a%codes after reset"

    nullify(p)
    call point(p, rt(3))
    if (.not. associated(p)) error stop "p not associated"
    if (p%n /= 3 .or. p%s /= "ppp" .or. any(p%codes /= 3)) error stop "p values"
    deallocate(p)
    print *, "ok"
end program
