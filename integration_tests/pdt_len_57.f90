! Pointer components whose type has a length parameter: a pointer component
! with a constant length pointing at a target variable, a deferred-length
! pointer component allocated with a type-spec, and intrinsic assignment of
! the container, which pointer-assigns pointer components (10.2.1.3).
module pdt_len_57_m
    implicit none
    type :: line(n)
        integer, len :: n
        character(len=n) :: text
    end type
    type :: doc
        type(line(5)), pointer :: title => null()
        type(line(:)), pointer :: body => null()
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_57
    use pdt_len_57_m
    implicit none
    type(line(5)), target :: heading
    type(line(3)), target :: short
    type(doc) :: d, e

    if (associated(d%title) .or. associated(d%body)) error stop "default init"
    heading%text = "intro"
    d%title => heading
    if (d%title%n /= 5 .or. d%title%text /= "intro") error stop "d%title"
    d%title%text = "INTRO"
    if (heading%text /= "INTRO") error stop "d%title does not alias heading"

    allocate(line(rt(11)) :: d%body)
    d%body%text = "hello world"
    if (d%body%n /= 11 .or. len(d%body%text) /= 11) error stop "d%body"

    ! Pointer components are pointer assigned by intrinsic assignment
    e = d
    if (.not. associated(e%body, d%body)) error stop "e%body"
    if (.not. associated(e%title, heading)) error stop "e%title"
    e%body%text = "HELLO WORLD"
    if (d%body%text /= "HELLO WORLD") error stop "e%body does not alias d%body"

    deallocate(d%body)
    short%text = "abc"
    d%body => short
    if (d%body%n /= 3 .or. d%body%text /= "abc") error stop "d%body => short"
    print *, "ok"
end program
