! Generic interfaces involving len PDTs: a generic with the same name as the
! type acting as a user constructor (it takes precedence over the structure
! constructor for matching arguments, C.3.5 / 15.4.3.4), a generic with a
! different name whose specifics differ in rank, and function results used
! in expressions through ASSOCIATE and as actual arguments.
module pdt_len_30_m
    implicit none

    type :: sbuf(len)
        integer, len :: len
        integer :: used = 0
        character(len=len) :: text
    end type

    interface sbuf
        module procedure :: sbuf_from_string
        module procedure :: sbuf_blank
    end interface

    interface capacity
        module procedure :: capacity_1
        module procedure :: capacity_n
    end interface

contains

    function sbuf_from_string(s) result(r)
        character(len=*), intent(in) :: s
        type(sbuf(len(s))) :: r
        r%text = s
        r%used = len_trim(s)
    end function

    function sbuf_blank(n, fill) result(r)
        integer, intent(in) :: n
        character, intent(in) :: fill
        type(sbuf(n)) :: r
        r%text = repeat(fill, n)
        r%used = 0
    end function

    integer function capacity_1(b)
        type(sbuf(*)), intent(in) :: b
        capacity_1 = b%len
    end function

    integer function capacity_n(b)
        type(sbuf(*)), intent(in) :: b(:)
        capacity_n = size(b) * b(1)%len
    end function

end module

program pdt_len_30
    use pdt_len_30_m
    implicit none
    type(sbuf(5)) :: arr(3)
    type(sbuf(:)), allocatable :: d

    if (capacity(sbuf("hello world")) /= 11) error stop "capacity(sbuf(str))"
    if (capacity(sbuf(4, "-")) /= 4) error stop "capacity(sbuf(4, ch))"
    if (capacity(sbuf(2)(used=1, text="ab")) /= 2) error stop "structure constructor"
    if (capacity(arr) /= 15) error stop "capacity(arr)"

    associate (b => sbuf("abc  "))
        if (b%len /= 5) error stop "b%len"
        if (b%used /= 3) error stop "b%used"
        if (b%text /= "abc") error stop "b%text"
    end associate
    associate (b => sbuf(3, "x"))
        if (b%text /= "xxx" .or. b%used /= 0) error stop "sbuf(3, x)"
    end associate

    d = sbuf("generic")
    if (d%len /= 7 .or. d%text /= "generic") error stop "d = sbuf(str)"
    d = sbuf(2, "z")
    if (d%len /= 2 .or. d%text /= "zz") error stop "d = sbuf(2, z)"

    arr = sbuf("12345")
    if (arr(3)%text /= "12345" .or. arr(2)%used /= 5) error stop "arr = sbuf(str)"
    print *, "ok"
end program
