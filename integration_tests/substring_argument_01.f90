! Substrings of the elements of an array, passed to a procedure that defines
! its dummy argument or read by a READ statement
module substring_argument_01_m
    implicit none
    type :: label_t
        integer :: id = 0
        character(6) :: text = "------"
    end type
    type :: box_t
        integer :: id = 0
        type(label_t) :: label
    end type
    type :: shelf_t
        type(label_t) :: labels(2)
    end type
contains
    pure integer function at(k)
        integer, intent(in) :: k
        at = k
    end function

    subroutine number(s)
        character(*), intent(out) :: s(:)
        integer :: k
        do k = 1, size(s)
            s(k) = achar(48 + k)//"#"
        end do
    end subroutine

    subroutine swap(s)
        character(*), intent(inout) :: s(*)
        s(2) = s(1)
        s(1) = "xyz"
    end subroutine

    subroutine no_intent(n, s)
        integer :: n
        character(2) :: s(n)
        s = "no"
    end subroutine

    subroutine matrix(s)
        character(*), intent(inout), optional :: s(:, :)
        if (present(s)) s(2, 1) = "<>"
    end subroutine

    elemental subroutine mark(s)
        character(*), intent(inout) :: s
        s = "*"//s(1:1)
    end subroutine

    subroutine only_read(s)
        character(*), intent(in) :: s(:)
        if (len(s) /= 2 .or. size(s) /= 3) error stop 1
        if (any(s /= "--")) error stop 2
    end subroutine
end module

program substring_argument_01
    use substring_argument_01_m
    implicit none
    type(label_t) :: a(3), m(2, 2)
    type(box_t) :: b(3)
    type(shelf_t) :: shelf(2)
    type(label_t), allocatable :: al(:)
    class(label_t), allocatable :: cl(:)
    type(label_t), target :: t(3)
    type(label_t), pointer :: p(:)
    character(12) :: line
    integer :: n

    call only_read(a%text(2:3))
    call number(a%text(2:3))
    if (any(a%text /= ["-1#---", "-2#---", "-3#---"])) error stop 3
    call swap(a%text(1:2))
    if (any(a%text /= ["xy#---", "-1#---", "-3#---"])) error stop 4
    call no_intent(2, a(2:3)%text(5:6))
    if (any(a%text /= ["xy#---", "-1#-no", "-3#-no"])) error stop 5
    call mark(a%text(4:5))
    if (any(a%text /= ["xy#*--", "-1#*-o", "-3#*-o"])) error stop 6
    call number(a(3:1:-2)%text(:2))
    if (any(a%text /= ["2##*--", "-1#*-o", "1##*-o"])) error stop 7
    call number(a%text(3:2))
    if (any(a%text /= ["2##*--", "-1#*-o", "1##*-o"])) error stop 8

    call matrix(m%text(3:4))
    if (m(2, 1)%text /= "--<>--" .or. m(1, 1)%text /= "------") error stop 9
    call matrix(m(:, 2:2)%text(1:2))
    if (m(2, 2)%text /= "<>----" .or. m(1, 2)%text /= "------") error stop 10
    call matrix()

    call number(b%label%text(5:))
    if (any(b%label%text /= ["----1#", "----2#", "----3#"])) error stop 11
    allocate(al(2), cl(2))
    call number(al%text(2:3))
    if (any(al%text /= ["-1#---", "-2#---"])) error stop 12
    call number(cl%text(2:3))
    if (any(cl%text /= ["-1#---", "-2#---"])) error stop 13
    p => t(1:3:2)
    call number(p%text(2:3))
    if (any(t%text /= ["-1#---", "------", "-2#---"])) error stop 14

    ! The bounds are evaluated before the call
    call number(t%text(at(4):at(5)))
    if (any(t%text /= ["-1#1#-", "---2#-", "-2#3#-"])) error stop 16
    n = 1
    call number(t%text(n:n+1))
    if (any(t%text /= ["1##1#-", "2#-2#-", "3##3#-"])) error stop 17

    call number(shelf(n+1)%labels%text(n:n+1))
    if (any(shelf(1)%labels%text /= "------")) error stop 15
    if (any(shelf(2)%labels%text /= ["1#----", "2#----"])) error stop 19

    n = 4
    call mark(t%text(n:n+1))
    if (any(t%text /= ["1##*1-", "2#-*2-", "3##*3-"])) error stop 18

    line = "ab cd ef"
    read(line, *) a%text(2:3)
    if (any(a%text /= ["2ab*--", "-cd*-o", "1ef*-o"])) error stop 21
    n = 5
    read(line, "(a2,1x,a2)") a(1:3:2)%text(n:n+1)
    if (any(a%text /= ["2ab*ab", "-cd*-o", "1ef*cd"])) error stop 22
end program
