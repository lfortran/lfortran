program select_case_label_01
    ! Statement labels in the block of a CASE with a value and a range
    implicit none
    integer :: i, score(0:9)
    character(len=8) :: text(4)

    do i = 0, 9
        score(i) = grade(i)
    end do
    print *, score
    if (any(score /= [-1, 4, 10, 4, 105, 105, 105, 7, 10, 10])) error stop 1

    if (nested(1) /= 111) error stop 2
    if (nested(6) /= 126) error stop 3
    if (nested(12) /= 132) error stop 4

    text = ['4       ', 'x       ', '        ', '12      ']
    if (parse(1, text(1)) /= 4) error stop 5
    if (parse(3, text(2)) /= -7) error stop 6
    if (parse(4, text(3)) /= -8) error stop 7
    if (parse(9, text(4)) /= 12) error stop 8

    if (letter('a') /= 1 .or. letter('q') /= 1) error stop 9
    if (letter('e') /= 2 .or. letter('Q') /= 0) error stop 10

contains

    integer function grade(k)
        integer, intent(in) :: k
        integer :: j
        grade = 0
        select case (k)
        case (1, 3)
            grade = 4
        case (2, 8:)
            do 10 j = 1, 100
                if (j > 10) go to 20
                grade = grade + 1
10          continue
20          if (grade /= 10) error stop 11
        case (4:5, 6)
            block
                integer :: n
                n = 5
30              n = n + 50
                if (n < 100) go to 30
                grade = n
            end block
        case (:0)
            go to 40
            grade = 1000
40          grade = grade - 1
        case default
            grade = 7
        end select
    end function

    integer function nested(k)
        integer, intent(in) :: k
        nested = 100
        select case (k)
        case (1, 5:7, 11:)
            select case (k)
            case (1, 2:4)
                if (k == 1) go to 50
                nested = 0
50              nested = nested + 10
            case (6, 8:9)
                go to 60
60              nested = nested + 20
            case default
                nested = nested + 30
                go to 70
            end select
70          nested = nested + 1
            if (k == 6) go to 80
            go to 90
80          nested = nested + 5
90          if (k == 12) nested = nested + 1
        end select
    end function

    ! Labels in the ERR= and END= specifiers
    integer function parse(k, s)
        integer, intent(in) :: k
        character(len=*), intent(in) :: s
        integer :: ios
        parse = 0
        select case (k)
        case (1, 3:4, 9)
            read (s, *, err=100, end=110) parse
            go to 120
100         parse = -7
            go to 120
110         parse = -8
120         continue
        end select
    end function

    integer function letter(c)
        character, intent(in) :: c
        letter = 0
        select case (c)
        case ('q', 'a':'d')
            if (c >= 'a') go to 130
            return
130         letter = 1
        case ('e':'h', 'z')
            letter = 2
        end select
    end function

end program
