! Arithmetic IF with EQUIVALENCE, pointer, and allocatable scalar variables.
program arithmetic_if_06
    implicit none
    integer :: a, branch
    real :: b
    equivalence (a, b)

    integer, target :: ti
    real, target :: tr
    integer, pointer :: pi
    real, pointer :: pr

    integer, allocatable :: ai
    real(8), allocatable :: ar

    ! EQUIVALENCE-d integer: negative, zero, positive
    a = -5
    branch = 0
    if (a) 10, 20, 30
10  branch = -1
    go to 40
20  branch = 0
    go to 40
30  branch = 1
40  continue
    if (branch /= -1) error stop

    a = 0
    branch = 99
    if (a) 11, 21, 31
11  branch = -1
    go to 41
21  branch = 0
    go to 41
31  branch = 1
41  continue
    if (branch /= 0) error stop

    a = 3
    branch = 0
    if (a) 12, 22, 32
12  branch = -1
    go to 42
22  branch = 0
    go to 42
32  branch = 1
42  continue
    if (branch /= 1) error stop

    ! EQUIVALENCE-d real: negative, zero, positive
    b = -2.5
    branch = 0
    if (b) 13, 23, 33
13  branch = -1
    go to 43
23  branch = 0
    go to 43
33  branch = 1
43  continue
    if (branch /= -1) error stop

    b = 0.0
    branch = 99
    if (b) 14, 24, 34
14  branch = -1
    go to 44
24  branch = 0
    go to 44
34  branch = 1
44  continue
    if (branch /= 0) error stop

    b = 4.25
    branch = 0
    if (b) 15, 25, 35
15  branch = -1
    go to 45
25  branch = 0
    go to 45
35  branch = 1
45  continue
    if (branch /= 1) error stop

    ! Pointer integer and real
    ti = -7
    pi => ti
    branch = 0
    if (pi) 50, 51, 52
50  branch = -1
    go to 53
51  branch = 0
    go to 53
52  branch = 1
53  continue
    if (branch /= -1) error stop

    ti = 0
    branch = 99
    if (pi) 54, 55, 56
54  branch = -1
    go to 57
55  branch = 0
    go to 57
56  branch = 1
57  continue
    if (branch /= 0) error stop

    tr = 1.5
    pr => tr
    branch = 0
    if (pr) 58, 59, 60
58  branch = -1
    go to 61
59  branch = 0
    go to 61
60  branch = 1
61  continue
    if (branch /= 1) error stop

    ! Allocatable scalar integer and real(8)
    allocate(ai)
    ai = 9
    branch = 0
    if (ai) 70, 71, 72
70  branch = -1
    go to 73
71  branch = 0
    go to 73
72  branch = 1
73  continue
    if (branch /= 1) error stop

    allocate(ar)
    ar = -0.125d0
    branch = 0
    if (ar) 74, 75, 76
74  branch = -1
    go to 77
75  branch = 0
    go to 77
76  branch = 1
77  continue
    if (branch /= -1) error stop

    ar = 0.0d0
    branch = 99
    if (ar) 78, 79, 80
78  branch = -1
    go to 81
79  branch = 0
    go to 81
80  branch = 1
81  continue
    if (branch /= 0) error stop

    deallocate(ai, ar)
    print *, "ok"
end program
