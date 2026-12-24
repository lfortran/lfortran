! Substrings of character array sections of rank 2 and 3, and of sections with
! vector subscripts: the value has the shape of the section.
module string_section_rank2_01_mod
    implicit none
    type :: box_t
        integer :: id = 1
        character(len=5) :: label(2, 3)
    end type
    type :: word_t
        integer :: id = 1
        character(len=4) :: text = "wxyz"
    end type
contains
    subroutine fill(x)
        character(len=*), intent(out) :: x(:, :)
        integer :: i, j
        do j = 1, size(x, 2)
            do i = 1, size(x, 1)
                x(i, j) = achar(96 + i) // achar(48 + j) // "-" // achar(64 + i + 2 * j)
            end do
        end do
    end subroutine

    elemental logical function is_a(x)
        character(len=*), intent(in) :: x
        is_a = x == "a"
    end function

    subroutine check(x, expected)
        character(len=*), intent(in) :: x(:, :), expected(:, :)
        if (len(x) /= len(expected)) error stop 1
        if (any(shape(x) /= shape(expected))) error stop 2
        if (any(lbound(x) /= 1)) error stop 3
        if (any(x /= expected)) error stop 4
    end subroutine

    subroutine check_flat(x, n, expected)
        integer, intent(in) :: n
        character(len=*), intent(in) :: x(n), expected
        character(len=len(x) * n) :: all_x
        integer :: i
        do i = 1, n
            all_x((i - 1) * len(x) + 1:i * len(x)) = x(i)
        end do
        if (all_x /= expected) error stop 5
    end subroutine
end module

program string_section_rank2_01
    use string_section_rank2_01_mod
    implicit none
    character(len=*), parameter :: p(2, 2) = reshape(["pqr", "stu", "vwx", "yz!"], [2, 2])
    character(len=2), parameter :: q(2, 2) = p(:, :)(2:3)
    character(len=5) :: g(2, 3), c(0:1, -1:1, 2)
    character(len=2) :: h(2, 3)
    character(len=:), allocatable :: d(:, :), a(:, :)
    character(len=20) :: line
    type(box_t) :: box, boxes(2)
    type(word_t) :: words(3)
    integer :: k, n, v(2)

    call fill(g)
    k = 1
    n = 2
    v = [3, 1]

    ! value in an assignment and in expressions
    h = g(:, :)(1:2)
    if (any(h /= reshape(["a1", "b1", "a2", "b2", "a3", "b3"], [2, 3]))) error stop 6
    h = g(:, :)(k:n)
    if (any(h /= reshape(["a1", "b1", "a2", "b2", "a3", "b3"], [2, 3]))) error stop 7
    allocate(character(len=3) :: d(2, 3))
    d = g(:, :)(k + 1:n + 2)
    if (len(d) /= 3 .or. any(shape(d) /= [2, 3])) error stop 8
    if (d(2, 3) /= "3-H" .or. d(1, 2) /= "2-E") error stop 9
    if (count(g(:, :)(1:1) == "a") /= 3) error stop 10
    if (any(ichar(g(:, :)(2:2)) /= reshape([49, 49, 50, 50, 51, 51], [2, 3]))) error stop 11
    if (any(g(:, :)(1:1) // g(:, :)(n:n) /= h)) error stop 12
    if (size(g(:, :)(k:n)) /= 6 .or. any(shape(g(:, :)(1:2)) /= [2, 3])) error stop 13
    h(:, 1:2) = transpose(reshape(["11", "22", "33", "44"], [2, 2]))
    if (any(h(:, 1:2)(2:2) /= reshape(["1", "3", "2", "4"], [2, 2]))) error stop 14

    ! no start or no end
    if (any(g(:, :)(:2) /= g(:, :)(1:2))) error stop 15
    if (any(g(:, :)(4:) /= g(:, :)(4:5))) error stop 16

    ! strides, vector subscripts, scalar subscripts
    call check(g(2:1:-1, 3:1:-2)(1:n), reshape(["b3", "a3", "b1", "a1"], [2, 2]))
    call check(g(:, v)(1:n), reshape(["a3", "b3", "a1", "b1"], [2, 2]))
    call check(g([2, 1], v)(k:2), reshape(["b3", "a3", "b1", "a1"], [2, 2]))
    if (any(g(2, v)(1:2) /= ["b3", "b1"])) error stop 17
    if (any(g(2:2, 2:)(1:2) /= reshape(["b2", "b3"], [1, 2]))) error stop 18

    if (any(is_a(g(:, 2:)(1:1)) .neqv. reshape([.true., .false., .true., .false.], [2, 2]))) error stop 25

    ! rank 3 with other lower bounds
    call fill(c(:, :, 1))
    call fill(c(:, :, 2))
    c(1, 0, 2)(1:2) = "**"
    if (any(shape(c(:, :, :)(1:2)) /= [2, 3, 2])) error stop 19
    if (count(c(:, :, :)(1:2) == "**") /= 1) error stop 20
    call check(c(:, 0:, 2)(1:n), reshape(["a2", "**", "a3", "b3"], [2, 2]))
    call check(c(1, :, :)(1:1), reshape(["b", "b", "b", "b", "*", "b"], [3, 2]))

    ! allocatable variable and components
    allocate(character(len=5) :: a(2:3, 2))
    call fill(a)
    call check(a(:, :)(1:2), reshape(["a1", "b1", "a2", "b2"], [2, 2]))
    call check(a(3:3, :)(2:2), reshape(["1", "2"], [1, 2]))
    call fill(box%label)
    boxes(2) = box
    call check(box%label(:, 2:)(1:n), reshape(["a2", "b2", "a3", "b3"], [2, 2]))
    call check(boxes(2)%label(2:1:-1, v)(1:2), reshape(["b3", "a3", "b1", "a1"], [2, 2]))

    ! sequence association and output
    call check_flat(g(:, :)(1:2), 6, "a1b1a2b2a3b3")
    write(line, "(6a2)") g(:, :)(1:2)
    if (line /= "a1b1a2b2a3b3") error stop 21

    ! zero length and zero size
    if (len(g(:, :)(3:n)) /= 0 .or. size(g(:, :)(3:n)) /= 6) error stop 22
    if (any(g(:, :)(3:n) // "x" /= "x")) error stop 23
    if (size(g(:, 3:n)(1:2)) /= 0) error stop 24

    ! constants
    if (any(q /= reshape(["qr", "tu", "wx", "z!"], [2, 2]))) error stop 26
    if (any(p(2:1:-1, :)(1:1) /= reshape(["s", "p", "y", "v"], [2, 2]))) error stop 27
    h(:, 2:) = p(:, :)(2:3)
    if (any(h(:, 2:) /= reshape(["qr", "tu", "wx", "z!"], [2, 2]))) error stop 37
    associate (s => p(:, :)(1:2))
        if (any(s /= reshape(["pq", "st", "vw", "yz"], [2, 2]))) error stop 38
    end associate
    h(:, 2:) = "--"
    where (p(:, :)(1:1) > "s") h(:, 2:) = p(:, :)(2:3)
    if (any(h(:, 2:) /= reshape(["--", "--", "wx", "z!"], [2, 2]))) error stop 39
    c = "....."
    c(:, 0:, 1)(1:1) = p(:, :)(3:3)
    if (any(c(:, :, 1) /= reshape([".....", ".....", "r....", "u....", "x....", "!...."], [2, 3]))) error stop 40

    ! variable in an assignment
    g(:, :)(1:1) = "z"
    if (any(g(:, :)(1:2) /= reshape(["z1", "z1", "z2", "z2", "z3", "z3"], [2, 3]))) error stop 28
    h = "xy"
    g(:, v)(n:3) = h(:, 1:2)
    if (any(g(:, 1:3:2)(1:4) /= reshape(["zxyC", "zxyD", "zxyG", "zxyH"], [2, 2]))) error stop 29
    if (any(g(:, 2) /= ["z2-E ", "z2-F "])) error stop 30
    where (g(:, :)(4:4) == "C") g(:, :)(4:5) = "!!"
    if (count(g(:, :)(4:5) == "!!") /= 1 .or. g(1, 1) /= "zxy!!") error stop 31
    g(:, :)(1:2) = g(:, :)(2:3)
    if (g(1, 1) /= "xyy!!" .or. g(2, 2) /= "2--F ") error stop 32
    g(2, v)(4:5) = ["<>", "[]"]
    if (g(2, 1)(4:) /= "[]" .or. g(2, 3)(4:) /= "<>") error stop 33

    ! an intrinsic function whose result is an array
    h = reshape(["ab", "cd", "ef", "gh", "ij", "kl"], [2, 3])
    g(:, :)(4:5) = cshift(h, 1)
    if (g(1, 1)(4:) /= "cd" .or. g(2, 3)(4:) /= "ij") error stop 34
    g(2:1:-1, :)(1:2) = eoshift(h, 1, "--")
    if (g(2, 1)(:2) /= "cd" .or. g(1, 3)(:2) /= "--") error stop 35
    words%text(2:3) = cshift(["ab", "cd", "ef"], 1)
    if (any(words%text /= ["wcdz", "wefz", "wabz"])) error stop 36
    print *, "ok"
end program
