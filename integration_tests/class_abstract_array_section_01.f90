module class_abstract_array_section_01_mod
    implicit none

    type :: nested_t
        integer :: val = 0
    end type nested_t

    type, abstract :: particle_base
        integer :: i_elm = 0
        real(8) :: weight = 0.0d0
        integer :: arr(3) = 0
        type(nested_t) :: sub
        character(len=4) :: tag = "    "
        character(len=4) :: tag_arr(2) = "    "
    contains
        procedure(eval_if), deferred :: eval
    end type particle_base

    abstract interface
        integer function eval_if(this)
            import :: particle_base
            class(particle_base), intent(in) :: this
        end function eval_if
    end interface

    type, extends(particle_base) :: particle_small
        integer :: kind_id = 1
    contains
        procedure :: eval => eval_small
    end type particle_small

    type, extends(particle_base) :: particle_kinetic
        real(8) :: extra(64) = 0.0d0
    contains
        procedure :: eval => eval_kinetic
    end type particle_kinetic

    type :: particle_group
        class(particle_base), allocatable :: particles(:)
    end type particle_group

contains

    integer function eval_small(this)
        class(particle_small), intent(in) :: this
        eval_small = this%i_elm + this%kind_id
    end function eval_small

    integer function eval_kinetic(this)
        class(particle_kinetic), intent(in) :: this
        eval_kinetic = this%i_elm
    end function eval_kinetic

    subroutine check_poly_dummy(a, expected_i, expected_sum)
        class(particle_base), intent(in) :: a(:)
        integer, intent(in) :: expected_i(:)
        real(8), intent(in) :: expected_sum
        integer :: k(2)
        real(8) :: w
        k = a(2:4:2)%i_elm
        if (any(k /= expected_i)) error stop 101
        w = sum(a(:)%weight, mask=a(:)%i_elm > 0)
        if (abs(w - expected_sum) > 1.0d-12) error stop 102
    end subroutine check_poly_dummy

    subroutine check_int_in(vals, expected)
        integer, intent(in) :: vals(:)
        integer, intent(in) :: expected(:)
        if (size(vals) /= size(expected)) error stop 103
        if (any(vals /= expected)) error stop 104
    end subroutine check_int_in

    subroutine bump_int_inout(vals, delta)
        integer, intent(inout) :: vals(:)
        integer, intent(in) :: delta
        vals = vals + delta
    end subroutine bump_int_inout

end module class_abstract_array_section_01_mod

program class_abstract_array_section_01
    use class_abstract_array_section_01_mod
    implicit none

    class(particle_base), allocatable :: particles(:)
    class(particle_base), allocatable :: p2d(:,:)
    type(particle_group), allocatable :: groups(:)
    integer :: i, j, n_alive, n, d
    integer :: k2(2), k3(3), idx(2), m22(2, 2)
    integer, allocatable :: ridx(:), rk(:)
    real(8) :: w_alive
    character(len=4) :: tags(2)
    character(len=4), allocatable :: rtags(:)

    ! Allocate with extended type much larger than abstract base
    allocate(particle_kinetic :: particles(4))
    select type (particles)
    type is (particle_kinetic)
        do i = 1, 4
            particles(i)%i_elm = i
            particles(i)%weight = dble(i) * 1.5d0
            particles(i)%arr = [i, 10*i, 100*i]
            particles(i)%sub%val = 1000*i
            particles(i)%extra = dble(i) * 100.0d0
        end do
        particles(1)%tag = "p001"
        particles(2)%tag = "p002"
        particles(3)%tag = "p003"
        particles(4)%tag = "p004"
        particles(1)%tag_arr = ["a001", "b001"]
        particles(2)%tag_arr = ["a002", "b002"]
        particles(3)%tag_arr = ["a003", "b003"]
        particles(4)%tag_arr = ["a004", "b004"]
    class default
        error stop 1
    end select

    ! Count and masked sum on full section
    particles(2)%i_elm = 0
    n_alive = count(particles(:)%i_elm > 0)
    if (n_alive /= 3) error stop 2
    w_alive = sum(particles(:)%weight, mask=particles(:)%i_elm > 0)
    if (abs(w_alive - (1.5d0 + 4.5d0 + 6.0d0)) > 1.0d-12) error stop 3
    particles(2)%i_elm = 2

    ! Contiguous, strided, and reverse-strided reads
    k2 = particles(1:2)%i_elm
    if (any(k2 /= [1, 2])) error stop 4
    k2 = particles(2:4:2)%i_elm
    if (any(k2 /= [2, 4])) error stop 5
    k2 = particles(4:1:-2)%i_elm
    if (any(k2 /= [4, 2])) error stop 6

    ! Vector-subscript reads (constant, runtime index array, and expression)
    k2 = particles([1, 3])%i_elm
    if (any(k2 /= [1, 3])) error stop 7
    idx = [4, 2]
    k2 = particles(idx)%i_elm
    if (any(k2 /= [4, 2])) error stop 8
    idx = [1, 3]
    k2 = particles(idx + 1)%i_elm
    if (any(k2 /= [2, 4])) error stop 29

    ! Nested struct component and array component element reads
    k2 = particles(1:3:2)%sub%val
    if (any(k2 /= [1000, 3000])) error stop 9
    k2 = particles([2, 4])%sub%val
    if (any(k2 /= [2000, 4000])) error stop 10
    k2 = particles(2:4:2)%arr(2)
    if (any(k2 /= [20, 40])) error stop 11
    k2 = particles([1, 3])%arr(3)
    if (any(k2 /= [100, 300])) error stop 12

    ! Character component reads on section and vector subscript
    tags = particles(2:4:2)%tag
    if (tags(1) /= "p002" .or. tags(2) /= "p004") error stop 13
    tags = particles([3, 1])%tag
    if (tags(1) /= "p003" .or. tags(2) /= "p001") error stop 14

    ! Runtime-sized allocatable vector subscripts (exercises runtime allocation sizing)
    allocate(ridx(2), rk(2), rtags(2))
    ridx = [1, 3]
    rk = particles(ridx)%i_elm
    if (any(rk /= [1, 3])) error stop 35
    rk = particles(ridx)%sub%val
    if (any(rk /= [1000, 3000])) error stop 36
    rk = particles(ridx)%arr(2)
    if (any(rk /= [10, 30])) error stop 37
    rtags = particles(ridx)%tag
    if (rtags(1) /= "p001" .or. rtags(2) /= "p003") error stop 38
    rtags = particles(ridx)%tag_arr(2)
    if (rtags(1) /= "b001" .or. rtags(2) /= "b003") error stop 39

    ! Polymorphic dummy argument and component-section actual arguments
    call check_poly_dummy(particles, [2, 4], 15.0d0)
    call check_int_in(particles(2:4:2)%i_elm, [2, 4])
    call check_int_in(particles([1, 3])%i_elm, [1, 3])
    call bump_int_inout(particles(2:4:2)%i_elm, 10)
    if (any(particles(:)%i_elm /= [1, 12, 3, 14])) error stop 15
    particles(2:4:2)%i_elm = [2, 4]

    ! Runtime size, lbound, and ubound on polymorphic array section
    n = 4
    d = 1
    if (size(particles(1:n:2)) /= 2) error stop 40
    if (size(particles(1:n:2), dim=d) /= 2) error stop 16
    if (lbound(particles(2:n:2), dim=d) /= 1) error stop 30
    if (ubound(particles(2:n:2), dim=d) /= 2) error stop 31

    ! Scalar broadcast, character write, and WHERE on polymorphic sections
    particles(2:4:2)%tag = ["xxxx", "yyyy"]
    if (particles(2)%tag /= "xxxx" .or. particles(4)%tag /= "yyyy") error stop 32
    particles(1:3:2)%i_elm = 99
    if (any(particles(:)%i_elm /= [99, 2, 99, 4])) error stop 33
    particles([2, 4])%i_elm = 0
    where (particles(:)%i_elm > 0)
        particles(:)%weight = 10.0d0
    elsewhere
        particles(:)%weight = -1.0d0
    end where
    if (any(abs(particles(:)%weight - [10.0d0, -1.0d0, 10.0d0, -1.0d0]) > 1.0d-12)) error stop 34
    particles(:)%i_elm = [1, 2, 3, 4]

    ! Overlapping self-assignments (whole-array LHS, section LHS, and vector subscript)
    particles%i_elm = particles(4:1:-1)%i_elm
    if (any(particles(:)%i_elm /= [4, 3, 2, 1])) error stop 41
    particles%i_elm = particles(4:1:-1)%i_elm
    if (any(particles(:)%i_elm /= [1, 2, 3, 4])) error stop 42

    particles%sub%val = particles(4:1:-1)%sub%val
    if (any(particles(:)%sub%val /= [4000, 3000, 2000, 1000])) error stop 43
    particles%sub%val = particles(4:1:-1)%sub%val
    if (any(particles(:)%sub%val /= [1000, 2000, 3000, 4000])) error stop 44

    particles%arr(2) = particles(4:1:-1)%arr(2)
    if (any(particles(:)%arr(2) /= [40, 30, 20, 10])) error stop 45
    particles%arr(2) = particles(4:1:-1)%arr(2)
    if (any(particles(:)%arr(2) /= [10, 20, 30, 40])) error stop 46

    particles(2:4)%i_elm = particles(1:3)%i_elm
    k3 = particles(2:4)%i_elm
    if (any(k3 /= [1, 2, 3])) error stop 17

    particles(2:4)%sub%val = particles(1:3)%sub%val
    k3 = particles(2:4)%sub%val
    if (any(k3 /= [1000, 2000, 3000])) error stop 18

    particles(2:4)%arr(2) = particles(1:3)%arr(2)
    k3 = particles(2:4)%arr(2)
    if (any(k3 /= [10, 20, 30])) error stop 19

    particles([1, 3])%i_elm = [10, 30]
    particles([1, 3])%i_elm = particles([3, 1])%i_elm
    k2 = particles([1, 3])%i_elm
    if (any(k2 /= [30, 10])) error stop 20

    particles([1, 3])%arr(2) = [111, 333]
    particles([1, 3])%arr(2) = particles([3, 1])%arr(2)
    k2 = particles([1, 3])%arr(2)
    if (any(k2 /= [333, 111])) error stop 21

    ! Verify extended-type extra components are intact
    select type (particles)
    type is (particle_kinetic)
        do i = 1, 4
            if (any(abs(particles(i)%extra - dble(i) * 100.0d0) > 1.0d-12)) error stop 22
        end do
    class default
        error stop 23
    end select

    ! 2D polymorphic array sections and vector-subscripted elements
    allocate(particle_kinetic :: p2d(3, 3))
    do j = 1, 3
        do i = 1, 3
            p2d(i, j)%i_elm = 10*i + j
        end do
    end do
    k2 = p2d(2, 2:3)%i_elm
    if (any(k2 /= [22, 23])) error stop 24
    m22 = p2d(1:2, 2:3)%i_elm
    if (any(m22 /= reshape([12, 22, 13, 23], [2, 2]))) error stop 25
    k2 = p2d([1, 3], 2)%i_elm
    if (any(k2 /= [12, 32])) error stop 26

    ! Container holding polymorphic allocatable arrays with different dynamic types
    allocate(groups(2))
    allocate(particle_small :: groups(1)%particles(3))
    groups(1)%particles%i_elm = [1, 0, 2]
    groups(1)%particles%weight = [2.0d0, 5.0d0, 3.0d0]
    allocate(particle_kinetic :: groups(2)%particles(3))
    groups(2)%particles%i_elm = [0, 4, 0]
    groups(2)%particles%weight = [7.0d0, 9.0d0, 11.0d0]

    do i = 1, size(groups)
        n_alive = count(groups(i)%particles(:)%i_elm > 0)
        w_alive = sum(groups(i)%particles(:)%weight, &
            mask=groups(i)%particles(:)%i_elm > 0)
        if (i == 1) then
            if (n_alive /= 2 .or. abs(w_alive - 5.0d0) > 1.0d-12) error stop 27
        else
            if (n_alive /= 1 .or. abs(w_alive - 9.0d0) > 1.0d-12) error stop 28
        end if
    end do

    print *, "ok"
end program class_abstract_array_section_01
