program select_type_81
    implicit none

    type :: base
        integer :: x = 7
    end type

    type, extends(base) :: child
        integer :: y = 11
    end type

    type(base), target :: b1, b2
    type(child), target :: c1, c2
    type(base), pointer :: bp1, bp2
    type(child), pointer :: cp1, cp2
    class(base), pointer :: cbp1, cbp2, bp_sel
    class(*), pointer :: up
    class(*), allocatable, target :: uat

    integer, target :: i1 = 42, i2 = 42
    integer, pointer :: ip1, ip2
    real, target :: r1 = 3.5, r2 = 3.5
    real, pointer :: rp1, rp2
    logical, target :: l1 = .true., l2 = .true.
    logical, pointer :: lp1, lp2
    character(len=5), target :: s1 = "hello", s2 = "hello"
    character(len=:), pointer :: sp1, sp2

    integer, target :: ia1(3) = [1, 2, 3], ia2(3) = [1, 2, 3]
    integer, pointer :: iap1(:), iap2(:)
    type(base), target :: ba1(2), ba2(2)
    type(base), pointer :: bap1(:), bap2(:)
    class(*), pointer :: up_arr(:)

    bp1 => b1
    bp2 => b2
    cp1 => c1
    cp2 => c2
    cbp1 => c1
    cbp2 => c2
    ip1 => i1
    ip2 => i2
    rp1 => r1
    rp2 => r2
    lp1 => l1
    lp2 => l2
    sp1 => s1
    sp2 => s2

    ! 1. select type with pointer-returning function selector
    select type (pval => get_base_ptr())
    type is (base)
        if (.not. associated(bp1, pval)) error stop 1
        if (associated(bp2, pval)) error stop 2
    class default
        error stop 3
    end select

    select type (pval => get_int_ptr())
    type is (integer)
        if (.not. associated(ip1, pval)) error stop 4
        if (associated(ip2, pval)) error stop 5
    class default
        error stop 6
    end select

    select type (pval => get_char_ptr())
    type is (character(*))
        if (.not. associated(sp1, pval)) error stop 7
        if (associated(sp2, pval)) error stop 8
    class default
        error stop 9
    end select

    ! 2. select type with class(*), pointer selector across derived & intrinsic types
    up => b1
    select type (pval => up)
    type is (base)
        if (.not. associated(bp1, pval)) error stop 10
        if (associated(bp2, pval)) error stop 11
    class default
        error stop 12
    end select

    up => c1
    select type (pval => up)
    class is (base)
        if (.not. associated(cbp1, pval)) error stop 13
        if (associated(cbp2, pval)) error stop 14
    class default
        error stop 15
    end select

    select type (pval => up)
    type is (child)
        if (.not. associated(cp1, pval)) error stop 16
        if (associated(cp2, pval)) error stop 17
    class default
        error stop 18
    end select

    up => i1
    select type (pval => up)
    type is (integer)
        if (.not. associated(ip1, pval)) error stop 19
        if (associated(ip2, pval)) error stop 20
    class default
        error stop 21
    end select

    up => r1
    select type (pval => up)
    type is (real)
        if (.not. associated(rp1, pval)) error stop 22
        if (associated(rp2, pval)) error stop 23
    class default
        error stop 24
    end select

    up => l1
    select type (pval => up)
    type is (logical)
        if (.not. associated(lp1, pval)) error stop 25
        if (associated(lp2, pval)) error stop 26
    class default
        error stop 27
    end select

    up => s1
    select type (pval => up)
    type is (character(*))
        if (.not. associated(sp1, pval)) error stop 28
        if (associated(sp2, pval)) error stop 29
    class default
        error stop 30
    end select

    ! 3. select type with class(*), allocatable, target selector
    allocate(uat, source=b1)
    select type (pval => uat)
    type is (base)
        if (associated(bp1, pval)) error stop 31
        bp1 => pval
        if (.not. associated(bp1, pval)) error stop 32
    class default
        error stop 33
    end select
    bp1 => b1
    deallocate(uat)

    allocate(uat, source=i1)
    select type (pval => uat)
    type is (integer)
        if (associated(ip1, pval)) error stop 34
    class default
        error stop 35
    end select
    deallocate(uat)

    ! 4. select type without associate-name
    bp_sel => c1
    select type (bp_sel)
    type is (child)
        if (.not. associated(cp1, bp_sel)) error stop 36
        if (associated(cp2, bp_sel)) error stop 37
    class default
        error stop 38
    end select

    select type (bp_sel)
    class is (child)
        if (.not. associated(cbp1, bp_sel)) error stop 39
        if (associated(cbp2, bp_sel)) error stop 40
    class default
        error stop 41
    end select

    up => i1
    select type (up)
    type is (integer)
        if (.not. associated(ip1, up)) error stop 42
        if (associated(ip2, up)) error stop 43
    class default
        error stop 44
    end select

    ! 5. select type with array pointer selector
    iap1 => ia1
    iap2 => ia2
    up_arr => ia1
    select type (pval => up_arr)
    type is (integer)
        if (.not. associated(iap1, pval)) error stop 45
        if (associated(iap2, pval)) error stop 46
    class default
        error stop 47
    end select

    bap1 => ba1
    bap2 => ba2
    up_arr => ba1
    select type (pval => up_arr)
    type is (base)
        if (.not. associated(bap1, pval)) error stop 48
        if (associated(bap2, pval)) error stop 49
    class default
        error stop 50
    end select

    ! 6. ASSOCIATE with target variable, pointer variable, and nested associate
    associate (a => b1)
        if (.not. associated(bp1, a)) error stop 51
        if (associated(bp2, a)) error stop 52
        associate (a2 => a)
            if (.not. associated(bp1, a2)) error stop 53
            if (associated(bp2, a2)) error stop 54
        end associate
    end associate

    associate (a => bp1)
        if (.not. associated(bp1, a)) error stop 55
        if (associated(bp2, a)) error stop 56
    end associate

    up => b1
    select type (pval => up)
    type is (base)
        associate (a => pval)
            if (.not. associated(bp1, a)) error stop 57
            if (associated(bp2, a)) error stop 58
        end associate
    class default
        error stop 59
    end select

    print *, "ok"
contains

    function get_base_ptr() result(res)
        class(*), pointer :: res
        res => b1
    end function

    function get_int_ptr() result(res)
        class(*), pointer :: res
        res => i1
    end function

    function get_char_ptr() result(res)
        class(*), pointer :: res
        res => s1
    end function

end program select_type_81
