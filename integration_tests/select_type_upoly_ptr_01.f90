module select_type_upoly_ptr_01_mod
    implicit none

    type :: String
        character(:), allocatable :: s
    end type

    type :: Base
        integer :: id = 0
    end type

    type, extends(Base) :: Derived
        character(:), allocatable :: s
    end type

contains

    subroutine copy_upoly(src, dst)
        class(*), intent(in) :: src
        class(*), allocatable, intent(out) :: dst
        allocate(dst, source=src)
    end subroutine

    subroutine take_string(src, out_s)
        type(String), intent(in) :: src
        character(:), allocatable, intent(out) :: out_s
        out_s = src%s
    end subroutine

    subroutine copy_base(src, dst)
        class(Base), intent(in) :: src
        class(Base), allocatable, intent(out) :: dst
        allocate(dst, source=src)
    end subroutine

end module

program select_type_upoly_ptr_01
    use select_type_upoly_ptr_01_mod
    implicit none

    class(*), allocatable, target :: src
    class(*), pointer :: q
    class(*), allocatable :: dst1, dst2, dst3, dst4, dst5, dst6
    type(String) :: s_copy
    character(:), allocatable :: out_s

    class(Base), allocatable, target :: bsrc
    class(Base), pointer :: bq
    class(Base), allocatable :: bdst1, bdst2, bdst3

    src = String('default')
    q => src

    ! Case 1: passing class(*), pointer directly to class(*) dummy
    call copy_upoly(q, dst1)
    select type (dst1)
    type is (String)
        if (len(dst1%s) /= 7 .or. dst1%s /= 'default') error stop 1
    class default
        error stop 2
    end select

    ! Case 2: passing q inside select type (q) / type is (String) to class(*) dummy
    select type (q)
    type is (String)
        call copy_upoly(q, dst2)
    class default
        error stop 3
    end select
    select type (dst2)
    type is (String)
        if (len(dst2%s) /= 7 .or. dst2%s /= 'default') error stop 4
    class default
        error stop 5
    end select

    ! Case 3: inline allocate(dst3, source=q) inside select type (q) / type is (String)
    select type (q)
    type is (String)
        allocate(dst3, source=q)
    class default
        error stop 6
    end select
    select type (dst3)
    type is (String)
        if (len(dst3%s) /= 7 .or. dst3%s /= 'default') error stop 7
    class default
        error stop 8
    end select

    ! Case 4: select type (x => q) / type is (String) with class(*) dummy and inline allocate
    select type (x => q)
    type is (String)
        call copy_upoly(x, dst4)
        allocate(dst5, source=x)
    class default
        error stop 9
    end select
    select type (dst4)
    type is (String)
        if (len(dst4%s) /= 7 .or. dst4%s /= 'default') error stop 10
    class default
        error stop 11
    end select
    select type (dst5)
    type is (String)
        if (len(dst5%s) /= 7 .or. dst5%s /= 'default') error stop 12
    class default
        error stop 13
    end select

    ! Case 5: passing q to concrete type(String) dummy, struct assignment, and class(*) assignment
    select type (q)
    type is (String)
        call take_string(q, out_s)
        if (len(out_s) /= 7 .or. out_s /= 'default') error stop 14
        s_copy = q
        if (len(s_copy%s) /= 7 .or. s_copy%s /= 'default') error stop 15
        dst6 = q
    class default
        error stop 16
    end select
    select type (dst6)
    type is (String)
        if (len(dst6%s) /= 7 .or. dst6%s /= 'default') error stop 17
    class default
        error stop 18
    end select

    ! Case 6: class(Base), pointer inside select type (bq) and (bx => bq) / type is (Derived)
    allocate(bsrc, source=Derived(42, 'hello'))
    bq => bsrc
    select type (bq)
    type is (Derived)
        call copy_base(bq, bdst1)
        allocate(bdst2, source=bq)
    class default
        error stop 19
    end select
    select type (bdst1)
    type is (Derived)
        if (bdst1%id /= 42 .or. len(bdst1%s) /= 5 .or. bdst1%s /= 'hello') error stop 20
    class default
        error stop 21
    end select
    select type (bdst2)
    type is (Derived)
        if (bdst2%id /= 42 .or. len(bdst2%s) /= 5 .or. bdst2%s /= 'hello') error stop 22
    class default
        error stop 23
    end select

    select type (bx => bq)
    type is (Derived)
        call copy_base(bx, bdst3)
    class default
        error stop 24
    end select
    select type (bdst3)
    type is (Derived)
        if (bdst3%id /= 42 .or. len(bdst3%s) /= 5 .or. bdst3%s /= 'hello') error stop 25
    class default
        error stop 26
    end select

    print *, 'ok'
end program
