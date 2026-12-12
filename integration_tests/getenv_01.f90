! GETENV is a GNU extension subroutine equivalent to GET_ENVIRONMENT_VARIABLE(NAME, VALUE).
module getenv_01_shadow_mod
    implicit none
contains
    subroutine test_shadow()
        character(len=16) :: s
        s = ""
        call getenv("PATH", s)
        if (s /= "user_shadow") error stop 15
    contains
        subroutine getenv(k, v)
            character(len=*), intent(in) :: k
            character(len=*), intent(out) :: v
            if (k /= "PATH") error stop 16
            v = "user_shadow"
        end subroutine getenv
    end subroutine test_shadow
end module getenv_01_shadow_mod

program getenv_01
    use getenv_01_shadow_mod, only: test_shadow
    implicit none
    intrinsic :: getenv
    character(len=16) :: name_padded
    character(len=4) :: short_val, short_ref
    character(len=256) :: val, fixed_ref, arr(2)
    character(:), allocatable :: ref, alloc_val
    integer :: ref_len, stat
    type :: box
        character(len=256) :: field
    end type
    type(box) :: b

    call get_environment_variable("PATH", length=ref_len, status=stat)
    if (stat /= 0) error stop 1
    if (ref_len <= 0) error stop 2

    allocate(character(len=ref_len) :: ref, alloc_val)
    call get_environment_variable("PATH", ref)
    call get_environment_variable("PATH", fixed_ref)

    ! Positional call into exact-length allocatable character
    call getenv("PATH", alloc_val)
    if (alloc_val /= ref) error stop 3

    ! Blank-padding when value is longer than the environment variable
    call test_padded(ref_len, ref)

    ! Keyword arguments in both orders and mixed case
    alloc_val = repeat("!", len(alloc_val))
    call GetEnv(name="PATH", value=alloc_val)
    if (alloc_val /= ref) error stop 6

    alloc_val = repeat("!", len(alloc_val))
    call getenv(value=alloc_val, name="PATH")
    if (alloc_val /= ref) error stop 7

    ! Trailing blanks in NAME are insignificant
    name_padded = "PATH"
    alloc_val = repeat("!", len(alloc_val))
    call getenv(name_padded, alloc_val)
    if (alloc_val /= ref) error stop 8

    ! Unset variable fills VALUE with blanks
    val = repeat("X", len(val))
    call getenv("LFORTRAN_NONEXISTENT_VAR_17327", val)
    if (val /= "") error stop 9

    ! Truncation into a shorter fixed-length string
    short_val = "XXXX"
    call getenv("PATH", short_val)
    call get_environment_variable("PATH", short_ref)
    if (short_val /= short_ref) error stop 10

    ! Character substring target
    val = repeat("!", len(val))
    call getenv("PATH", val(2:5))
    if (val(1:1) /= "!" .or. val(2:5) /= short_ref .or. &
        val(6:6) /= "!") error stop 11

    ! Character array element and derived-type component targets
    arr = repeat("!", len(arr(1)))
    call getenv("PATH", arr(2))
    if (arr(1) /= repeat("!", len(arr(1))) .or. arr(2) /= fixed_ref) error stop 12

    b%field = repeat("!", len(b%field))
    call getenv("PATH", b%field)
    if (b%field /= fixed_ref) error stop 13

    ! Assumed-length dummy argument target
    val = repeat("!", len(val))
    call fetch_env("PATH", val)
    if (val /= fixed_ref) error stop 14

    ! User-defined subroutine named getenv shadows the intrinsic
    call test_shadow()

    print *, "ok"
contains
    subroutine test_padded(n, expected)
        integer, intent(in) :: n
        character(len=*), intent(in) :: expected
        character(len=n + 10) :: buf
        buf = repeat("X", len(buf))
        CALL GETENV("PATH", buf)
        if (buf(1:n) /= expected) error stop 4
        if (buf(n + 1:) /= "") error stop 5
    end subroutine test_padded

    subroutine fetch_env(k, v)
        character(len=*), intent(in) :: k
        character(len=*), intent(out) :: v
        call getenv(k, v)
    end subroutine fetch_env
end program getenv_01
