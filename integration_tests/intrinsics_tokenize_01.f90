program intrinsics_tokenize_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    character(:), allocatable :: tokens(:), sep(:)
    character(:), allocatable :: dyn_str, dyn_set
    integer, allocatable :: first(:), last(:)
    integer(int64), allocatable :: first64(:), last64(:)
    integer(int16), allocatable :: first16(:), last16(:)
    integer(int8), allocatable :: first8(:), last8(:)
    integer :: n_pure

    ! 1. Basic Form 1 with keyword arguments (issue #19471)
    call tokenize(string="my string", set=" ", tokens=tokens)
    if (.not. allocated(tokens)) error stop 1
    if (size(tokens) /= 2) error stop 2
    if (lbound(tokens, 1) /= 1 .or. ubound(tokens, 1) /= 2) error stop 3
    if (len(tokens) /= 6) error stop 4
    if (tokens(1) /= "my    ") error stop 5
    if (tokens(2) /= "string") error stop 6

    ! 2. Form 1 positional with separator and multiple delimiters in SET
    call tokenize("apple,banana;orange grape", ",; ", tokens, sep)
    if (size(tokens) /= 4) error stop 7
    if (len(tokens) /= 6) error stop 8
    if (tokens(1) /= "apple ") error stop 9
    if (tokens(2) /= "banana") error stop 10
    if (tokens(3) /= "orange") error stop 11
    if (tokens(4) /= "grape ") error stop 12
    if (.not. allocated(sep)) error stop 13
    if (size(sep) /= 3) error stop 14
    if (len(sep) /= 1) error stop 15
    if (sep(1) /= "," .or. sep(2) /= ";" .or. sep(3) /= " ") error stop 16

    ! 3. Form 1 keyword arguments in arbitrary order
    call tokenize(separator=sep, tokens=tokens, set=",-", string="a,bb-ccc")
    if (size(tokens) /= 3 .or. len(tokens) /= 3) error stop 17
    if (tokens(1) /= "a  " .or. tokens(2) /= "bb " .or. tokens(3) /= "ccc") error stop 18
    if (size(sep) /= 2 .or. len(sep) /= 1) error stop 19
    if (sep(1) /= "," .or. sep(2) /= "-") error stop 20

    ! 4. Form 1 mixed positional and keyword arguments
    call tokenize("x:yy", ":", tokens, separator=sep)
    if (size(tokens) /= 2 .or. len(tokens) /= 2) error stop 21
    if (tokens(1) /= "x " .or. tokens(2) /= "yy") error stop 22
    if (size(sep) /= 1 .or. sep(1) /= ":") error stop 23

    ! 5. Edge case: LEN(STRING) == 0
    call tokenize("", ",", tokens, sep)
    if (.not. allocated(tokens)) error stop 24
    if (size(tokens) /= 0 .or. len(tokens) /= 0) error stop 25
    if (lbound(tokens, 1) /= 1 .or. ubound(tokens, 1) /= 0) error stop 26
    if (.not. allocated(sep)) error stop 27
    if (size(sep) /= 0 .or. len(sep) /= 1) error stop 28
    if (lbound(sep, 1) /= 1 .or. ubound(sep, 1) /= 0) error stop 29

    ! 6. Edge case: LEN(SET) == 0
    call tokenize("hello", "", tokens, sep)
    if (size(tokens) /= 1 .or. len(tokens) /= 5) error stop 30
    if (tokens(1) /= "hello") error stop 31
    if (size(sep) /= 0 .or. len(sep) /= 1) error stop 32

    ! 7. Edge case: no delimiter present in STRING
    call tokenize("hello", ",;", tokens, sep)
    if (size(tokens) /= 1 .or. len(tokens) /= 5) error stop 33
    if (tokens(1) /= "hello") error stop 34
    if (size(sep) /= 0 .or. len(sep) /= 1) error stop 35

    ! 8. Edge case: leading, consecutive, and trailing delimiters
    call tokenize(",a,,b,", ",", tokens, sep)
    if (size(tokens) /= 5 .or. len(tokens) /= 1) error stop 36
    if (tokens(1) /= " " .or. tokens(2) /= "a" .or. tokens(3) /= " " &
        .or. tokens(4) /= "b" .or. tokens(5) /= " ") error stop 37
    if (size(sep) /= 4 .or. len(sep) /= 1) error stop 38
    if (sep(1) /= "," .or. sep(2) /= "," .or. sep(3) /= "," .or. sep(4) /= ",") error stop 39

    ! 9. Edge case: string consisting solely of delimiters
    call tokenize(",", ",", tokens, sep)
    if (size(tokens) /= 2 .or. len(tokens) /= 0) error stop 40
    if (size(sep) /= 1 .or. len(sep) /= 1 .or. sep(1) /= ",") error stop 41

    ! 10. Already-allocated outputs with non-default lower bounds
    deallocate(tokens, sep)
    allocate(character(len=10) :: tokens(-3:5))
    allocate(character(len=4) :: sep(-1:2))
    call tokenize("p;q", ";", tokens, sep)
    if (lbound(tokens, 1) /= 1 .or. ubound(tokens, 1) /= 2) error stop 42
    if (len(tokens) /= 1 .or. tokens(1) /= "p" .or. tokens(2) /= "q") error stop 43
    if (lbound(sep, 1) /= 1 .or. ubound(sep, 1) /= 1) error stop 44
    if (len(sep) /= 1 .or. sep(1) /= ";") error stop 45

    ! 11. Allocatable scalar STRING and SET expressions
    dyn_str = "one/two/three"
    dyn_set = "/"
    call tokenize(dyn_str, dyn_set, tokens)
    if (size(tokens) /= 3 .or. len(tokens) /= 5) error stop 46
    if (tokens(1) /= "one  " .or. tokens(2) /= "two  " .or. tokens(3) /= "three") error stop 47

    ! 12. Form 2 positional
    call tokenize("apple,banana;orange grape", ",; ", first, last)
    if (.not. allocated(first) .or. .not. allocated(last)) error stop 48
    if (size(first) /= 4 .or. size(last) /= 4) error stop 49
    if (any(first /= [1, 7, 14, 21])) error stop 50
    if (any(last /= [5, 12, 19, 25])) error stop 51

    ! 13. Form 2 keyword arguments in arbitrary order with empty tokens
    call tokenize(last=last, first=first, set=",", string=",a,,b,")
    if (size(first) /= 5 .or. size(last) /= 5) error stop 52
    if (any(first /= [1, 2, 4, 5, 7])) error stop 53
    if (any(last /= [0, 2, 3, 5, 6])) error stop 54

    ! 14. Form 2 mixed positional and keyword
    call tokenize("a,b", ",", first, last=last)
    if (size(first) /= 2 .or. any(first /= [1, 3]) .or. any(last /= [1, 3])) error stop 55

    ! 15. Form 2 edge case: LEN(STRING) == 0
    call tokenize("", ",", first, last)
    if (.not. allocated(first) .or. .not. allocated(last)) error stop 56
    if (size(first) /= 0 .or. size(last) /= 0) error stop 57
    if (lbound(first, 1) /= 1 .or. ubound(first, 1) /= 0) error stop 58
    if (lbound(last, 1) /= 1 .or. ubound(last, 1) /= 0) error stop 59

    ! 16. Form 2 edge case: LEN(SET) == 0 and single delimiter
    call tokenize("abc", "", first, last)
    if (size(first) /= 1 .or. first(1) /= 1 .or. last(1) /= 3) error stop 60
    call tokenize(",", ",", first, last)
    if (size(first) /= 2 .or. any(first /= [1, 2]) .or. any(last /= [0, 1])) error stop 61

    ! 17. Form 2 non-default integer kinds (int64, int16, int8, and mixed kinds)
    call tokenize("ab:cde:f", ":", first64, last64)
    if (size(first64) /= 3 .or. any(first64 /= [1_int64, 4_int64, 8_int64])) error stop 62
    if (size(last64) /= 3 .or. any(last64 /= [2_int64, 6_int64, 8_int64])) error stop 63

    call tokenize("ab:cde:f", ":", first16, last16)
    if (size(first16) /= 3 .or. any(first16 /= [1_int16, 4_int16, 8_int16])) error stop 64
    if (size(last16) /= 3 .or. any(last16 /= [2_int16, 6_int16, 8_int16])) error stop 65

    call tokenize("ab:cde:f", ":", first8, last8)
    if (size(first8) /= 3 .or. any(first8 /= [1_int8, 4_int8, 8_int8])) error stop 66
    if (size(last8) /= 3 .or. any(last8 /= [2_int8, 6_int8, 8_int8])) error stop 67

    call tokenize("ab:cde", ":", first64, last)
    if (size(first64) /= 2 .or. any(first64 /= [1_int64, 4_int64])) error stop 68
    if (size(last) /= 2 .or. any(last /= [2_int32, 6_int32])) error stop 69

    ! 18. Form 2 already-allocated with non-default lower bounds
    deallocate(first, last)
    allocate(first(-4:0), last(-2:3))
    call tokenize("hi there", " ", first, last)
    if (lbound(first, 1) /= 1 .or. ubound(first, 1) /= 2) error stop 70
    if (lbound(last, 1) /= 1 .or. ubound(last, 1) /= 2) error stop 71
    if (any(first /= [1, 4]) .or. any(last /= [2, 8])) error stop 72

    ! 19. PURE procedure calls (both forms)
    call pure_tokenize_wrapper("alpha,beta,gamma", ",", tokens)
    if (size(tokens) /= 3 .or. len(tokens) /= 5) error stop 73
    if (tokens(1) /= "alpha" .or. tokens(2) /= "beta " .or. tokens(3) /= "gamma") error stop 74

    n_pure = pure_count_tokens("one;two;three;four", ";")
    if (n_pure /= 4) error stop 75

    print *, "ok"

contains

    pure subroutine pure_tokenize_wrapper(s, d, out_tokens)
        character(*), intent(in) :: s, d
        character(:), allocatable, intent(out) :: out_tokens(:)
        call tokenize(s, d, out_tokens)
    end subroutine pure_tokenize_wrapper

    pure integer function pure_count_tokens(s, d) result(n)
        character(*), intent(in) :: s, d
        integer, allocatable :: f(:), l(:)
        call tokenize(s, d, f, l)
        n = size(f)
    end function pure_count_tokens

end program intrinsics_tokenize_01
