! Of the argument list functions `%VAL`, `%REF` and `%LOC`, only `%VAL` is
! supported.
subroutine percent_val_02(x)
    real :: x
    call f(%ref(x))  ! {Error}
    call f(%Loc(x))  ! {Error}
    x = g(%ref(x))  ! {Error}
end subroutine
