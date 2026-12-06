program unterminated_comment_05
! An unterminated comment in the parameter list of a #define is reported at
! its start (#19809)
#define F(a /* unterminated comment starts here
    print *, 1
end program unterminated_comment_05
