! A parameter in a #define that is not an identifier is reported (#19809)
#define F(1) x
program cpp_err76
print *, 1
end program
