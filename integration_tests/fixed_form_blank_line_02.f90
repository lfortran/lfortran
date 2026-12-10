 	
      program fixed_form_blank_line_02
      implicit none
      integer i, s, x, y
      character(len=72) str1, str2
      character(len=3) tab_str

c     Blank lines with 0..7 spaces + TAB inside a labeled DO loop
      s = 0
      do 100 i = 1, 3
	
 	
  	 
   	  
    	 
     	 
      	
       	 	
         s = s + i
 	! tab-indented comment after 1 space
    	! tab-indented comment after 4 spaces
     	! tab-indented comment after 5 spaces
      	! tab-indented comment after 6 spaces
 100	continue
      if (s /= 6) error stop 1

c     Blank lines with spaces + TAB outside loops
    	 
      	 
      x = 10
 	
      y = 20
     	
      if (x + y /= 30) error stop 2

c     Blank lines with spaces + TAB between continuation lines
      x = 1 +
    	 
     	
      	
     +    2 +
	1 3 +
 	2 4 +
     	3 5
      if (x /= 15) error stop 3

c     Tab-formatted statements with 0, 1, 4, 5, 6 leading spaces
	x = 1
 	x = x + 2
    	x = x + 3
     	x = x + 4
      	x = x + 5
      if (x /= 15) error stop 4

c     Blank line with 4 or 5 spaces + TAB inside a continued string
      str1 = 'ab
    	 
     +cd'
      str2 = 'ab
     	
     +cd'
      if (len_trim(str1) /= 60) error stop 5
      if (str1 /= str2) error stop 6

c     Literal TAB inside a character string must be preserved
      tab_str = 'a	b'
      if (ichar(tab_str(2:2)) /= 9) error stop 7

    	 
      end
 	