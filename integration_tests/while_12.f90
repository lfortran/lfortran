      PROGRAM WHILE_12
C     DO <LABEL> WHILE IN FIXED FORM
      INTEGER I, J, N, L
      REAL DO90WHILE(3)
      CHARACTER*8 S
C     THE LABEL IS ON A CONTINUE
      S = 'abc'
      I = LEN(S) + 1
      DO 10 WHILE (S(I-1:I-1).EQ.' ' .AND. I.GE.3)
        I = I - 1
 10   CONTINUE
      IF (I.NE.4) ERROR STOP 1
C     A BRANCH TO THE LABEL STARTS THE NEXT ITERATION
      I = 0
      N = 0
      DO 20, WHILE (I .LT. 5)
        I = I + 1
        IF (I.EQ.3) GO TO 20
        N = N + I
   20 CONTINUE
      IF (N.NE.12) ERROR STOP 2
C     THE TERMINAL STATEMENT IS NOT A CONTINUE
      I = 0
      N = 0
      DO30WHILE(I.LT.4)
        I = I + 1
   30 N = N + I
      IF (N.NE.10) ERROR STOP 3
C     END DO
      I = 0
      DO 40 WHILE (I.LT.4)
        I = I + 1
        IF (I.EQ.2) GOTO 40
        N = N + 1
   40 END DO
      IF (N.NE.13) ERROR STOP 4
C     THE LOOPS SHARE THE TERMINAL STATEMENT
      N = 0
      DO 50 I = 1, 3
        J = 0
        DO 50 WHILE (J.LT.I)
          J = J + 1
          IF (J.EQ.2) GO TO 50
          N = N + 10*I + J
   50 CONTINUE
      IF (N.NE.96) ERROR STOP 5
      N = 0
      I = 0
      DO 60 WHILE (I.LT.3)
        I = I + 1
        DO 60 J = 1, I
          IF (J.EQ.2) GO TO 60
          N = N + 10*I + J
   60 CONTINUE
      IF (N.NE.96) ERROR STOP 6
C     A CONSTRUCT NAME, AND A LOOP INSIDE OF AN IF BLOCK
      IF (N.EQ.96) THEN
        N = 0
        L = 0
        OUTER: DO 70 WHILE (.TRUE.)
          L = L + 1
          IF (L.EQ.2) CYCLE OUTER
          IF (L.GT.4) EXIT OUTER
          N = N + L
   70   END DO OUTER
      END IF
      IF (N.NE.8) ERROR STOP 7
C     THIS IS NOT A LOOP
      DO90WHILE(2) = 5
      IF (DO90WHILE(2).NE.5) ERROR STOP 8
      END
