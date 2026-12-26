      PROGRAM DO_LOOP_25
C     DO <label> without loop control in fixed form.
      IMPLICIT NONE
      INTEGER I, J, N
      I = 0
      N = 0
      DO 100
        I = I + 1
        IF (I .GT. 6) GO TO 200
        IF (MOD(I, 3) .EQ. 0) GO TO 100
        N = N + I
  100 CONTINUE
  200 CONTINUE
      IF (N .NE. 12) ERROR STOP 1

      I = 0
      DO300
        I = I + 2
        IF (I .GE. 9) EXIT
  300 END DO
      IF (I .NE. 10) ERROR STOP 2
C     a shared label, and a terminal statement that is not CONTINUE
      I = 0
      N = 0
      DO 400
        I = I + 1
        DO 400 J = 1, 3
          IF (I .GT. 2) GO TO 500
          N = N + J
  400 CONTINUE
  500 CONTINUE
      IF (I .NE. 3 .OR. N .NE. 12) ERROR STOP 3
      DO 600
        I = I + 1
        IF (I .GT. 5) GO TO 700
  600 N = N + 1
  700 CONTINUE
      IF (I .NE. 6 .OR. N .NE. 14) ERROR STOP 4
      PRINT *, 'ok'
      END PROGRAM
