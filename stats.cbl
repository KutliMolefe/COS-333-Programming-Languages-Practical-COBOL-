       IDENTIFICATION DIVISION.
       PROGRAM-ID. STATS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 DATA-ARRAY.
          05 DATA-VALUE PIC S9(5)V9(5) OCCURS 3 TIMES.
       01 I             PIC 9  VALUE 0.
       01 RANGE         PIC S9(5)V9(5).
       01 MEAN          PIC S9(5)V9(5).
       01 VARIANCE      PIC S9(5)V9(5).
       01 MAX-VAL       PIC S9(5)V9(5).
       01 MIN-VAL       PIC S9(5)V9(5).
       01 SUM-VAL       PIC S9(5)V9(5).
       01 DIFF-SQ       PIC S9(5)V9(5).
       01 TEMP          PIC S9(5)V9(5).

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM READ-DATA
           PERFORM COMPUTE-RANGE
           PERFORM COMPUTE-MEAN
           PERFORM COMPUTE-VARIANCE
           DISPLAY "Range: " RANGE
           DISPLAY "Mean: " MEAN
           DISPLAY "Variance: " VARIANCE
           STOP RUN.

       READ-DATA.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               DISPLAY "Enter value " I ":"
               ACCEPT DATA-VALUE(I)
           END-PERFORM.

       COMPUTE-RANGE.
           MOVE DATA-VALUE(1) TO MAX-VAL
           MOVE DATA-VALUE(1) TO MIN-VAL
           PERFORM VARYING I FROM 2 BY 1 UNTIL I > 3
               IF DATA-VALUE(I) > MAX-VAL
                   MOVE DATA-VALUE(I) TO MAX-VAL
               END-IF
               IF DATA-VALUE(I) < MIN-VAL
                   MOVE DATA-VALUE(I) TO MIN-VAL
               END-IF
           END-PERFORM
           COMPUTE RANGE = MAX-VAL - MIN-VAL.

       COMPUTE-MEAN.
           MOVE 0 TO SUM-VAL
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               ADD DATA-VALUE(I) TO SUM-VAL
           END-PERFORM
           COMPUTE MEAN = SUM-VAL / 3.

       COMPUTE-VARIANCE.
           MOVE 0 TO DIFF-SQ
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               COMPUTE TEMP = DATA-VALUE(I) - MEAN
               COMPUTE DIFF-SQ = DIFF-SQ + (TEMP * TEMP)
           END-PERFORM
           COMPUTE VARIANCE = DIFF-SQ / 2.
            COMPUTE VARIANCE = DIFF-SQ / 2.
            

