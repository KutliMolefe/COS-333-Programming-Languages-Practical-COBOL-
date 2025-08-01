       IDENTIFICATION DIVISION.
       PROGRAM-ID. STATS.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  ARR.
           05 VALS         OCCURS 3 TIMES PIC 9(3)V9(2).
       01  I                PIC 9 VALUE 1.
       01  MAX-VALUE        PIC 9(3)V9(2).
       01  MIN-VALUE        PIC 9(3)V9(2).
       01  RANGE            PIC 9(3)V9(2).
       01  MEAN             PIC 9(3)V9(2).
       01  VARIANCE         PIC 9(3)V9(2).
       01  TEMP-VAR         PIC 9(3)V9(2).
       01  SUM              PIC 9(4)V9(2).
       01  DIFF             PIC S9(3)V9(2).
       01  SQUARE           PIC 9(4)V9(2).
       01  VAR-SUM          PIC 9(5)V9(2).

       PROCEDURE DIVISION.
           PERFORM READ-DATA.
           COMPUTE RANGE = FUNCTION MAX(VALS(1), VALS(2), VALS(3))
                        - FUNCTION MIN(VALS(1), VALS(2), VALS(3)).
           DISPLAY "Range: " RANGE.
           
           PERFORM CALC-MEAN.
           DISPLAY "Mean: " MEAN.

           PERFORM CALC-VARIANCE.
           DISPLAY "Variance: " VARIANCE.

           STOP RUN.

       READ-DATA.
           DISPLAY "Enter 3 float values:".
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               DISPLAY "Value " I ": "
               ACCEPT VALS(I)
           END-PERFORM.

       CALC-MEAN.
           MOVE 0 TO SUM.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               ADD VALS(I) TO SUM
           END-PERFORM.
           COMPUTE MEAN = SUM / 3.

       CALC-VARIANCE.
           MOVE 0 TO VAR-SUM.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               COMPUTE DIFF = VALS(I) - MEAN
               COMPUTE SQUARE = DIFF * DIFF
               ADD SQUARE TO VAR-SUM
           END-PERFORM.
           COMPUTE VARIANCE = VAR-SUM / 2.

            

