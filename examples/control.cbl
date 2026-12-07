       IDENTIFICATION DIVISION.
       PROGRAM-ID. CONTROL-FLOW.
      * Tables, 88-levels, EVALUATE, PERFORM VARYING/THRU/TIMES,
      * GO TO, sections, reference modification, qualification.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 I                PIC 99.
       01 J                PIC 99.
       01 TOTAL            PIC 9(5) VALUE ZERO.
       01 TABLE-AREA.
          05 ITEM-ENTRY OCCURS 5 TIMES.
             10 ITEM-NAME  PIC X(6).
             10 ITEM-QTY   PIC 999.
       01 GRADE            PIC X.
          88 PASSING       VALUE "A" "B" "C".
          88 FAILING       VALUE "D" "F".
       01 SCORE            PIC 999.
       01 STATUS-FLAG      PIC X VALUE "N".
          88 DONE          VALUE "Y".
       01 WORD-TEXT        PIC X(12) VALUE "COBOL ON JVM".
       01 CUSTOMER.
          05 NAME          PIC X(10) VALUE "ADA".
          05 BALANCE       PIC 9(4)V99 VALUE 12.5.
       01 SUPPLIER.
          05 NAME          PIC X(10) VALUE "GRACE".
       PROCEDURE DIVISION.
       MAIN SECTION.
       BEGIN.
           PERFORM FILL-TABLE VARYING I FROM 1 BY 1 UNTIL I > 5
           PERFORM SUM-TABLE
           DISPLAY "TOTAL QTY: " TOTAL
           PERFORM GRADE-IT VARYING SCORE FROM 55 BY 15
               UNTIL SCORE > 100
           PERFORM STEP-1 THRU STEP-3
           DISPLAY WORD-TEXT(7:2) "/" WORD-TEXT(10:)
           DISPLAY NAME OF CUSTOMER "|" NAME OF SUPPLIER "|" BALANCE
           INITIALIZE CUSTOMER
           DISPLAY "[" NAME IN CUSTOMER "] " BALANCE
           PERFORM 3 TIMES
               ADD 1 TO J
               IF J = 2
                   DISPLAY "J IS TWO"
               ELSE
                   DISPLAY "J IS " J
               END-IF
           END-PERFORM
           PERFORM UNTIL DONE
               ADD 1 TO J
               IF J >= 6 SET DONE TO TRUE END-IF
           END-PERFORM
           DISPLAY "J ENDED AT " J
           GO TO FINISH.
       FILL-TABLE.
           MOVE "ITEM-" TO ITEM-NAME(I)
           MOVE WORD-TEXT(I:1) TO ITEM-NAME(I)(6:1)
           COMPUTE ITEM-QTY(I) = I * I * 10.
       SUM-TABLE.
           PERFORM VARYING J FROM 1 BY 1 UNTIL J > 5
               ADD ITEM-QTY(J) TO TOTAL
               DISPLAY ITEM-NAME(J) " " ITEM-QTY(J)
           END-PERFORM
           MOVE 0 TO J.
       GRADE-IT.
           EVALUATE TRUE
               WHEN SCORE >= 90  MOVE "A" TO GRADE
               WHEN SCORE >= 80  MOVE "B" TO GRADE
               WHEN SCORE >= 70  MOVE "C" TO GRADE
               WHEN OTHER        MOVE "F" TO GRADE
           END-EVALUATE
           EVALUATE GRADE
               WHEN "A" THRU "B" DISPLAY SCORE " GREAT " GRADE
               WHEN "C"          DISPLAY SCORE " OK    " GRADE
               WHEN OTHER        DISPLAY SCORE " NOPE  " GRADE
           END-EVALUATE
           IF FAILING DISPLAY "  (FAILING)".
       STEP-1.
           DISPLAY "STEP 1".
       STEP-2.
           DISPLAY "STEP 2"
           GO TO STEP-3.
       STEP-2B.
           DISPLAY "NEVER SHOWN".
       STEP-3.
           DISPLAY "STEP 3".
       FINISH SECTION.
       FIN.
           DISPLAY "DONE".
           STOP RUN.
