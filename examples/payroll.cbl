       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL.
      * CALL demo. NET-PAY lives in netpay.cbl (found by name on the
      * first CALL); the tax table program is in this file, after
      * END PROGRAM. TAX-RATE keeps its state between calls.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 EMPLOYEE.
          05 EMP-NAME      PIC X(10).
          05 EMP-GROSS     PIC 9(5)V99.
          05 EMP-NET       PIC 9(5)V99.
       01 PAY-ED           PIC ZZ,ZZ9.99.
       01 NET-ED           PIC ZZ,ZZ9.99.
       01 I                PIC 9.
       01 GROSS-TABLE.
          05 FILLER PIC X(17) VALUE "ADA       0420000".
          05 FILLER PIC X(17) VALUE "GRACE     0180000".
          05 FILLER PIC X(17) VALUE "ALAN      0099999".
       01 GROSS-ROWS REDEFINES GROSS-TABLE.
          05 GROSS-ROW PIC X(17) OCCURS 3.
       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
               MOVE GROSS-ROW(I) TO EMPLOYEE
               CALL "NET-PAY" USING EMPLOYEE
               MOVE EMP-GROSS TO PAY-ED
               MOVE EMP-NET TO NET-ED
               DISPLAY EMP-NAME PAY-ED " -> " NET-ED
                       "  RC=" RETURN-CODE
           END-PERFORM

           MOVE "NOBODY" TO EMP-NAME
           MOVE 0 TO EMP-GROSS
           CALL "NET-PAY" USING EMPLOYEE
           DISPLAY "ZERO GROSS GIVES RETURN-CODE " RETURN-CODE

           CALL "NO-SUCH-PROGRAM"
               ON EXCEPTION DISPLAY "NO-SUCH-PROGRAM IS NOT AVAILABLE"
           END-CALL

           CALL "TAX-RATE" USING BY CONTENT "STATS"
           MOVE 0 TO RETURN-CODE
           STOP RUN.
       END PROGRAM PAYROLL.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TAX-RATE.
      * Returns the rate for a gross amount; counts how often it ran.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 CALLS            PIC 999 VALUE 0.
       LINKAGE SECTION.
       01 LK-REQUEST       PIC X(5).
       01 LK-GROSS         PIC 9(5)V99.
       01 LK-RATE          PIC V999.
       PROCEDURE DIVISION USING LK-REQUEST LK-GROSS LK-RATE.
           IF LK-REQUEST = "STATS"
               DISPLAY "TAX-RATE WAS CALLED " CALLS " TIMES"
               GOBACK
           END-IF
           ADD 1 TO CALLS
           EVALUATE TRUE
               WHEN LK-GROSS > 3000  MOVE .400 TO LK-RATE
               WHEN LK-GROSS > 1000  MOVE .200 TO LK-RATE
               WHEN OTHER            MOVE .050 TO LK-RATE
           END-EVALUATE
           GOBACK.
       END PROGRAM TAX-RATE.
