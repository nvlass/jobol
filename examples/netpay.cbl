       IDENTIFICATION DIVISION.
       PROGRAM-ID. NET-PAY.
      * Called from payroll.cbl. Fills in the caller's EMP-NET and
      * reports invalid input through RETURN-CODE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 RATE             PIC V999.
       LINKAGE SECTION.
       01 LK-EMPLOYEE.
          05 LK-NAME       PIC X(10).
          05 LK-GROSS      PIC 9(5)V99.
          05 LK-NET        PIC 9(5)V99.
       PROCEDURE DIVISION USING LK-EMPLOYEE.
           IF LK-GROSS = 0
               MOVE 0 TO LK-NET
               MOVE 8 TO RETURN-CODE
               GOBACK
           END-IF
           CALL "TAX-RATE" USING "RATE " LK-GROSS RATE
           COMPUTE LK-NET ROUNDED = LK-GROSS * (1 - RATE)
           GOBACK.
