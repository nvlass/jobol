       IDENTIFICATION DIVISION.
       PROGRAM-ID. LOAN-CALC.
      * Monthly payment for an annuity loan; AMORT fills in the first
      * year of the schedule. RETURN-CODE 8 = the request makes no sense.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
           COPY LOANREC.
       01 MONTHLY-RATE         PIC 9V9(9).
       01 MONTHS               PIC 999.
       01 FACTOR               PIC 9(5)V9(9).
       PROCEDURE DIVISION.
           IF PRINCIPAL = 0 OR YEARS = 0
               MOVE 8 TO RETURN-CODE
               GOBACK
           END-IF
           COMPUTE MONTHS = YEARS * 12
           IF ANNUAL-RATE = 0
               COMPUTE MONTHLY-PAYMENT ROUNDED = PRINCIPAL / MONTHS
           ELSE
               COMPUTE MONTHLY-RATE = ANNUAL-RATE / 1200
               COMPUTE FACTOR = (1 + MONTHLY-RATE) ** MONTHS
               COMPUTE MONTHLY-PAYMENT ROUNDED =
                   PRINCIPAL * MONTHLY-RATE * FACTOR / (FACTOR - 1)
           END-IF
           COMPUTE TOTAL-PAID = MONTHLY-PAYMENT * MONTHS
           COMPUTE TOTAL-INTEREST = TOTAL-PAID - PRINCIPAL
           DISPLAY "LOAN-CALC: " MONTHS " MONTHS AT " ANNUAL-RATE "%"
           CALL "AMORT" USING LOAN-REQUEST LOAN-RESULT MONTHLY-RATE
           GOBACK.
