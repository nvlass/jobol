       IDENTIFICATION DIVISION.
       PROGRAM-ID. AMORT.
      * First twelve months of an amortization schedule. CALLS counts
      * how often this copy of AMORT has run (WORKING-STORAGE persists
      * between CALLs, and every pooled copy has its own).
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 CALLS                PIC 9(5) VALUE 0.
       01 M                    PIC 99.
       01 OWED                 PIC 9(7)V99.
       LINKAGE SECTION.
           COPY LOANREC.
       01 L-RATE               PIC 9V9(9).
       PROCEDURE DIVISION USING LOAN-REQUEST LOAN-RESULT L-RATE.
           ADD 1 TO CALLS
           DISPLAY "AMORT: CALL " CALLS " OF THIS COPY"
           MOVE PRINCIPAL TO OWED
           PERFORM VARYING M FROM 1 BY 1 UNTIL M > 12
               MOVE M TO MONTH-NO(M)
               COMPUTE INTEREST-PART(M) ROUNDED = OWED * L-RATE
               COMPUTE PRINCIPAL-PART(M) =
                   MONTHLY-PAYMENT - INTEREST-PART(M)
               IF PRINCIPAL-PART(M) > OWED
                   MOVE OWED TO PRINCIPAL-PART(M)
               END-IF
               SUBTRACT PRINCIPAL-PART(M) FROM OWED
               MOVE OWED TO BALANCE(M)
           END-PERFORM
           GOBACK.
