       IDENTIFICATION DIVISION.
       PROGRAM-ID. ARITH.
      * Arithmetic verbs, implied decimals, truncation, ROUNDED, editing.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 A            PIC 9(4)      VALUE 1234.
       01 B            PIC 9(4)      VALUE 56.
       01 C            PIC S9(6)V99  VALUE 0.
       01 Q            PIC 9(4).
       01 R            PIC 9(4).
       01 SMALL        PIC 99.
       01 PRICE        PIC 9(5)V99   VALUE 1999.95.
       01 RATE         PIC V999      VALUE .075.
       01 TAX          PIC 9(5)V99.
       01 TOTAL-ED     PIC $$,$$9.99.
       01 NEG-ED       PIC -ZZ,ZZ9.99.
       01 CR-ED        PIC ZZZ9.99CR.
       01 STARS        PIC ***,**9.
       PROCEDURE DIVISION.
           ADD A TO B
           DISPLAY "ADD:      " B
           SUBTRACT 2000 FROM A GIVING C
           DISPLAY "SUBTRACT: " C
           MULTIPLY 3 BY B
           DISPLAY "MULTIPLY: " B
           DIVIDE B BY 7 GIVING Q REMAINDER R
           DISPLAY "DIVIDE:   " Q " R " R
           COMPUTE C ROUNDED = (A + B) / 3 ** 2 - 0.5
           DISPLAY "COMPUTE:  " C
           MOVE 123 TO SMALL
           DISPLAY "TRUNCATE: " SMALL
           COMPUTE TAX ROUNDED = PRICE * RATE
           DISPLAY "TAX:      " TAX
           ADD PRICE TAX GIVING TOTAL-ED
           DISPLAY "TOTAL:    " TOTAL-ED
           MOVE C TO NEG-ED
           DISPLAY "EDITED:   [" NEG-ED "]"
           MOVE -42.5 TO NEG-ED
           DISPLAY "EDITED:   [" NEG-ED "]"
           MOVE -42.5 TO CR-ED
           DISPLAY "CR:       [" CR-ED "]"
           MOVE 1234 TO STARS
           DISPLAY "STARS:    [" STARS "]"
           STOP RUN.
