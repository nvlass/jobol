       IDENTIFICATION DIVISION.
       PROGRAM-ID. GREET.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WHO      PIC X(20).
       01 N        PIC 99.
       01 FACT     PIC 9(18) VALUE 1.
       01 BANNER  PIC X(60) VALUE "This literal is long enough that it h
      -    "as to be continued onto the next line.".
       PROCEDURE DIVISION.
           DISPLAY BANNER
           DISPLAY "Name? " WITH NO ADVANCING
           ACCEPT WHO
           DISPLAY "Hello, " WHO(1:5) "!"
           ACCEPT N
           PERFORM VARYING N FROM N BY -1 UNTIL N = 0
               MULTIPLY N BY FACT
           END-PERFORM
           DISPLAY "Factorial: " FACT.
