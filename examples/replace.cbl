       IDENTIFICATION DIVISION.
       PROGRAM-ID. REPLACE-DEMO.
      * REPLACE rewrites the source that follows it (after COPY).
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       REPLACE ==:N:== BY ==5== ==:ITEM:== BY ==SCORE==.
       01 :ITEM:-TABLE.
          05 :ITEM:        PIC 999 OCCURS :N: TIMES.
       01 :ITEM:-SUM       PIC 9(5) VALUE 0.
       01 MSG              PIC X(30) VALUE ":ITEM: in a literal stays".
       01 I                PIC 99.
       REPLACE OFF.
       PROCEDURE DIVISION.
           REPLACE ==:N:== BY ==5== ==:ITEM:== BY ==SCORE==.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > :N:
               COMPUTE :ITEM:(I) = I * 7
               ADD :ITEM:(I) TO :ITEM:-SUM
           END-PERFORM
           REPLACE ALSO ==SHOW== BY ==DISPLAY==.
           SHOW "SUM OF " :N: " SCORES: " :ITEM:-SUM
           SHOW "LAST: " :ITEM:(:N:)
           REPLACE LAST OFF.
           DISPLAY MSG
           STOP RUN.
