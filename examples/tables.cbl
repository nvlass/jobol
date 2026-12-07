       IDENTIFICATION DIVISION.
       PROGRAM-ID. TABLES.
      * SEARCH, SEARCH ALL, index names and OCCURS DEPENDING ON.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * A rate table compiled into the program, the classic way: VALUEs
      * on FILLERs, then REDEFINES to see them as a table.
       01 RATE-VALUES.
          05 FILLER PIC X(9) VALUE "AT0200000".
          05 FILLER PIC X(9) VALUE "DE0190000".
          05 FILLER PIC X(9) VALUE "FR0200000".
          05 FILLER PIC X(9) VALUE "GR0240000".
          05 FILLER PIC X(9) VALUE "IT0220000".
          05 FILLER PIC X(9) VALUE "LU0170000".
       01 RATE-TABLE REDEFINES RATE-VALUES.
          05 RATE-ENTRY OCCURS 6 TIMES
                ASCENDING KEY IS COUNTRY
                INDEXED BY R-IDX.
             10 COUNTRY        PIC XX.
             10 VAT-RATE       PIC 9V9(6).
       01 WANTED               PIC XX.

       01 STOCK.
          05 STOCK-COUNT       PIC 99 VALUE 0.
          05 ITEM OCCURS 1 TO 20 TIMES DEPENDING ON STOCK-COUNT
                INDEXED BY S-IDX.
             10 SKU            PIC X(4).
             10 QTY            PIC 999.
       01 NTH                  PIC 99.
       01 SAVED                USAGE INDEX.
       01 STOCK-COPY           PIC X(40).

       PROCEDURE DIVISION.
       MAIN-PARA.
           MOVE "GR" TO WANTED PERFORM LOOKUP
           MOVE "AT" TO WANTED PERFORM LOOKUP
           MOVE "LU" TO WANTED PERFORM LOOKUP
           MOVE "US" TO WANTED PERFORM LOOKUP

           PERFORM ADD-STOCK
           DISPLAY "STOCK LENGTH " FUNCTION LENGTH(STOCK)
           MOVE STOCK TO STOCK-COPY
           DISPLAY "STOCK [" STOCK-COPY "]"

           SET S-IDX TO 1
           MOVE 0 TO NTH
           SEARCH ITEM VARYING NTH
               AT END DISPLAY "NO SKU LOW ON STOCK"
               WHEN QTY(S-IDX) < 10
                   DISPLAY "LOW: " SKU(S-IDX) " AFTER " NTH " OTHERS"
           END-SEARCH
           SET SAVED TO S-IDX
           SET S-IDX UP BY 1
           SEARCH ITEM
               AT END DISPLAY "NO MORE LOW STOCK AFTER ITEM " SAVED
               WHEN QTY(S-IDX) < 10
                   DISPLAY "ALSO LOW: " SKU(S-IDX) " (ITEM " S-IDX
                       ", THE FIRST WAS ITEM " SAVED ")"
           END-SEARCH

           SUBTRACT 1 FROM STOCK-COUNT
           DISPLAY "STOCK LENGTH " FUNCTION LENGTH(STOCK)
           SET S-IDX TO 1
           SEARCH ITEM
               AT END DISPLAY "C300 GONE"
               WHEN SKU(S-IDX) = "C300"
                   DISPLAY "C300 STILL LISTED"
           END-SEARCH
           STOP RUN.

       LOOKUP.
           SEARCH ALL RATE-ENTRY
               AT END DISPLAY WANTED ": NO RATE"
               WHEN COUNTRY(R-IDX) = WANTED
                   DISPLAY WANTED ": " VAT-RATE(R-IDX)
                       " AT ENTRY " R-IDX
           END-SEARCH.

       ADD-STOCK.
           ADD 1 TO STOCK-COUNT
           MOVE "A100" TO SKU(STOCK-COUNT) MOVE 50 TO QTY(STOCK-COUNT)
           ADD 1 TO STOCK-COUNT
           MOVE "B200" TO SKU(STOCK-COUNT) MOVE 4 TO QTY(STOCK-COUNT)
           ADD 1 TO STOCK-COUNT
           MOVE "C300" TO SKU(STOCK-COUNT) MOVE 7 TO QTY(STOCK-COUNT).
