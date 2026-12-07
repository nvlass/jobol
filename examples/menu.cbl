       IDENTIFICATION DIVISION.
       PROGRAM-ID. MENU.
      * A DOS-style menu: full-screen DISPLAY/ACCEPT AT. Run it in a
      * terminal (clojure -M:jobol run examples/menu.cbl), or in the
      * REPL with jobol.repl/run-screens.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 CHOICE           PIC 9 VALUE 0.
       01 CUSTOMER.
          05 CUST-NAME     PIC X(20) VALUE "ADA LOVELACE".
          05 CUST-LIMIT    PIC 9(5)V99 VALUE 1500.
       01 LIMIT-ED         PIC ZZ,ZZ9.99.
       01 MSG              PIC X(40) VALUE SPACES.
       PROCEDURE DIVISION.
       MAIN-PARA.
           DISPLAY "ACME LEDGER  v1.0" AT 0130
                   WITH BLANK SCREEN HIGHLIGHT
           PERFORM UNTIL CHOICE = 9
               PERFORM SHOW-MENU
               DISPLAY SPACE AT 1201 WITH ERASE EOS
               EVALUATE CHOICE
                   WHEN 1 PERFORM SHOW-CUSTOMER
                   WHEN 2 PERFORM EDIT-CUSTOMER
                   WHEN 9 CONTINUE
                   WHEN OTHER MOVE "UNKNOWN OPTION" TO MSG
               END-EVALUATE
           END-PERFORM
           DISPLAY "GOODBYE" AT 0101 WITH BLANK SCREEN
           STOP RUN.

       SHOW-MENU.
           DISPLAY "1. SHOW CUSTOMER" AT 0510
                   "2. EDIT CUSTOMER" AT 0610
                   "9. EXIT"          AT 0810
           DISPLAY MSG AT 2201 WITH FOREGROUND-COLOR 4
           MOVE SPACES TO MSG
           DISPLAY "OPTION:" AT 1010
           MOVE 0 TO CHOICE
           ACCEPT CHOICE AT 1018 WITH PROMPT AUTO.

       SHOW-CUSTOMER.
           MOVE CUST-LIMIT TO LIMIT-ED
           DISPLAY "NAME : " CUST-NAME AT 1210
                   "LIMIT: " LIMIT-ED  AT 1310
           MOVE "CUSTOMER SHOWN" TO MSG.

       EDIT-CUSTOMER.
           DISPLAY "NAME :" AT 1210 "LIMIT:" AT 1310
           ACCEPT CUST-NAME AT 1217 WITH UPDATE UNDERLINE
           ACCEPT CUST-LIMIT AT 1317 WITH UPDATE UNDERLINE
           MOVE "CUSTOMER SAVED" TO MSG.
