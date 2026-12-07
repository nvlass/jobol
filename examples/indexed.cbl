       IDENTIFICATION DIVISION.
       PROGRAM-ID. INDEXED-DEMO.
      * INDEXED and RELATIVE files: keyed WRITE/READ/REWRITE/DELETE,
      * START + READ NEXT, alternate keys with duplicates, INVALID KEY.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CUSTOMERS ASSIGN TO "target/customers.idx"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CUST-ID
               ALTERNATE RECORD KEY IS CUST-CITY WITH DUPLICATES
               FILE STATUS IS CUST-STATUS.
           SELECT SLOTS ASSIGN TO "target/slots.rel"
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS SLOT-NO.
       DATA DIVISION.
       FILE SECTION.
       FD CUSTOMERS.
       01 CUST-REC.
          05 CUST-ID       PIC 9(4).
          05 CUST-NAME     PIC X(10).
          05 CUST-CITY     PIC X(8).
       FD SLOTS.
       01 SLOT-REC         PIC X(10).
       WORKING-STORAGE SECTION.
       01 CUST-STATUS      PIC XX.
       01 SLOT-NO          PIC 99.
       01 EOF-FLAG         PIC X VALUE "N".
          88 END-OF-FILE   VALUE "Y".
       01 I                PIC 9.
       01 SEED.
          05 FILLER PIC X(22) VALUE "0042ADA       LONDON  ".
          05 FILLER PIC X(22) VALUE "0007GRACE     NEW YORK".
          05 FILLER PIC X(22) VALUE "0013ALAN      LONDON  ".
          05 FILLER PIC X(22) VALUE "0099EDSGER    AUSTIN  ".
       01 SEED-TABLE REDEFINES SEED.
          05 SEED-REC      PIC X(22) OCCURS 4.
       PROCEDURE DIVISION.
       MAIN-PARA.
           OPEN OUTPUT CUSTOMERS
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 4
               WRITE CUST-REC FROM SEED-REC(I)
           END-PERFORM
           WRITE CUST-REC FROM SEED-REC(1)
               INVALID KEY DISPLAY "DUPLICATE 0042: " CUST-STATUS
           END-WRITE
           CLOSE CUSTOMERS

           OPEN I-O CUSTOMERS
           DISPLAY "-- IN PRIMARY KEY ORDER"
           PERFORM LIST-ALL
           MOVE 13 TO CUST-ID
           READ CUSTOMERS
               INVALID KEY DISPLAY "NOT FOUND"
               NOT INVALID KEY DISPLAY "FOUND 0013: " CUST-NAME
           END-READ
           MOVE "TURING" TO CUST-NAME
           REWRITE CUST-REC
           MOVE 5 TO CUST-ID
           READ CUSTOMERS
               INVALID KEY DISPLAY "0005 NOT FOUND: " CUST-STATUS
           END-READ
           MOVE 99 TO CUST-ID
           DELETE CUSTOMERS RECORD

           DISPLAY "-- LONDON, VIA THE ALTERNATE KEY"
           MOVE "LONDON" TO CUST-CITY
           START CUSTOMERS KEY = CUST-CITY
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ CUSTOMERS NEXT
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END
                       IF CUST-CITY = "LONDON"
                           DISPLAY CUST-ID " " CUST-NAME
                       ELSE
                           SET END-OF-FILE TO TRUE
                       END-IF
               END-READ
           END-PERFORM

           DISPLAY "-- AFTER REWRITE AND DELETE"
           MOVE 0 TO CUST-ID
           START CUSTOMERS KEY >= CUST-ID
           PERFORM LIST-ALL
           CLOSE CUSTOMERS

           OPEN OUTPUT SLOTS
           MOVE 3 TO SLOT-NO
           WRITE SLOT-REC FROM "THIRD"
           MOVE 1 TO SLOT-NO
           WRITE SLOT-REC FROM "FIRST"
           WRITE SLOT-REC FROM "AGAIN"
               INVALID KEY DISPLAY "SLOT 01 IS TAKEN"
           END-WRITE
           CLOSE SLOTS
           OPEN INPUT SLOTS
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ SLOTS NEXT
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END DISPLAY "SLOT " SLOT-NO ": " SLOT-REC
               END-READ
           END-PERFORM
           CLOSE SLOTS
           STOP RUN.
       LIST-ALL.
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ CUSTOMERS NEXT
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END
                       DISPLAY CUST-ID " " CUST-NAME " " CUST-CITY
               END-READ
           END-PERFORM.
