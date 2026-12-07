       IDENTIFICATION DIVISION.
       PROGRAM-ID. SORT-DEMO.
      * SORT with USING/GIVING and INPUT/OUTPUT PROCEDUREs; MERGE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SALES-FILE ASSIGN TO "examples/data/sales.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT MORE-SALES ASSIGN TO "examples/data/sales2.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT SORTED-FILE ASSIGN TO "target/sales-sorted.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT MERGED-FILE ASSIGN TO "target/sales-merged.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT WORK-FILE ASSIGN TO "sortwork".
       DATA DIVISION.
       FILE SECTION.
       FD SALES-FILE.
       01 SALES-REC        PIC X(17).
       FD MORE-SALES.
       01 MORE-REC         PIC X(17).
       FD SORTED-FILE.
       01 SORTED-REC       PIC X(17).
       FD MERGED-FILE.
       01 MERGED-REC       PIC X(17).
       SD WORK-FILE.
       01 WORK-REC.
          05 W-REGION      PIC X(10).
          05 W-AMOUNT      PIC 9(5)V99.
       WORKING-STORAGE SECTION.
       01 EOF-FLAG         PIC X VALUE "N".
          88 END-OF-FILE   VALUE "Y".
       01 AMOUNT-ED        PIC ZZ,ZZ9.99.
       PROCEDURE DIVISION.
       MAIN-PARA.
           DISPLAY "-- BY REGION, LARGEST AMOUNT FIRST"
           SORT WORK-FILE
               ON ASCENDING KEY W-REGION
               ON DESCENDING KEY W-AMOUNT
               USING SALES-FILE
               GIVING SORTED-FILE
           PERFORM SHOW-SORTED

           DISPLAY "-- OVER 50.00, SMALLEST FIRST"
           SORT WORK-FILE ON ASCENDING KEY W-AMOUNT
               INPUT PROCEDURE IS SELECT-BIG
               OUTPUT PROCEDURE IS PRINT-SORTED

           DISPLAY "-- MERGED BY REGION (TIES KEEP FILE ORDER)"
           MERGE WORK-FILE ON ASCENDING KEY W-REGION
               USING SORTED-FILE MORE-SALES
               GIVING MERGED-FILE
           PERFORM SHOW-MERGED
           STOP RUN.

       SELECT-BIG.
           OPEN INPUT SALES-FILE
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ SALES-FILE INTO WORK-REC
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END
                       IF W-AMOUNT > 50
                           RELEASE WORK-REC
                       END-IF
               END-READ
           END-PERFORM
           CLOSE SALES-FILE.

       PRINT-SORTED.
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               RETURN WORK-FILE
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END
                       MOVE W-AMOUNT TO AMOUNT-ED
                       DISPLAY W-REGION AMOUNT-ED
               END-RETURN
           END-PERFORM.

       SHOW-SORTED.
           OPEN INPUT SORTED-FILE
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ SORTED-FILE
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END DISPLAY SORTED-REC
               END-READ
           END-PERFORM
           CLOSE SORTED-FILE.

       SHOW-MERGED.
           OPEN INPUT MERGED-FILE
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL END-OF-FILE
               READ MERGED-FILE
                   AT END SET END-OF-FILE TO TRUE
                   NOT AT END DISPLAY MERGED-REC
               END-READ
           END-PERFORM
           CLOSE MERGED-FILE.
