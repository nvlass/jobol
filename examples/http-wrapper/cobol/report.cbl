       IDENTIFICATION DIVISION.
       PROGRAM-ID. REGION-REPORT.
      * Classic batch shape: input file in, sorted, control break by
      * region, report file out. The file names are data items, so each
      * run can get its own paths (ASSIGN TO a literal would make every
      * concurrent request share one file).
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SALES-IN ASSIGN TO IN-PATH
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-OUT ASSIGN TO OUT-PATH
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT SORT-WORK ASSIGN TO "sortwork".
       DATA DIVISION.
       FILE SECTION.
       FD SALES-IN.
       01 SALES-LINE.
          05 IN-REGION         PIC X(10).
      * PIC 9(7)V99, not X(9): moving text to a number treats every
      * digit as a whole unit, which would lose the implied decimal point.
          05 IN-AMOUNT         PIC 9(7)V99.
       FD REPORT-OUT.
       01 REPORT-LINE          PIC X(40).
       SD SORT-WORK.
       01 SORT-REC.
          05 S-REGION          PIC X(10).
          05 S-AMOUNT          PIC 9(7)V99.
       WORKING-STORAGE SECTION.
       01 IN-PATH              PIC X(200).
       01 OUT-PATH             PIC X(200).
       01 EOF-FLAG             PIC X VALUE "N".
          88 AT-EOF            VALUE "Y".
       01 SKIPPED              PIC 9(5) VALUE 0.
       01 CURRENT-REGION       PIC X(10).
       01 REGION-TOTAL         PIC 9(9)V99 COMP-3.
       01 REGION-COUNT         PIC 9(5) COMP-3.
       01 GRAND-TOTAL          PIC 9(9)V99 COMP-3.
       01 DETAIL-LINE.
          05 D-REGION          PIC X(10).
          05 D-COUNT           PIC ZZZZ9.
          05 FILLER            PIC X(3) VALUE SPACES.
          05 D-TOTAL           PIC ZZZ,ZZZ,ZZ9.99.
       PROCEDURE DIVISION.
       MAIN-PARA.
           SORT SORT-WORK ON ASCENDING KEY S-REGION
               INPUT PROCEDURE IS LOAD-SALES
               OUTPUT PROCEDURE IS WRITE-REPORT
           IF SKIPPED > 0
               DISPLAY "REGION-REPORT: SKIPPED " SKIPPED " BAD LINES"
               MOVE 4 TO RETURN-CODE
           END-IF
           GOBACK.

       LOAD-SALES.
           OPEN INPUT SALES-IN
           MOVE "N" TO EOF-FLAG
           PERFORM UNTIL AT-EOF
               READ SALES-IN
                   AT END SET AT-EOF TO TRUE
                   NOT AT END
                       IF IN-AMOUNT IS NUMERIC
                           MOVE IN-REGION TO S-REGION
                           MOVE IN-AMOUNT TO S-AMOUNT
                           RELEASE SORT-REC
                       ELSE
                           ADD 1 TO SKIPPED
                       END-IF
               END-READ
           END-PERFORM
           CLOSE SALES-IN.

       WRITE-REPORT.
           OPEN OUTPUT REPORT-OUT
           MOVE "N" TO EOF-FLAG
           MOVE SPACES TO CURRENT-REGION
           MOVE 0 TO GRAND-TOTAL
           PERFORM UNTIL AT-EOF
               RETURN SORT-WORK
                   AT END SET AT-EOF TO TRUE
                   NOT AT END
                       IF S-REGION NOT = CURRENT-REGION
                           PERFORM REGION-BREAK
                           MOVE S-REGION TO CURRENT-REGION
                       END-IF
                       ADD 1 TO REGION-COUNT
                       ADD S-AMOUNT TO REGION-TOTAL GRAND-TOTAL
               END-RETURN
           END-PERFORM
           PERFORM REGION-BREAK
           MOVE "TOTAL" TO D-REGION
           MOVE 0 TO D-COUNT
           MOVE GRAND-TOTAL TO D-TOTAL
           WRITE REPORT-LINE FROM DETAIL-LINE
           CLOSE REPORT-OUT.

       REGION-BREAK.
           IF CURRENT-REGION NOT = SPACES
               MOVE CURRENT-REGION TO D-REGION
               MOVE REGION-COUNT TO D-COUNT
               MOVE REGION-TOTAL TO D-TOTAL
               WRITE REPORT-LINE FROM DETAIL-LINE
           END-IF
           MOVE 0 TO REGION-COUNT REGION-TOTAL.
