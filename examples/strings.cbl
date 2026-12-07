       IDENTIFICATION DIVISION.
       PROGRAM-ID. STRINGS.
      * STRING, UNSTRING, INSPECT and intrinsic FUNCTIONs.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 FIRST-NAME       PIC X(10) VALUE "GRACE".
       01 LAST-NAME        PIC X(10) VALUE "HOPPER".
       01 FULL-NAME        PIC X(30) VALUE SPACES.
       01 PTR              PIC 99.
       01 SHORT            PIC X(8).
       01 CSV-LINE         PIC X(40)
                           VALUE "ADA,LOVELACE,,1815;LONDON".
       01 PARTS.
          05 PART          PIC X(10) OCCURS 4.
       01 LENS.
          05 PART-LEN      PIC 99 OCCURS 4.
       01 DELIM            PIC X.
       01 FIELDS-FOUND     PIC 99 VALUE 0.
       01 AMOUNT           PIC 9(7)V99 VALUE 1234.5.
       01 AMOUNT-TEXT      PIC X(10).
       01 COUNTERS.
          05 N-A           PIC 99 VALUE 0.
          05 N-LEAD        PIC 99 VALUE 0.
          05 N-ALL         PIC 99 VALUE 0.
       01 WORK             PIC X(20) VALUE "BANANA SPLIT".
       01 PHONE            PIC X(12) VALUE "(555) 123-45".
       01 LETTERS          PIC X(6) VALUE "AAABBA".
       01 I                PIC 9.
       PROCEDURE DIVISION.
       MAIN-PARA.
           STRING FIRST-NAME DELIMITED BY SPACE
                  " "        DELIMITED BY SIZE
                  LAST-NAME  DELIMITED BY SPACE
                  INTO FULL-NAME
           END-STRING
           DISPLAY "STRING:    [" FULL-NAME "]"

           MOVE 1 TO PTR
           STRING "TOO LONG FOR THIS" DELIMITED BY SIZE
                  INTO SHORT WITH POINTER PTR
               ON OVERFLOW DISPLAY "OVERFLOW:  [" SHORT "] PTR=" PTR
           END-STRING

           UNSTRING CSV-LINE DELIMITED BY "," OR ";"
               INTO PART(1) COUNT IN PART-LEN(1)
                    PART(2) COUNT IN PART-LEN(2)
                    PART(3) COUNT IN PART-LEN(3)
                    PART(4) DELIMITER IN DELIM COUNT IN PART-LEN(4)
               TALLYING IN FIELDS-FOUND
           END-UNSTRING
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 4
               DISPLAY "UNSTRING:  " I " [" PART(I) "] LEN "
                       PART-LEN(I)
           END-PERFORM
           DISPLAY "FIELDS:    " FIELDS-FOUND " DELIM [" DELIM "]"

           MOVE AMOUNT TO AMOUNT-TEXT
           INSPECT AMOUNT-TEXT REPLACING LEADING "0" BY " "
           DISPLAY "LEADING:   [" AMOUNT-TEXT "]"

           INSPECT WORK TALLYING N-A FOR ALL "A"
                                 N-ALL FOR CHARACTERS BEFORE " "
           INSPECT LETTERS TALLYING N-LEAD FOR LEADING "A"
           DISPLAY "TALLY:     A=" N-A " BEFORE-SPACE=" N-ALL
                   " LEADING-A=" N-LEAD
           INSPECT WORK REPLACING ALL "AN" BY "**"
                                  FIRST "S" BY "$"
           DISPLAY "REPLACE:   [" WORK "]"
           INSPECT PHONE CONVERTING "()-" TO "   "
           DISPLAY "CONVERT:   [" PHONE "]"

           DISPLAY "UPPER:     " FUNCTION UPPER-CASE("mixed Case")
           DISPLAY "LOWER:     " FUNCTION LOWER-CASE(LAST-NAME)
           DISPLAY "REVERSE:   " FUNCTION REVERSE("STRESSED")
           DISPLAY "TRIM:      [" FUNCTION TRIM(FIRST-NAME) "]"
           DISPLAY "LENGTH:    " FUNCTION LENGTH(FULL-NAME) " "
                   FUNCTION LENGTH(FUNCTION TRIM(FULL-NAME))
           DISPLAY "NUMVAL:    " FUNCTION NUMVAL(" -1,234.50 ")
           COMPUTE AMOUNT = FUNCTION MAX(3, 17, 5) * 2
                          + FUNCTION MOD(-7, 3)
           DISPLAY "MAX/MOD:   " AMOUNT
           DISPLAY "INTEGER:   " FUNCTION INTEGER(-2.5) " "
                   FUNCTION INTEGER-PART(-2.5)
           DISPLAY "ORD/CHAR:  " FUNCTION ORD("A") " "
                   FUNCTION CHAR(67)
           IF FUNCTION CURRENT-DATE(1:2) = "20"
               DISPLAY "DATE:      21ST CENTURY"
           END-IF
           STOP RUN.
