      * The classic.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. HELLO.
       AUTHOR. Someone, a long time ago.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 GREETING          PIC X(20) VALUE "Hello, JVM!".
       01 COUNTER           PIC 9(2)  VALUE 3.
       PROCEDURE DIVISION.
       MAIN-PARA.
           DISPLAY GREETING
           DISPLAY "Counting down from " COUNTER
           PERFORM UNTIL COUNTER = 0
               DISPLAY "  " COUNTER "..."
               SUBTRACT 1 FROM COUNTER
           END-PERFORM
           DISPLAY 'Liftoff!'
           STOP RUN.
