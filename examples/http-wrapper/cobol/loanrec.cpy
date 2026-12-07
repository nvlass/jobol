      * Record layouts shared by LOAN-CALC (WORKING-STORAGE) and AMORT
      * (LINKAGE SECTION). Caller and callee must agree byte for byte:
      * that is what the copybook guarantees.
       01 LOAN-REQUEST.
          05 PRINCIPAL         PIC 9(7)V99   COMP-3.
          05 ANNUAL-RATE       PIC 99V999    COMP-3.
          05 YEARS             PIC 99.
       01 LOAN-RESULT.
          05 MONTHLY-PAYMENT   PIC 9(7)V99   COMP-3.
          05 TOTAL-PAID        PIC 9(9)V99   COMP-3.
          05 TOTAL-INTEREST    PIC 9(9)V99   COMP-3.
          05 SCHEDULE OCCURS 12.
             10 MONTH-NO       PIC 999.
             10 INTEREST-PART  PIC 9(7)V99.
             10 PRINCIPAL-PART PIC 9(7)V99.
             10 BALANCE        PIC 9(7)V99.
