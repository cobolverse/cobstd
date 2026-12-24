       IDENTIFICATION DIVISION.
       PROGRAM-ID. EX-DATE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY DATE OF COBSTD.
       PROCEDURE DIVISION.
      *>@ A month after January 31
           MOVE "ADD-MONTHS" TO STD-DATE-OP
           MOVE 20240131 TO STD-DATE-A
           MOVE 1 TO STD-DATE-N
           CALL "STD-DATE" USING STD-DATE
           DISPLAY STD-DATE-RESULT
      *>@ Days between two dates
           MOVE "DIFF" TO STD-DATE-OP
           MOVE 19991225 TO STD-DATE-A
           MOVE 20000101 TO STD-DATE-B
           CALL "STD-DATE" USING STD-DATE
           DISPLAY STD-DATE-N
      *>@ What day of the week was that?
           MOVE "DOW" TO STD-DATE-OP
           MOVE 20000101 TO STD-DATE-A
           CALL "STD-DATE" USING STD-DATE
           DISPLAY STD-DATE-NAME
      *>@ The ISO week, which can belong to another year
           MOVE "ISO-WEEK" TO STD-DATE-OP
           MOVE 20270101 TO STD-DATE-A
           CALL "STD-DATE" USING STD-DATE
           DISPLAY "week " STD-DATE-N " of " STD-DATE-RESULT
           STOP RUN.
