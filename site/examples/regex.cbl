       IDENTIFICATION DIVISION.
       PROGRAM-ID. EX-REGEX.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY REGEX OF COBSTD.
       PROCEDURE DIVISION.
      *>@ Find a match and its groups
           MOVE "FIND" TO STD-REGEX-OP
           MOVE "([A-Z]{3})-(\d+)" TO STD-REGEX-PATTERN
           MOVE "order ABC-1042 shipped" TO STD-REGEX-TEXT
           CALL "STD-REGEX" USING STD-REGEX
           DISPLAY "at " STD-REGEX-MATCH-POS
           DISPLAY "number " STD-REGEX-TEXT
               (STD-REGEX-G-POS(3):STD-REGEX-G-LEN(3))
      *>@ Replace, with groups
           MOVE "REPLACE" TO STD-REGEX-OP
           MOVE "(\w+)@([\w.]+)" TO STD-REGEX-PATTERN
           MOVE "write to grace@navy.mil today" TO STD-REGEX-TEXT
           MOVE "$1 at $2" TO STD-REGEX-WITH
           CALL "STD-REGEX" USING STD-REGEX
           DISPLAY STD-REGEX-RESULT(1:STD-REGEX-RESULT-LEN)
      *>@ A runaway pattern stops after five million steps
           MOVE "MATCH" TO STD-REGEX-OP
           MOVE "(a+)+b" TO STD-REGEX-PATTERN
           MOVE ALL "a" TO STD-REGEX-TEXT(1:40)
           MOVE 40 TO STD-REGEX-TEXT-LEN
           CALL "STD-REGEX" USING STD-REGEX
           DISPLAY STD-REGEX-STATUS
           STOP RUN.
