       IDENTIFICATION DIVISION.
       PROGRAM-ID. EX-STR.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY STR OF COBSTD.
       01 I PIC 99.
       PROCEDURE DIVISION.
      *>@ Split a line on commas, empty parts and all
           MOVE "SPLIT" TO STD-STR-OP
           MOVE "alpha,beta,,gamma" TO STD-STR-TEXT
           MOVE "," TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > STD-STR-PART-COUNT
               DISPLAY I " [" STD-STR-PART-TEXT(I)(1:10) "]"
           END-PERFORM
      *>@ Join the parts again with something else
           MOVE "JOIN" TO STD-STR-OP
           MOVE " + " TO STD-STR-ARG
           MOVE 3 TO STD-STR-ARG-LEN
           CALL "STD-STR" USING STD-STR
           DISPLAY STD-STR-RESULT(1:STD-STR-RESULT-LEN)
      *>@ Replace every occurrence
           MOVE "REPLACE" TO STD-STR-OP
           MOVE "one fish two fish" TO STD-STR-TEXT
           MOVE "fish" TO STD-STR-ARG
           MOVE 0 TO STD-STR-ARG-LEN
           MOVE "whale" TO STD-STR-WITH
           CALL "STD-STR" USING STD-STR
           DISPLAY STD-STR-RESULT(1:STD-STR-RESULT-LEN)
           DISPLAY STD-STR-POS " replaced"
           STOP RUN.
