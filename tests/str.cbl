       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-STR.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY STR OF COBSTD.
       01 I PIC 99.
       01 N PIC Z(4)9.
       01 L PIC Z(4)9.
       PROCEDURE DIVISION.
           MOVE "SPLIT" TO STD-STR-OP
           MOVE "alpha,beta,,gamma" TO STD-STR-TEXT
           MOVE "," TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-PART-COUNT TO N
           DISPLAY "split " STD-STR-STATUS " " N
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > STD-STR-PART-COUNT
               MOVE STD-STR-PART-LEN(I) TO L
               DISPLAY "  [" L "] <"
                 STD-STR-PART-TEXT(I)(1:STD-STR-PART-LEN(I) + 1) ">"
           END-PERFORM

           MOVE "JOIN" TO STD-STR-OP
           MOVE " | " TO STD-STR-ARG
           MOVE 3 TO STD-STR-ARG-LEN
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-RESULT-LEN TO N
           DISPLAY "join <" STD-STR-RESULT(1:STD-STR-RESULT-LEN) "> " N
           MOVE 0 TO STD-STR-ARG-LEN

           MOVE "REPLACE" TO STD-STR-OP
           MOVE "the cat sat on the mat" TO STD-STR-TEXT
           MOVE "at" TO STD-STR-ARG
           MOVE "og" TO STD-STR-WITH
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "replace <" STD-STR-RESULT(1:STD-STR-RESULT-LEN)
             "> " N

           MOVE "the " TO STD-STR-ARG
           MOVE 4 TO STD-STR-ARG-LEN
           MOVE SPACES TO STD-STR-WITH
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "delete <" STD-STR-RESULT(1:STD-STR-RESULT-LEN)
             "> " N

           MOVE 0 TO STD-STR-ARG-LEN
           MOVE "FIND" TO STD-STR-OP
           MOVE "at" TO STD-STR-ARG
           MOVE 7 TO STD-STR-START
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "find " N
           MOVE "dog" TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "find dog " N

           MOVE "COUNT" TO STD-STR-OP
           MOVE "at" TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "count " N

           MOVE "STARTS" TO STD-STR-OP
           MOVE "the c" TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "starts " N
           MOVE "ENDS" TO STD-STR-OP
           MOVE "mat" TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
           MOVE STD-STR-POS TO N
           DISPLAY "ends " N

           MOVE "PAD-LEFT" TO STD-STR-OP
           MOVE "42" TO STD-STR-TEXT
           MOVE "0" TO STD-STR-ARG
           MOVE 6 TO STD-STR-RESULT-LEN
           CALL "STD-STR" USING STD-STR
           DISPLAY "pad <" STD-STR-RESULT(1:8) ">"

           MOVE "NOPE" TO STD-STR-OP
           CALL "STD-STR" USING STD-STR
           DISPLAY "bad op " STD-STR-STATUS
           STOP RUN.
