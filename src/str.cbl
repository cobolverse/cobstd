      *> cobstd STD-STR: string operations. Interface: copy/str.cpy
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-STR.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 W-TLEN     PIC S9(9) COMP-5.
       01 W-ALEN     PIC S9(9) COMP-5.
       01 W-WLEN     PIC S9(9) COMP-5.
       01 W-I        PIC S9(9) COMP-5.
       01 W-J        PIC S9(9) COMP-5.
       01 W-N        PIC S9(9) COMP-5.
       01 W-START    PIC S9(9) COMP-5.
       01 W-OUT      PIC S9(9) COMP-5.
       01 W-LAST     PIC S9(9) COMP-5.
       LINKAGE SECTION.
       COPY STR OF COBSTD.
       PROCEDURE DIVISION USING STD-STR.
       MAIN-PARA.
           MOVE "00" TO STD-STR-STATUS
           PERFORM SET-LENGTHS
           EVALUATE STD-STR-OP
               WHEN "SPLIT"    PERFORM DO-SPLIT
               WHEN "JOIN"     PERFORM DO-JOIN
               WHEN "REPLACE"  PERFORM DO-REPLACE
               WHEN "FIND"     PERFORM DO-FIND
               WHEN "COUNT"    PERFORM DO-COUNT
               WHEN "STARTS"   PERFORM DO-STARTS
               WHEN "ENDS"     PERFORM DO-ENDS
               WHEN "PAD-LEFT" PERFORM DO-PAD-LEFT
               WHEN OTHER      MOVE "BO" TO STD-STR-STATUS
           END-EVALUATE
           GOBACK.

       SET-LENGTHS.
           MOVE STD-STR-TEXT-LEN TO W-TLEN
           IF W-TLEN = 0
               MOVE 4096 TO W-TLEN
               PERFORM UNTIL W-TLEN = 0
                   IF STD-STR-TEXT(W-TLEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-TLEN
               END-PERFORM
           END-IF
           IF W-TLEN > 4096
               MOVE 4096 TO W-TLEN
           END-IF
           MOVE STD-STR-ARG-LEN TO W-ALEN
           IF W-ALEN = 0
               MOVE 256 TO W-ALEN
               PERFORM UNTIL W-ALEN = 0
                   IF STD-STR-ARG(W-ALEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-ALEN
               END-PERFORM
               IF W-ALEN = 0
                   MOVE 1 TO W-ALEN
               END-IF
           END-IF
           IF W-ALEN > 256
               MOVE 256 TO W-ALEN
           END-IF
           MOVE STD-STR-WITH-LEN TO W-WLEN
           IF W-WLEN = 0
               MOVE 256 TO W-WLEN
               PERFORM UNTIL W-WLEN = 0
                   IF STD-STR-WITH(W-WLEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-WLEN
               END-PERFORM
           END-IF
           IF W-WLEN > 256
               MOVE 256 TO W-WLEN
           END-IF.

       DO-SPLIT.
           MOVE 0 TO STD-STR-PART-COUNT
           MOVE 1 TO W-START
           MOVE 1 TO W-I
           COMPUTE W-LAST = W-TLEN - W-ALEN + 1
           PERFORM UNTIL W-I > W-LAST
               IF STD-STR-TEXT(W-I:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   PERFORM ADD-PART
                   ADD W-ALEN TO W-I
                   MOVE W-I TO W-START
               ELSE
                   ADD 1 TO W-I
               END-IF
           END-PERFORM
           COMPUTE W-I = W-TLEN + 1
           PERFORM ADD-PART.

       ADD-PART.
           IF STD-STR-PART-COUNT >= 100
               MOVE "OV" TO STD-STR-STATUS
           ELSE
               ADD 1 TO STD-STR-PART-COUNT
               COMPUTE W-N = W-I - W-START
               MOVE SPACES TO STD-STR-PART-TEXT(STD-STR-PART-COUNT)
               IF W-N > 256
                   MOVE 256 TO W-N
                   MOVE "OV" TO STD-STR-STATUS
               END-IF
               MOVE W-N TO STD-STR-PART-LEN(STD-STR-PART-COUNT)
               IF W-N > 0
                   MOVE STD-STR-TEXT(W-START:W-N)
                     TO STD-STR-PART-TEXT(STD-STR-PART-COUNT)(1:W-N)
               END-IF
           END-IF.

       DO-JOIN.
           MOVE SPACES TO STD-STR-RESULT
           MOVE 0 TO W-OUT
           PERFORM VARYING W-J FROM 1 BY 1
                   UNTIL W-J > STD-STR-PART-COUNT OR W-J > 100
               IF W-J > 1
                   MOVE W-ALEN TO W-N
                   MOVE 1 TO W-START
                   PERFORM APPEND-ARG
               END-IF
               MOVE STD-STR-PART-LEN(W-J) TO W-N
               IF W-N > 256
                   MOVE 256 TO W-N
               END-IF
               IF W-N > 0
                   IF W-OUT + W-N > 4096
                       MOVE "OV" TO STD-STR-STATUS
                       COMPUTE W-N = 4096 - W-OUT
                   END-IF
                   IF W-N > 0
                       MOVE STD-STR-PART-TEXT(W-J)(1:W-N)
                         TO STD-STR-RESULT(W-OUT + 1:W-N)
                       ADD W-N TO W-OUT
                   END-IF
               END-IF
           END-PERFORM
           MOVE W-OUT TO STD-STR-RESULT-LEN.

       APPEND-ARG.
           IF W-OUT + W-N > 4096
               MOVE "OV" TO STD-STR-STATUS
               COMPUTE W-N = 4096 - W-OUT
           END-IF
           IF W-N > 0
               MOVE STD-STR-ARG(W-START:W-N)
                 TO STD-STR-RESULT(W-OUT + 1:W-N)
               ADD W-N TO W-OUT
           END-IF.

       DO-REPLACE.
           MOVE SPACES TO STD-STR-RESULT
           MOVE 0 TO W-OUT
           MOVE 0 TO STD-STR-POS
           MOVE 1 TO W-I
           PERFORM UNTIL W-I > W-TLEN
               IF W-I + W-ALEN - 1 <= W-TLEN
                  AND STD-STR-TEXT(W-I:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   ADD 1 TO STD-STR-POS
                   IF W-WLEN > 0
                       MOVE W-WLEN TO W-N
                       IF W-OUT + W-N > 4096
                           MOVE "OV" TO STD-STR-STATUS
                           COMPUTE W-N = 4096 - W-OUT
                       END-IF
                       IF W-N > 0
                           MOVE STD-STR-WITH(1:W-N)
                             TO STD-STR-RESULT(W-OUT + 1:W-N)
                           ADD W-N TO W-OUT
                       END-IF
                   END-IF
                   ADD W-ALEN TO W-I
               ELSE
                   IF W-OUT < 4096
                       ADD 1 TO W-OUT
                       MOVE STD-STR-TEXT(W-I:1)
                         TO STD-STR-RESULT(W-OUT:1)
                   ELSE
                       MOVE "OV" TO STD-STR-STATUS
                   END-IF
                   ADD 1 TO W-I
               END-IF
           END-PERFORM
           MOVE W-OUT TO STD-STR-RESULT-LEN.

       DO-FIND.
           MOVE 0 TO STD-STR-POS
           MOVE STD-STR-START TO W-I
           IF W-I < 1
               MOVE 1 TO W-I
           END-IF
           COMPUTE W-LAST = W-TLEN - W-ALEN + 1
           PERFORM UNTIL W-I > W-LAST
               IF STD-STR-TEXT(W-I:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   MOVE W-I TO STD-STR-POS
                   EXIT PERFORM
               END-IF
               ADD 1 TO W-I
           END-PERFORM.

       DO-COUNT.
           MOVE 0 TO STD-STR-POS
           MOVE 1 TO W-I
           COMPUTE W-LAST = W-TLEN - W-ALEN + 1
           PERFORM UNTIL W-I > W-LAST
               IF STD-STR-TEXT(W-I:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   ADD 1 TO STD-STR-POS
                   ADD W-ALEN TO W-I
               ELSE
                   ADD 1 TO W-I
               END-IF
           END-PERFORM.

       DO-STARTS.
           MOVE 0 TO STD-STR-POS
           IF W-ALEN <= W-TLEN
               IF STD-STR-TEXT(1:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   MOVE 1 TO STD-STR-POS
               END-IF
           END-IF.

       DO-ENDS.
           MOVE 0 TO STD-STR-POS
           IF W-ALEN <= W-TLEN
               COMPUTE W-I = W-TLEN - W-ALEN + 1
               IF STD-STR-TEXT(W-I:W-ALEN) = STD-STR-ARG(1:W-ALEN)
                   MOVE 1 TO STD-STR-POS
               END-IF
           END-IF.

       DO-PAD-LEFT.
           MOVE STD-STR-RESULT-LEN TO W-N
           IF W-N < 1 OR W-N > 4096
               MOVE "BA" TO STD-STR-STATUS
           ELSE
               INSPECT STD-STR-RESULT(1:W-N)
                   REPLACING CHARACTERS BY STD-STR-ARG(1:1)
               IF W-TLEN > 0
                   IF W-TLEN > W-N
                       COMPUTE W-I = W-TLEN - W-N + 1
                       MOVE STD-STR-TEXT(W-I:W-N)
                         TO STD-STR-RESULT(1:W-N)
                       MOVE "OV" TO STD-STR-STATUS
                   ELSE
                       COMPUTE W-I = W-N - W-TLEN + 1
                       MOVE STD-STR-TEXT(1:W-TLEN)
                         TO STD-STR-RESULT(W-I:W-TLEN)
                   END-IF
               END-IF
               IF W-N < 4096
                   MOVE SPACES TO STD-STR-RESULT(W-N + 1:)
               END-IF
           END-IF.

       END PROGRAM STD-STR.
