      *> cobstd STD-MAP: open-addressing hash map. Interface:
      *> copy/map.cpy. The slots are declared here with OCCURS
      *> DEPENDING ON the caller's capacity, so one STD-MAP serves
      *> maps of any size.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-MAP.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 W-H        PIC 9(18) COMP-5.
       01 W-I        PIC S9(9) COMP-5.
       01 W-KLEN     PIC S9(9) COMP-5.
       01 W-SLOT     PIC S9(9) COMP-5.
       01 W-FREE     PIC S9(9) COMP-5.
       01 W-PROBES   PIC S9(9) COMP-5.
       01 W-HIT      PIC X.
       LINKAGE SECTION.
       01 STD-MAP.
          05 STD-MAP-OP          PIC X(8).
          05 STD-MAP-STATUS      PIC XX.
          05 STD-MAP-FOUND       PIC X.
          05 STD-MAP-KEY         PIC X(64).
          05 STD-MAP-VALUE       PIC X(256).
          05 STD-MAP-COUNT       PIC 9(9) COMP-5.
          05 STD-MAP-ITER        PIC 9(9) COMP-5.
          05 STD-MAP-CAPACITY    PIC 9(9) COMP-5.
          05 STD-MAP-SLOT        OCCURS 1 TO 800000 TIMES
                                 DEPENDING ON STD-MAP-CAPACITY.
             10 STD-MAP-S-STATE     PIC X.
             10 STD-MAP-S-KEY       PIC X(64).
             10 STD-MAP-S-VALUE     PIC X(256).
       PROCEDURE DIVISION USING STD-MAP.
       MAIN-PARA.
           MOVE "00" TO STD-MAP-STATUS
           MOVE "N" TO STD-MAP-FOUND
           EVALUATE STD-MAP-OP
               WHEN "PUT"
                   PERFORM LOOKUP
                   IF W-HIT = "Y"
                       MOVE "Y" TO STD-MAP-FOUND
                       MOVE STD-MAP-VALUE TO STD-MAP-S-VALUE(W-SLOT)
                   ELSE
                       IF W-FREE = 0
                       OR STD-MAP-COUNT >= STD-MAP-CAPACITY
                           MOVE "FU" TO STD-MAP-STATUS
                       ELSE
                           MOVE "U" TO STD-MAP-S-STATE(W-FREE)
                           MOVE STD-MAP-KEY TO STD-MAP-S-KEY(W-FREE)
                           MOVE STD-MAP-VALUE
                             TO STD-MAP-S-VALUE(W-FREE)
                           ADD 1 TO STD-MAP-COUNT
                       END-IF
                   END-IF
               WHEN "GET"
                   PERFORM LOOKUP
                   IF W-HIT = "Y"
                       MOVE "Y" TO STD-MAP-FOUND
                       MOVE STD-MAP-S-VALUE(W-SLOT) TO STD-MAP-VALUE
                   ELSE
                       MOVE SPACES TO STD-MAP-VALUE
                   END-IF
               WHEN "HAS"
                   PERFORM LOOKUP
                   MOVE W-HIT TO STD-MAP-FOUND
               WHEN "DEL"
                   PERFORM LOOKUP
                   IF W-HIT = "Y"
                       MOVE "Y" TO STD-MAP-FOUND
      *>               a tombstone keeps later probe chains intact
                       MOVE "D" TO STD-MAP-S-STATE(W-SLOT)
                       MOVE SPACES TO STD-MAP-S-KEY(W-SLOT)
                       SUBTRACT 1 FROM STD-MAP-COUNT
                   END-IF
               WHEN "CLEAR"
                   PERFORM VARYING W-I FROM 1 BY 1
                           UNTIL W-I > STD-MAP-CAPACITY
                       MOVE SPACE TO STD-MAP-S-STATE(W-I)
                   END-PERFORM
                   MOVE 0 TO STD-MAP-COUNT STD-MAP-ITER
               WHEN "FIRST"
                   MOVE 0 TO STD-MAP-ITER
                   PERFORM NEXT-ENTRY
               WHEN "NEXT"
                   PERFORM NEXT-ENTRY
               WHEN OTHER
                   MOVE "BO" TO STD-MAP-STATUS
           END-EVALUATE
           GOBACK.

      *> Hash the key (up to its last non-space) and probe linearly.
      *> W-HIT/W-SLOT: where the key is; W-FREE: first reusable slot.
       LOOKUP.
           MOVE "N" TO W-HIT
           MOVE 0 TO W-FREE
           MOVE 64 TO W-KLEN
           PERFORM UNTIL W-KLEN = 0
               IF STD-MAP-KEY(W-KLEN:1) NOT = SPACE
                   EXIT PERFORM
               END-IF
               SUBTRACT 1 FROM W-KLEN
           END-PERFORM
           MOVE 5381 TO W-H
           PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > W-KLEN
               COMPUTE W-H = FUNCTION MOD(W-H * 33
                   + FUNCTION ORD(STD-MAP-KEY(W-I:1)), 2147483647)
           END-PERFORM
           COMPUTE W-SLOT = FUNCTION MOD(W-H, STD-MAP-CAPACITY) + 1
           PERFORM VARYING W-PROBES FROM 1 BY 1
                   UNTIL W-PROBES > STD-MAP-CAPACITY
               EVALUATE STD-MAP-S-STATE(W-SLOT)
                   WHEN "U"
                       IF STD-MAP-S-KEY(W-SLOT) = STD-MAP-KEY
                           MOVE "Y" TO W-HIT
                           EXIT PERFORM
                       END-IF
                   WHEN "D"
                       IF W-FREE = 0
                           MOVE W-SLOT TO W-FREE
                       END-IF
                   WHEN OTHER
                       IF W-FREE = 0
                           MOVE W-SLOT TO W-FREE
                       END-IF
                       EXIT PERFORM
               END-EVALUATE
               ADD 1 TO W-SLOT
               IF W-SLOT > STD-MAP-CAPACITY
                   MOVE 1 TO W-SLOT
               END-IF
           END-PERFORM.

       NEXT-ENTRY.
           MOVE "N" TO STD-MAP-FOUND
           PERFORM UNTIL STD-MAP-ITER >= STD-MAP-CAPACITY
               ADD 1 TO STD-MAP-ITER
               IF STD-MAP-S-STATE(STD-MAP-ITER) = "U"
                   MOVE "Y" TO STD-MAP-FOUND
                   MOVE STD-MAP-S-KEY(STD-MAP-ITER) TO STD-MAP-KEY
                   MOVE STD-MAP-S-VALUE(STD-MAP-ITER) TO STD-MAP-VALUE
                   EXIT PERFORM
               END-IF
           END-PERFORM.

       END PROGRAM STD-MAP.
