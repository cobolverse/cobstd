      *> cobstd STD-SORT: in-place heapsort of fixed-length records.
      *> Interface: copy/sort.cpy
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-SORT.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 W-N        PIC S9(9) COMP-5.
       01 W-L        PIC S9(9) COMP-5.
       01 W-END      PIC S9(9) COMP-5.
       01 W-ROOT     PIC S9(9) COMP-5.
       01 W-CHILD    PIC S9(9) COMP-5.
       01 W-A        PIC S9(9) COMP-5.
       01 W-B        PIC S9(9) COMP-5.
       01 W-OFF-A    PIC S9(9) COMP-5.
       01 W-OFF-B    PIC S9(9) COMP-5.
       01 W-K        PIC S9(4) COMP-5.
       01 W-CMP      PIC S9 COMP-5.
       01 W-TMP      PIC X(4096).
       LINKAGE SECTION.
       COPY SORT OF COBSTD.
       01 L-TABLE    PIC X(200000000).
       PROCEDURE DIVISION USING STD-SORT L-TABLE.
       MAIN-PARA.
           MOVE "00" TO STD-SORT-STATUS
           MOVE STD-SORT-COUNT TO W-N
           MOVE STD-SORT-RECLEN TO W-L
           PERFORM CHECK-ARGS
           IF STD-SORT-STATUS = "00" AND W-N > 1
      *>       build a max-heap, then move the max to the end
               COMPUTE W-ROOT = W-N / 2
               PERFORM UNTIL W-ROOT < 1
                   MOVE W-N TO W-END
                   PERFORM SIFT-DOWN
                   SUBTRACT 1 FROM W-ROOT
               END-PERFORM
               MOVE W-N TO W-END
               PERFORM UNTIL W-END <= 1
                   MOVE 1 TO W-A
                   MOVE W-END TO W-B
                   PERFORM SWAP
                   SUBTRACT 1 FROM W-END
                   MOVE 1 TO W-ROOT
                   PERFORM SIFT-DOWN
               END-PERFORM
           END-IF
           GOBACK.

       CHECK-ARGS.
           IF W-L < 1 OR W-L > 4096
              OR STD-SORT-KEYS < 1 OR STD-SORT-KEYS > 8
               MOVE "BA" TO STD-SORT-STATUS
           ELSE
               PERFORM VARYING W-K FROM 1 BY 1
                       UNTIL W-K > STD-SORT-KEYS
                   IF STD-SORT-KEY-POS(W-K) < 1
                      OR STD-SORT-KEY-LEN(W-K) < 1
                      OR STD-SORT-KEY-POS(W-K) + STD-SORT-KEY-LEN(W-K)
                         - 1 > W-L
                      OR (STD-SORT-KEY-DIR(W-K) NOT = "A"
                          AND STD-SORT-KEY-DIR(W-K) NOT = "D")
                       MOVE "BA" TO STD-SORT-STATUS
                   END-IF
               END-PERFORM
           END-IF.

      *> Sift record W-ROOT down within records 1..W-END.
       SIFT-DOWN.
           PERFORM UNTIL W-ROOT * 2 > W-END
               COMPUTE W-CHILD = W-ROOT * 2
               IF W-CHILD + 1 <= W-END
                   MOVE W-CHILD TO W-A
                   COMPUTE W-B = W-CHILD + 1
                   PERFORM COMPARE
                   IF W-CMP < 0
                       ADD 1 TO W-CHILD
                   END-IF
               END-IF
               MOVE W-ROOT TO W-A
               MOVE W-CHILD TO W-B
               PERFORM COMPARE
               IF W-CMP < 0
                   PERFORM SWAP
                   MOVE W-CHILD TO W-ROOT
               ELSE
                   EXIT PERFORM
               END-IF
           END-PERFORM.

      *> W-CMP = -1, 0, 1 as record W-A sorts before/with/after W-B.
       COMPARE.
           MOVE 0 TO W-CMP
           COMPUTE W-OFF-A = (W-A - 1) * W-L
           COMPUTE W-OFF-B = (W-B - 1) * W-L
           PERFORM VARYING W-K FROM 1 BY 1
                   UNTIL W-K > STD-SORT-KEYS OR W-CMP NOT = 0
               IF L-TABLE(W-OFF-A + STD-SORT-KEY-POS(W-K):
                          STD-SORT-KEY-LEN(W-K))
                < L-TABLE(W-OFF-B + STD-SORT-KEY-POS(W-K):
                          STD-SORT-KEY-LEN(W-K))
                   MOVE -1 TO W-CMP
               ELSE
                   IF L-TABLE(W-OFF-A + STD-SORT-KEY-POS(W-K):
                              STD-SORT-KEY-LEN(W-K))
                    > L-TABLE(W-OFF-B + STD-SORT-KEY-POS(W-K):
                              STD-SORT-KEY-LEN(W-K))
                       MOVE 1 TO W-CMP
                   END-IF
               END-IF
               IF STD-SORT-KEY-DIR(W-K) = "D"
                   COMPUTE W-CMP = 0 - W-CMP
               END-IF
           END-PERFORM.

       SWAP.
           COMPUTE W-OFF-A = (W-A - 1) * W-L + 1
           COMPUTE W-OFF-B = (W-B - 1) * W-L + 1
           MOVE L-TABLE(W-OFF-A:W-L) TO W-TMP(1:W-L)
           MOVE L-TABLE(W-OFF-B:W-L) TO L-TABLE(W-OFF-A:W-L)
           MOVE W-TMP(1:W-L) TO L-TABLE(W-OFF-B:W-L).

       END PROGRAM STD-SORT.
