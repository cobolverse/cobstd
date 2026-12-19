       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-MAP.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY MAP OF COBSTD REPLACING ==1009== BY ==101==.
       01 N    PIC Z(8)9.
       01 I    PIC 9(4).
       01 SEEN PIC 9(4) VALUE 0.
       PROCEDURE DIVISION.
           MOVE "PUT" TO STD-MAP-OP
           MOVE "ACME" TO STD-MAP-KEY
           MOVE "Acme Corp, Springfield" TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP
           MOVE "GLOBEX" TO STD-MAP-KEY
           MOVE "Globex, Cypress Creek" TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP
           MOVE "ACME" TO STD-MAP-KEY
           MOVE "Acme Corp, Shelbyville" TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP
           MOVE STD-MAP-COUNT TO N
           DISPLAY "put replaced=" STD-MAP-FOUND " count=" N

           MOVE "GET" TO STD-MAP-OP
           MOVE "ACME" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           DISPLAY "get ACME " STD-MAP-FOUND " " STD-MAP-VALUE(1:30)
           MOVE "INITECH" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           DISPLAY "get INITECH " STD-MAP-FOUND

           MOVE "DEL" TO STD-MAP-OP
           MOVE "ACME" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           MOVE "HAS" TO STD-MAP-OP
           CALL "STD-MAP" USING STD-MAP
           DISPLAY "after del has ACME " STD-MAP-FOUND

      *>   fill to 100 of 101 slots: collisions, tombstones, wraparound
           MOVE "PUT" TO STD-MAP-OP
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 99
               MOVE SPACES TO STD-MAP-KEY
               STRING "K" I DELIMITED BY SIZE INTO STD-MAP-KEY
               MOVE I TO STD-MAP-VALUE
               CALL "STD-MAP" USING STD-MAP
           END-PERFORM
           MOVE STD-MAP-COUNT TO N
           DISPLAY "filled count=" N " status=" STD-MAP-STATUS
           MOVE "GET" TO STD-MAP-OP
           MOVE "K0077" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           DISPLAY "get K0077 " STD-MAP-FOUND " " STD-MAP-VALUE(1:4)
           MOVE "PUT" TO STD-MAP-OP
           MOVE "ONE-MORE" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           MOVE "TWO-MORE" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           MOVE STD-MAP-COUNT TO N
           DISPLAY "over capacity status=" STD-MAP-STATUS " count=" N

           MOVE "FIRST" TO STD-MAP-OP
           CALL "STD-MAP" USING STD-MAP
           PERFORM UNTIL STD-MAP-FOUND = "N"
               ADD 1 TO SEEN
               MOVE "NEXT" TO STD-MAP-OP
               CALL "STD-MAP" USING STD-MAP
           END-PERFORM
           DISPLAY "iterated " SEEN

           MOVE "CLEAR" TO STD-MAP-OP
           CALL "STD-MAP" USING STD-MAP
           MOVE STD-MAP-COUNT TO N
           DISPLAY "cleared count=" N
           STOP RUN.
