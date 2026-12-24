       IDENTIFICATION DIVISION.
       PROGRAM-ID. EX-MAP.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY MAP OF COBSTD.
       PROCEDURE DIVISION.
      *>@ Put two entries in, and take one out by name
           MOVE "PUT" TO STD-MAP-OP
           MOVE "ACME" TO STD-MAP-KEY
           MOVE "Acme Corp, Springfield" TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP
           MOVE "INITECH" TO STD-MAP-KEY
           MOVE "Initech, Austin" TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP

           MOVE "GET" TO STD-MAP-OP
           MOVE "ACME" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           DISPLAY STD-MAP-FOUND " " STD-MAP-VALUE(1:30)
      *>@ Ask for something that isn't there
           MOVE "HAS" TO STD-MAP-OP
           MOVE "GLOBEX" TO STD-MAP-KEY
           CALL "STD-MAP" USING STD-MAP
           DISPLAY STD-MAP-FOUND
      *>@ Go through them all, in any order
           MOVE "FIRST" TO STD-MAP-OP
           CALL "STD-MAP" USING STD-MAP
           PERFORM UNTIL STD-MAP-FOUND = "N"
               DISPLAY STD-MAP-KEY(1:9) STD-MAP-VALUE(1:30)
               MOVE "NEXT" TO STD-MAP-OP
               CALL "STD-MAP" USING STD-MAP
           END-PERFORM
           STOP RUN.
