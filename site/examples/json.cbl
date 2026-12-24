       IDENTIFICATION DIVISION.
       PROGRAM-ID. EX-JSON.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY JSON OF COBSTD.
       PROCEDURE DIVISION.
      *>@ Parse a document and ask for one value
           MOVE "PARSE" TO STD-JSON-OP
           MOVE '{"id": 7, "tags": ["a", "b"], "due": 1.5e2}'
               TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON

           MOVE "GET" TO STD-JSON-OP
           MOVE "$.tags[1]" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           DISPLAY STD-JSON-VALUE(1:STD-JSON-VALUE-LEN)
      *>@ Numbers arrive as numbers
           MOVE "$.due" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           DISPLAY STD-JSON-NUMBER
      *>@ A mistake says where it is
           MOVE "PARSE" TO STD-JSON-OP
           MOVE '{"id": 07}' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           DISPLAY STD-JSON-STATUS " at " STD-JSON-ERROR-POS
      *>@ Build a document
           MOVE "RESET" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           MOVE "ADD" TO STD-JSON-OP
           MOVE "O" TO STD-JSON-TYPE
           CALL "STD-JSON" USING STD-JSON
           MOVE "name" TO STD-JSON-KEY
           MOVE "S" TO STD-JSON-TYPE
           MOVE 'say "hi"' TO STD-JSON-VALUE
           MOVE 0 TO STD-JSON-VALUE-LEN
           CALL "STD-JSON" USING STD-JSON
           MOVE "STRINGIFY" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           DISPLAY STD-JSON-TEXT(1:STD-JSON-TEXT-LEN)
           STOP RUN.
