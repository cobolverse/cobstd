       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-JSON.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY JSON OF COBSTD.
       01 I     PIC 9(4).
       01 N     PIC Z(8)9.
       01 D     PIC 9.
       01 DOC   PIC X(400).
       01 AMT   PIC -9(5).99.
      *> SHOW prints SHOW-IN(1:SHOW-LEN) with bytes over 127 as <xx>:
      *> gcobol's DISPLAY re-encodes PIC X as CP1252, so raw UTF-8
      *> would print differently on each compiler.
       01 SHOW-IN   PIC X(1024).
       01 SHOW-LEN  PIC 9(4).
       01 SHOW-OUT  PIC X(2048).
       01 SHOW-J    PIC 9(4).
       01 SHOW-K    PIC 9(4).
       01 SHOW-B    PIC 999.
       01 SHOW-H    PIC 99.
       01 HEXD      PIC X(16) VALUE "0123456789abcdef".
       PROCEDURE DIVISION.
           STRING '{"order": {"id": 1042, "paid": true, '
                  '"customer": "Ana \"Q\" P\u00e9rez", '
                  '"note": null, "lines": [{"sku": "A-1", '
                  '"qty": 2, "price": 19.95}, {"sku": "B-7", '
                  '"qty": 1, "price": -3.5e2}], "tags": []}, '
                  '"emoji": "\ud83d\ude00", "esc": "a\tb\\c/\n"}'
               DELIMITED BY SIZE INTO DOC
           MOVE "PARSE" TO STD-JSON-OP
           MOVE DOC TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-COUNT TO N
           DISPLAY "parse " STD-JSON-STATUS " entries" N
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > STD-JSON-COUNT
               MOVE STD-JSON-E-DEPTH(I) TO D
               MOVE STD-JSON-E-VALUE(I) TO SHOW-IN
               MOVE STD-JSON-E-LEN(I) TO SHOW-LEN
               PERFORM SHOW
               DISPLAY D " " STD-JSON-E-TYPE(I) " "
                 STD-JSON-E-PATH(I)(1:24) " ["
                 STD-JSON-E-KEY(I)(1:8) "] "
                 SHOW-OUT(1:SHOW-K)
           END-PERFORM

           MOVE "GET" TO STD-JSON-OP
           MOVE "$.order.lines[1].price" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-NUMBER TO AMT
           DISPLAY "get " STD-JSON-TYPE " " STD-JSON-VALUE(1:10)
             " = " AMT
           MOVE "$.order.lines[0].price" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           COMPUTE AMT = STD-JSON-NUMBER * 2
           DISPLAY "2 x price = " AMT
           MOVE "$.order.missing" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "get missing " STD-JSON-STATUS

           MOVE "SIZE" TO STD-JSON-OP
           MOVE "$.order.lines" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-SIZE TO N
           DISPLAY "size lines" N
           MOVE "$.order" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-SIZE TO N
           DISPLAY "size order" N

           MOVE "STRINGIFY" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "stringify " STD-JSON-STATUS
           MOVE STD-JSON-TEXT TO SHOW-IN
           MOVE STD-JSON-TEXT-LEN TO SHOW-LEN
           PERFORM SHOW
           DISPLAY SHOW-OUT(1:SHOW-K)

      *>   build a document
           MOVE "RESET" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           MOVE "ADD" TO STD-JSON-OP
           MOVE "O" TO STD-JSON-TYPE
           CALL "STD-JSON" USING STD-JSON
           MOVE "name" TO STD-JSON-KEY
           MOVE "S" TO STD-JSON-TYPE
           MOVE "cobstd" TO STD-JSON-VALUE
           CALL "STD-JSON" USING STD-JSON
           MOVE "compilers" TO STD-JSON-KEY
           MOVE "A" TO STD-JSON-TYPE
           CALL "STD-JSON" USING STD-JSON
           MOVE "S" TO STD-JSON-TYPE
           MOVE "GnuCOBOL" TO STD-JSON-VALUE
           CALL "STD-JSON" USING STD-JSON
           MOVE "gcobol" TO STD-JSON-VALUE
           CALL "STD-JSON" USING STD-JSON
           MOVE "CLOSE" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           MOVE "ADD" TO STD-JSON-OP
           MOVE "version" TO STD-JSON-KEY
           MOVE "N" TO STD-JSON-TYPE
           MOVE "0.1" TO STD-JSON-VALUE
           CALL "STD-JSON" USING STD-JSON
           MOVE "stable" TO STD-JSON-KEY
           MOVE "F" TO STD-JSON-TYPE
           CALL "STD-JSON" USING STD-JSON
           MOVE "STRINGIFY" TO STD-JSON-OP
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "built " STD-JSON-TEXT(1:STD-JSON-TEXT-LEN)
           MOVE "GET" TO STD-JSON-OP
           MOVE "$.compilers[1]" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "built get " STD-JSON-STATUS " "
             STD-JSON-VALUE(1:STD-JSON-VALUE-LEN)

      *>   errors
           MOVE "PARSE" TO STD-JSON-OP
           MOVE '{"a": [1, 2,]}' TO STD-JSON-TEXT
           MOVE 0 TO STD-JSON-TEXT-LEN
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-ERROR-POS TO N
           DISPLAY "trailing comma " STD-JSON-STATUS " at" N
           MOVE '[01]' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           MOVE STD-JSON-ERROR-POS TO N
           DISPLAY "leading zero " STD-JSON-STATUS " at" N
           MOVE '"open' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "unterminated " STD-JSON-STATUS
           MOVE '{"a" 1}' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "missing colon " STD-JSON-STATUS
           MOVE 'tru' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "bad literal " STD-JSON-STATUS
           MOVE '  42  ' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           DISPLAY "scalar root " STD-JSON-STATUS " "
             STD-JSON-E-VALUE(1)(1:2)
           STOP RUN.

       SHOW.
           MOVE SPACES TO SHOW-OUT
           MOVE 0 TO SHOW-K
           PERFORM VARYING SHOW-J FROM 1 BY 1 UNTIL SHOW-J > SHOW-LEN
               COMPUTE SHOW-B = FUNCTION ORD(SHOW-IN(SHOW-J:1)) - 1
               IF SHOW-B > 127
                   MOVE "<" TO SHOW-OUT(SHOW-K + 1:1)
                   COMPUTE SHOW-H = SHOW-B / 16
                   MOVE HEXD(SHOW-H + 1:1) TO SHOW-OUT(SHOW-K + 2:1)
      *>           (gcobol 16 snapshots crash on FUNCTION in a refmod)
                   COMPUTE SHOW-H = FUNCTION MOD(SHOW-B, 16)
                   MOVE HEXD(SHOW-H + 1:1) TO SHOW-OUT(SHOW-K + 3:1)
                   MOVE ">" TO SHOW-OUT(SHOW-K + 4:1)
                   ADD 4 TO SHOW-K
               ELSE
                   ADD 1 TO SHOW-K
                   MOVE SHOW-IN(SHOW-J:1) TO SHOW-OUT(SHOW-K:1)
               END-IF
           END-PERFORM
           IF SHOW-K = 0
               MOVE 1 TO SHOW-K
           END-IF.
