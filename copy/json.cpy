      *> cobstd json: parse, query and write JSON.
      *>                                       COPY JSON OF COBSTD.
      *>
      *> A document is a flat list of entries in document order. Each
      *> has a PATH ($, $.name, $.items[0].sku), a DEPTH (0 = root), a
      *> TYPE (O object, A array, S string, N number, T true, F false,
      *> Z null), the member KEY in its parent object, and a VALUE
      *> (the decoded string, or the number's text).
      *>
      *>   MOVE "PARSE" TO STD-JSON-OP
      *>   MOVE '{"id": 7, "tags": ["a", "b"]}' TO STD-JSON-TEXT
      *>   CALL "STD-JSON" USING STD-JSON
      *>   MOVE "GET" TO STD-JSON-OP
      *>   MOVE "$.tags[1]" TO STD-JSON-PATH
      *>   CALL "STD-JSON" USING STD-JSON   -> TYPE "S", VALUE "b"
      *>
      *> Operations (STD-JSON-OP):
      *>   PARSE      TEXT(1:TEXT-LEN) into entries -> COUNT
      *>   GET        entry at PATH  -> TYPE, VALUE, VALUE-LEN, INDEX,
      *>              and for a number, NUMBER (status "OV" if it
      *>              does not fit S9(17)V9(9); extra decimals are
      *>              rounded)
      *>   SIZE       members or elements of the container at PATH
      *>   STRINGIFY  entries back to compact JSON -> TEXT, TEXT-LEN
      *>   RESET      empty the document, for building
      *>   ADD        append TYPE/KEY/VALUE at the current depth;
      *>              an O or A entry opens a container
      *>   CLOSE      close the innermost open container
      *> TEXT-LEN 0 means "up to the last non-space"; VALUE-LEN 0
      *> on ADD means the same. Numbers keep their JSON text in
      *> VALUE; GET also converts them to NUMBER, exponents included.
      *> STATUS "00" ok, "SY" syntax error at ERROR-POS, "OV" a limit
      *> was hit, "NF" no entry at PATH, "BA" bad ADD/CLOSE, "BO"
      *> unknown operation.
      *>
      *> Room for 500 entries; for more, replace the number:
      *>   COPY JSON OF COBSTD REPLACING ==500== BY ==5000==.
       01 STD-JSON.
          05 STD-JSON-OP          PIC X(10).
          05 STD-JSON-STATUS      PIC XX.
          05 STD-JSON-ERROR-POS   PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-TEXT-LEN    PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-TEXT        PIC X(32000).
          05 STD-JSON-PATH        PIC X(256).
          05 STD-JSON-KEY         PIC X(64).
          05 STD-JSON-TYPE        PIC X.
          05 STD-JSON-VALUE-LEN   PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-VALUE       PIC X(1024).
          05 STD-JSON-NUMBER      PIC S9(17)V9(9) VALUE 0.
          05 STD-JSON-INDEX       PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-SIZE        PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-CUR-DEPTH   PIC 9(4) COMP-5 VALUE 0.
          05 STD-JSON-MAX         PIC 9(9) COMP-5 VALUE 500.
          05 STD-JSON-COUNT       PIC 9(9) COMP-5 VALUE 0.
          05 STD-JSON-ENTRY       OCCURS 500 TIMES.
             10 STD-JSON-E-PATH      PIC X(256).
             10 STD-JSON-E-DEPTH     PIC 9(4) COMP-5.
             10 STD-JSON-E-TYPE      PIC X.
             10 STD-JSON-E-KEY       PIC X(64).
             10 STD-JSON-E-LEN       PIC 9(9) COMP-5.
             10 STD-JSON-E-VALUE     PIC X(1024).
