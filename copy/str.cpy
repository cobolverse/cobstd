      *> cobstd str: string operations.        COPY STR OF COBSTD.
      *>
      *>   MOVE "SPLIT" TO STD-STR-OP
      *>   MOVE "a,b,,c" TO STD-STR-TEXT
      *>   MOVE "," TO STD-STR-ARG
      *>   CALL "STD-STR" USING STD-STR
      *>   -> STD-STR-PART-COUNT = 4, STD-STR-PART-TEXT(1) = "a" ...
      *>
      *> Operations (STD-STR-OP):
      *>   SPLIT    TEXT on ARG          -> PART-COUNT, PART-LEN/TEXT
      *>   JOIN     PARTS with ARG       -> RESULT, RESULT-LEN
      *>   REPLACE  ARG by WITH in TEXT  -> RESULT, RESULT-LEN, POS
      *>            (POS = number of replacements)
      *>   FIND     ARG in TEXT at START -> POS (0 = not found)
      *>   COUNT    ARG in TEXT          -> POS (non-overlapping)
      *>   STARTS   TEXT starts with ARG -> POS 1 or 0
      *>   ENDS     TEXT ends with ARG   -> POS 1 or 0
      *>   PAD-LEFT TEXT right-aligned in RESULT(1:RESULT-LEN),
      *>            filled with ARG(1:1)
      *>
      *> Lengths: TEXT-LEN and ARG-LEN 0 mean "up to the last
      *> non-space" (an all-space ARG counts as one space).
      *> WITH-LEN 0 means the same, and an all-space WITH is empty.
      *> STATUS: "00" ok, "OV" a result or part was cut short,
      *>         "BA" bad argument, "BO" unknown operation.
       01 STD-STR.
          05 STD-STR-OP          PIC X(8).
          05 STD-STR-STATUS      PIC XX.
          05 STD-STR-TEXT-LEN    PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-TEXT        PIC X(4096).
          05 STD-STR-ARG-LEN     PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-ARG         PIC X(256).
          05 STD-STR-WITH-LEN    PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-WITH        PIC X(256).
          05 STD-STR-START       PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-POS         PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-RESULT-LEN  PIC 9(5) COMP-5 VALUE 0.
          05 STD-STR-RESULT      PIC X(4096).
          05 STD-STR-PART-COUNT  PIC 9(4) COMP-5 VALUE 0.
          05 STD-STR-PART        OCCURS 100 TIMES.
             10 STD-STR-PART-LEN    PIC 9(5) COMP-5.
             10 STD-STR-PART-TEXT   PIC X(256).
