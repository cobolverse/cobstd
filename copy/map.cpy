      *> cobstd map: a hash map from text keys to text values.
      *>                                       COPY MAP OF COBSTD.
      *>
      *>   MOVE "PUT" TO STD-MAP-OP
      *>   MOVE "ACME" TO STD-MAP-KEY
      *>   MOVE "Acme Corp, Springfield" TO STD-MAP-VALUE
      *>   CALL "STD-MAP" USING STD-MAP
      *>
      *> Operations (STD-MAP-OP):
      *>   PUT    store VALUE under KEY  -> FOUND Y if it replaced one
      *>   GET    look up KEY                -> FOUND Y/N, VALUE
      *>   DEL    remove KEY                 -> FOUND Y/N
      *>   HAS    is KEY present?            -> FOUND Y/N
      *>   CLEAR  remove everything
      *>   FIRST  start iterating            -> FOUND, KEY, VALUE
      *>   NEXT   next entry (any order)     -> FOUND, KEY, VALUE
      *> COUNT is the number of entries. STATUS "00" ok, "FU" full
      *> (PUT of a new key when COUNT = CAPACITY), "BO" unknown op.
      *>
      *> Capacity is 1009 slots. For another size, replace the number:
      *>   COPY MAP OF COBSTD REPLACING ==1009== BY ==20011==.
      *> Use a prime; keep the map under about 70% full for speed.
      *> Several maps in one program: also REPLACING ==STD-MAP== BY
      *> ==CUSTOMERS== and so on (the CALL name stays "STD-MAP").
       01 STD-MAP.
          05 STD-MAP-OP          PIC X(8).
          05 STD-MAP-STATUS      PIC XX.
          05 STD-MAP-FOUND       PIC X.
          05 STD-MAP-KEY         PIC X(64).
          05 STD-MAP-VALUE       PIC X(256).
          05 STD-MAP-COUNT       PIC 9(9) COMP-5 VALUE 0.
          05 STD-MAP-ITER        PIC 9(9) COMP-5 VALUE 0.
          05 STD-MAP-CAPACITY    PIC 9(9) COMP-5 VALUE 1009.
          05 STD-MAP-SLOT        OCCURS 1009 TIMES.
             10 STD-MAP-S-STATE     PIC X VALUE SPACE.
             10 STD-MAP-S-KEY       PIC X(64).
             10 STD-MAP-S-VALUE     PIC X(256).
