      *> cobstd sort: sort a table of fixed-length records in place.
      *>                                       COPY SORT OF COBSTD.
      *>
      *>   01 EMPLOYEES.
      *>      05 EMP OCCURS 500.
      *>         10 EMP-NAME   PIC X(20).
      *>         10 EMP-DEPT   PIC X(4).
      *>         10 EMP-SALARY PIC 9(7)V99.
      *>
      *>   MOVE 500 TO STD-SORT-COUNT
      *>   MOVE FUNCTION LENGTH(EMP(1)) TO STD-SORT-RECLEN
      *>   MOVE 2 TO STD-SORT-KEYS
      *>   MOVE 21 TO STD-SORT-KEY-POS(1)    *> by department...
      *>   MOVE 4  TO STD-SORT-KEY-LEN(1)
      *>   MOVE "A" TO STD-SORT-KEY-DIR(1)
      *>   MOVE 25 TO STD-SORT-KEY-POS(2)    *> ...then highest pay
      *>   MOVE 9  TO STD-SORT-KEY-LEN(2)
      *>   MOVE "D" TO STD-SORT-KEY-DIR(2)
      *>   CALL "STD-SORT" USING STD-SORT EMPLOYEES
      *>
      *> Keys compare as bytes, which is right for PIC X and for
      *> unsigned DISPLAY numbers (PIC 9). Signed or COMP keys need a
      *> copy of the key in that form. Up to 8 keys, records up to
      *> 4096 bytes. The sort is a heapsort: O(n log n), not stable.
      *> STATUS "00" ok, "BA" bad arguments.
       01 STD-SORT.
          05 STD-SORT-STATUS     PIC XX.
          05 STD-SORT-COUNT      PIC 9(9) COMP-5 VALUE 0.
          05 STD-SORT-RECLEN     PIC 9(9) COMP-5 VALUE 0.
          05 STD-SORT-KEYS       PIC 9(4) COMP-5 VALUE 1.
          05 STD-SORT-KEY        OCCURS 8 TIMES.
             10 STD-SORT-KEY-POS    PIC 9(9) COMP-5.
             10 STD-SORT-KEY-LEN    PIC 9(9) COMP-5.
             10 STD-SORT-KEY-DIR    PIC X.
