      *> cobstd date: calendar arithmetic.    COPY DATE OF COBSTD.
      *>
      *>   MOVE "ADD-DAYS" TO STD-DATE-OP
      *>   MOVE 20241230 TO STD-DATE-A
      *>   MOVE 5 TO STD-DATE-N
      *>   CALL "STD-DATE" USING STD-DATE   -> STD-DATE-RESULT 20250104
      *>
      *> Dates are YYYYMMDD (1601-01-01 to 9999-12-31).
      *>   VALID      is A a real date?          -> OK Y/N
      *>   ADD-DAYS   A + N days                 -> RESULT
      *>   ADD-MONTHS A + N months, day clamped  -> RESULT
      *>   DIFF       B - A in days              -> N
      *>   DOW        weekday of A, 1=Mon..7=Sun -> N, NAME
      *>   DOY        day of year of A           -> N
      *>   ISO-WEEK   ISO 8601 week of A         -> N, RESULT=week year
      *>   EOM        last day of A's month      -> RESULT
      *>   LEAP       is A's year a leap year?   -> OK Y/N
      *>   TO-ISO     A as YYYY-MM-DD            -> ISO
      *>   FROM-ISO   ISO (YYYY-MM-DD) to date   -> RESULT, OK Y/N
      *>   TODAY      the current date           -> RESULT
      *> OK is "N" and RESULT 0 when an input date is not valid.
       01 STD-DATE.
          05 STD-DATE-OP         PIC X(10).
          05 STD-DATE-OK         PIC X.
          05 STD-DATE-A          PIC 9(8) VALUE 0.
          05 STD-DATE-B          PIC 9(8) VALUE 0.
          05 STD-DATE-N          PIC S9(9) VALUE 0.
          05 STD-DATE-RESULT     PIC 9(8) VALUE 0.
          05 STD-DATE-ISO        PIC X(10).
          05 STD-DATE-NAME       PIC X(9).
