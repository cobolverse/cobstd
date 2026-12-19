      *> cobstd STD-DATE: calendar arithmetic. Interface: copy/date.cpy
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-DATE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 W-DATE.
          05 W-Y       PIC 9(4).
          05 W-M       PIC 99.
          05 W-D       PIC 99.
       01 W-DATE-N REDEFINES W-DATE PIC 9(8).
       01 W-INT      PIC S9(9) COMP-5.
       01 W-INT2     PIC S9(9) COMP-5.
       01 W-MONTHS   PIC S9(9) COMP-5.
       01 W-DIM      PIC 99.
       01 W-OK       PIC X.
       01 W-DOW      PIC S9(9) COMP-5.
       01 W-DOY      PIC S9(9) COMP-5.
       01 W-WEEK     PIC S9(9) COMP-5.
       01 W-WYEAR    PIC S9(9) COMP-5.
       01 W-THU      PIC S9(9) COMP-5.
       01 W-DAYS-TAB VALUE "312831303130313130313031".
          05 W-DAYS    PIC 99 OCCURS 12.
       01 W-NAMES-TAB.
          05 FILLER    PIC X(9) VALUE "Monday".
          05 FILLER    PIC X(9) VALUE "Tuesday".
          05 FILLER    PIC X(9) VALUE "Wednesday".
          05 FILLER    PIC X(9) VALUE "Thursday".
          05 FILLER    PIC X(9) VALUE "Friday".
          05 FILLER    PIC X(9) VALUE "Saturday".
          05 FILLER    PIC X(9) VALUE "Sunday".
       01 W-NAMES REDEFINES W-NAMES-TAB.
          05 W-NAME    PIC X(9) OCCURS 7.
       01 W-ISO.
          05 W-ISO-Y   PIC X(4).
          05 W-ISO-S1  PIC X.
          05 W-ISO-M   PIC XX.
          05 W-ISO-S2  PIC X.
          05 W-ISO-D   PIC XX.
       01 W-NOW      PIC X(21).
       LINKAGE SECTION.
       COPY DATE OF COBSTD.
       PROCEDURE DIVISION USING STD-DATE.
       MAIN-PARA.
           MOVE "Y" TO STD-DATE-OK
           EVALUATE STD-DATE-OP
               WHEN "VALID"
                   MOVE STD-DATE-A TO W-DATE-N
                   PERFORM CHECK-DATE
                   MOVE W-OK TO STD-DATE-OK
               WHEN "ADD-DAYS"
                   PERFORM A-TO-INT
                   IF W-OK = "Y"
                       ADD STD-DATE-N TO W-INT
                       PERFORM INT-TO-RESULT
                   END-IF
               WHEN "ADD-MONTHS"
                   PERFORM DO-ADD-MONTHS
               WHEN "DIFF"
                   PERFORM A-TO-INT
                   MOVE W-INT TO W-INT2
                   MOVE STD-DATE-B TO W-DATE-N
                   PERFORM CHECK-DATE
                   IF W-OK = "Y" AND STD-DATE-OK = "Y"
                       COMPUTE STD-DATE-N =
                           FUNCTION INTEGER-OF-DATE(W-DATE-N) - W-INT2
                   ELSE
                       MOVE "N" TO STD-DATE-OK
                       MOVE 0 TO STD-DATE-N
                   END-IF
               WHEN "DOW"
                   PERFORM A-TO-INT
                   IF W-OK = "Y"
                       COMPUTE W-DOW = FUNCTION MOD(W-INT - 1, 7) + 1
                       MOVE W-DOW TO STD-DATE-N
                       MOVE W-NAME(W-DOW) TO STD-DATE-NAME
                   END-IF
               WHEN "DOY"
                   PERFORM A-TO-INT
                   IF W-OK = "Y"
                       PERFORM CALC-DOY
                       MOVE W-DOY TO STD-DATE-N
                   END-IF
               WHEN "ISO-WEEK"
                   PERFORM DO-ISO-WEEK
               WHEN "EOM"
                   MOVE STD-DATE-A TO W-DATE-N
                   PERFORM CHECK-DATE
                   IF W-OK = "Y"
                       PERFORM DAYS-IN-MONTH
                       MOVE W-DIM TO W-D
                       MOVE W-DATE-N TO STD-DATE-RESULT
                   ELSE
                       PERFORM BAD
                   END-IF
               WHEN "LEAP"
                   MOVE STD-DATE-A TO W-DATE-N
                   MOVE 2 TO W-M
                   PERFORM DAYS-IN-MONTH
                   IF W-DIM = 29
                       MOVE "Y" TO STD-DATE-OK
                   ELSE
                       MOVE "N" TO STD-DATE-OK
                   END-IF
               WHEN "TO-ISO"
                   MOVE STD-DATE-A TO W-DATE-N
                   PERFORM CHECK-DATE
                   IF W-OK = "Y"
                       MOVE W-Y TO W-ISO-Y
                       MOVE W-M TO W-ISO-M
                       MOVE W-D TO W-ISO-D
                       MOVE "-" TO W-ISO-S1 W-ISO-S2
                       MOVE W-ISO TO STD-DATE-ISO
                   ELSE
                       MOVE SPACES TO STD-DATE-ISO
                       MOVE "N" TO STD-DATE-OK
                   END-IF
               WHEN "FROM-ISO"
                   MOVE STD-DATE-ISO TO W-ISO
                   IF W-ISO-S1 = "-" AND W-ISO-S2 = "-"
                      AND W-ISO-Y IS NUMERIC AND W-ISO-M IS NUMERIC
                      AND W-ISO-D IS NUMERIC
                       MOVE W-ISO-Y TO W-Y
                       MOVE W-ISO-M TO W-M
                       MOVE W-ISO-D TO W-D
                       PERFORM CHECK-DATE
                   ELSE
                       MOVE "N" TO W-OK
                   END-IF
                   IF W-OK = "Y"
                       MOVE W-DATE-N TO STD-DATE-RESULT
                   ELSE
                       PERFORM BAD
                   END-IF
               WHEN "TODAY"
                   MOVE FUNCTION CURRENT-DATE TO W-NOW
                   MOVE W-NOW(1:8) TO STD-DATE-RESULT
               WHEN OTHER
                   MOVE "N" TO STD-DATE-OK
           END-EVALUATE
           GOBACK.

       BAD.
           MOVE "N" TO STD-DATE-OK
           MOVE 0 TO STD-DATE-RESULT.

       A-TO-INT.
           MOVE STD-DATE-A TO W-DATE-N
           PERFORM CHECK-DATE
           IF W-OK = "Y"
               COMPUTE W-INT = FUNCTION INTEGER-OF-DATE(W-DATE-N)
           ELSE
               PERFORM BAD
               MOVE 0 TO STD-DATE-N
           END-IF.

       INT-TO-RESULT.
           IF W-INT < 1 OR W-INT > 3067671
               PERFORM BAD
           ELSE
               COMPUTE STD-DATE-RESULT = FUNCTION DATE-OF-INTEGER(W-INT)
           END-IF.

       CHECK-DATE.
           MOVE "N" TO W-OK
           IF W-Y >= 1601 AND W-M >= 1 AND W-M <= 12 AND W-D >= 1
               PERFORM DAYS-IN-MONTH
               IF W-D <= W-DIM
                   MOVE "Y" TO W-OK
               END-IF
           END-IF.

       DAYS-IN-MONTH.
           IF W-M < 1 OR W-M > 12
               MOVE 0 TO W-DIM
           ELSE
               MOVE W-DAYS(W-M) TO W-DIM
               IF W-M = 2
                   IF FUNCTION MOD(W-Y, 4) = 0
                      AND (FUNCTION MOD(W-Y, 100) NOT = 0
                           OR FUNCTION MOD(W-Y, 400) = 0)
                       MOVE 29 TO W-DIM
                   END-IF
               END-IF
           END-IF.

       DO-ADD-MONTHS.
           MOVE STD-DATE-A TO W-DATE-N
           PERFORM CHECK-DATE
           IF W-OK NOT = "Y"
               PERFORM BAD
           ELSE
               COMPUTE W-MONTHS = W-Y * 12 + (W-M - 1) + STD-DATE-N
               IF W-MONTHS < 1601 * 12 OR W-MONTHS > 9999 * 12 + 11
                   PERFORM BAD
               ELSE
                   COMPUTE W-Y = W-MONTHS / 12
                   COMPUTE W-M = FUNCTION MOD(W-MONTHS, 12) + 1
                   PERFORM DAYS-IN-MONTH
                   IF W-D > W-DIM
                       MOVE W-DIM TO W-D
                   END-IF
                   MOVE W-DATE-N TO STD-DATE-RESULT
               END-IF
           END-IF.

       CALC-DOY.
           MOVE W-Y TO W-WYEAR
           MOVE 1 TO W-M
           MOVE 1 TO W-D
           COMPUTE W-DOY = W-INT - FUNCTION INTEGER-OF-DATE(W-DATE-N)
                           + 1.

      *> ISO 8601: the week belongs to the year of its Thursday.
       DO-ISO-WEEK.
           PERFORM A-TO-INT
           IF W-OK = "Y"
               COMPUTE W-DOW = FUNCTION MOD(W-INT - 1, 7) + 1
               COMPUTE W-THU = W-INT - W-DOW + 4
               IF W-THU < 1
                   PERFORM BAD
               ELSE
                   COMPUTE W-DATE-N = FUNCTION DATE-OF-INTEGER(W-THU)
                   MOVE W-Y TO W-WYEAR
                   MOVE 1 TO W-M
                   MOVE 1 TO W-D
                   COMPUTE W-WEEK = (W-THU
                       - FUNCTION INTEGER-OF-DATE(W-DATE-N)) / 7 + 1
                   MOVE W-WEEK TO STD-DATE-N
                   MOVE W-WYEAR TO STD-DATE-RESULT
               END-IF
           END-IF.

       END PROGRAM STD-DATE.
