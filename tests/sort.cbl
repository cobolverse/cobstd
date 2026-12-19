       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-SORT.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY SORT OF COBSTD.
       01 EMPLOYEES.
          05 EMP OCCURS 8.
             10 EMP-NAME   PIC X(8).
             10 EMP-DEPT   PIC X(4).
             10 EMP-PAY    PIC 9(5).
       01 NUMS.
          05 NUM OCCURS 200 PIC 9(5).
       01 I    PIC 9(4).
       01 SEED PIC 9(9) VALUE 12345.
       01 BAD  PIC 9(4) VALUE 0.
       PROCEDURE DIVISION.
           MOVE "ADA     ENG 09100" TO EMP(1)
           MOVE "BOB     OPS 05200" TO EMP(2)
           MOVE "CY      ENG 07700" TO EMP(3)
           MOVE "DEE     FIN 06100" TO EMP(4)
           MOVE "EVE     OPS 08800" TO EMP(5)
           MOVE "FAY     ENG 09100" TO EMP(6)
           MOVE "GUS     FIN 04000" TO EMP(7)
           MOVE "HAL     ENG 03000" TO EMP(8)
           MOVE 8 TO STD-SORT-COUNT
           MOVE FUNCTION LENGTH(EMP(1)) TO STD-SORT-RECLEN
           MOVE 3 TO STD-SORT-KEYS
           MOVE 9 TO STD-SORT-KEY-POS(1)
           MOVE 4 TO STD-SORT-KEY-LEN(1)
           MOVE "A" TO STD-SORT-KEY-DIR(1)
           MOVE 13 TO STD-SORT-KEY-POS(2)
           MOVE 5 TO STD-SORT-KEY-LEN(2)
           MOVE "D" TO STD-SORT-KEY-DIR(2)
           MOVE 1 TO STD-SORT-KEY-POS(3)
           MOVE 8 TO STD-SORT-KEY-LEN(3)
           MOVE "A" TO STD-SORT-KEY-DIR(3)
           CALL "STD-SORT" USING STD-SORT EMPLOYEES
           DISPLAY "status " STD-SORT-STATUS
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 8
               DISPLAY "  " EMP(I)
           END-PERFORM

           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 200
               COMPUTE SEED = FUNCTION MOD(SEED * 1103 + 12345, 99991)
               MOVE SEED TO NUM(I)
           END-PERFORM
           MOVE 200 TO STD-SORT-COUNT
           MOVE 5 TO STD-SORT-RECLEN
           MOVE 1 TO STD-SORT-KEYS
           MOVE 1 TO STD-SORT-KEY-POS(1)
           MOVE 5 TO STD-SORT-KEY-LEN(1)
           MOVE "A" TO STD-SORT-KEY-DIR(1)
           CALL "STD-SORT" USING STD-SORT NUMS
           PERFORM VARYING I FROM 2 BY 1 UNTIL I > 200
               IF NUM(I - 1) > NUM(I)
                   ADD 1 TO BAD
               END-IF
           END-PERFORM
           DISPLAY "200 numbers out of order: " BAD
           DISPLAY "min " NUM(1) " max " NUM(200)

           MOVE 99 TO STD-SORT-KEY-POS(1)
           CALL "STD-SORT" USING STD-SORT NUMS
           DISPLAY "key past record: " STD-SORT-STATUS
           STOP RUN.
