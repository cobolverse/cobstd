      *> cobstd STD-JSON: a JSON parser, query and writer.
      *> Interface: copy/json.cpy. The entry table is declared here
      *> with OCCURS DEPENDING ON the caller's STD-JSON-MAX, so one
      *> STD-JSON serves documents of any declared size.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-JSON.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 W-POS      PIC S9(9) COMP-5.
       01 W-LEN      PIC S9(9) COMP-5.
       01 W-C        PIC X.
       01 W-STATE    PIC X.
       01 W-TYPE     PIC X.
       01 W-SP       PIC S9(4) COMP-5.
       01 W-STACK.
          05 W-FRAME OCCURS 100.
             10 W-F-TYPE  PIC X.
             10 W-F-PLEN  PIC S9(4) COMP-5.
             10 W-F-IDX   PIC S9(9) COMP-5.
       01 W-PATH     PIC X(256).
       01 W-PLEN     PIC S9(4) COMP-5.
       01 W-PTR      PIC S9(9) COMP-5.
       01 W-KEY      PIC X(64).
       01 W-STR      PIC X(1024).
       01 W-SLEN     PIC S9(9) COMP-5.
       01 W-START    PIC S9(9) COMP-5.
       01 W-I        PIC S9(9) COMP-5.
       01 W-J        PIC S9(9) COMP-5.
       01 W-N        PIC S9(9) COMP-5.
       01 W-CP       PIC S9(9) COMP-5.
       01 W-CP2      PIC S9(9) COMP-5.
       01 W-HEX      PIC S9(9) COMP-5.
       01 W-DEPTH    PIC S9(9) COMP-5.
       01 W-OUT      PIC S9(9) COMP-5.
       01 W-IDX-ED   PIC Z(8)9.
       01 W-HEXDIGITS PIC X(16) VALUE "0123456789abcdef".
       01 W-MANT     PIC S9(18) COMP-3.
       01 W-MDIGITS  PIC S9(4) COMP-5.
       01 W-SCALE    PIC S9(9) COMP-5.
       01 W-EXP      PIC S9(9) COMP-5.
       01 W-ESIGN    PIC S9 COMP-5.
       01 W-NEG      PIC X.
       01 W-PHASE    PIC X.
       LINKAGE SECTION.
       01 STD-JSON.
          05 STD-JSON-OP          PIC X(10).
          05 STD-JSON-STATUS      PIC XX.
          05 STD-JSON-ERROR-POS   PIC 9(9) COMP-5.
          05 STD-JSON-TEXT-LEN    PIC 9(9) COMP-5.
          05 STD-JSON-TEXT        PIC X(32000).
          05 STD-JSON-PATH        PIC X(256).
          05 STD-JSON-KEY         PIC X(64).
          05 STD-JSON-TYPE        PIC X.
          05 STD-JSON-VALUE-LEN   PIC 9(9) COMP-5.
          05 STD-JSON-VALUE       PIC X(1024).
          05 STD-JSON-NUMBER      PIC S9(17)V9(9).
          05 STD-JSON-INDEX       PIC 9(9) COMP-5.
          05 STD-JSON-SIZE        PIC 9(9) COMP-5.
          05 STD-JSON-CUR-DEPTH   PIC 9(4) COMP-5.
          05 STD-JSON-MAX         PIC 9(9) COMP-5.
          05 STD-JSON-COUNT       PIC 9(9) COMP-5.
          05 STD-JSON-ENTRY       OCCURS 1 TO 99999 TIMES
                                  DEPENDING ON STD-JSON-MAX.
             10 STD-JSON-E-PATH      PIC X(256).
             10 STD-JSON-E-DEPTH     PIC 9(4) COMP-5.
             10 STD-JSON-E-TYPE      PIC X.
             10 STD-JSON-E-KEY       PIC X(64).
             10 STD-JSON-E-LEN       PIC 9(9) COMP-5.
             10 STD-JSON-E-VALUE     PIC X(1024).
       PROCEDURE DIVISION USING STD-JSON.
       MAIN-PARA.
           MOVE "00" TO STD-JSON-STATUS
           MOVE SPACE TO W-STATE
           EVALUATE STD-JSON-OP
               WHEN "PARSE"      PERFORM DO-PARSE
               WHEN "GET"        PERFORM DO-GET
               WHEN "SIZE"       PERFORM DO-SIZE
               WHEN "STRINGIFY"  PERFORM DO-STRINGIFY
               WHEN "RESET"
                   MOVE 0 TO STD-JSON-COUNT STD-JSON-CUR-DEPTH
               WHEN "ADD"        PERFORM DO-ADD
               WHEN "CLOSE"
                   IF STD-JSON-CUR-DEPTH = 0
                       MOVE "BA" TO STD-JSON-STATUS
                   ELSE
                       SUBTRACT 1 FROM STD-JSON-CUR-DEPTH
                   END-IF
               WHEN OTHER
                   MOVE "BO" TO STD-JSON-STATUS
           END-EVALUATE
           GOBACK.

      *> --------------------------------------------------------- parse
       DO-PARSE.
           MOVE 0 TO STD-JSON-COUNT STD-JSON-ERROR-POS
           MOVE 0 TO STD-JSON-CUR-DEPTH
           MOVE STD-JSON-TEXT-LEN TO W-LEN
           IF W-LEN = 0 OR W-LEN > 32000
               MOVE 32000 TO W-LEN
               PERFORM UNTIL W-LEN = 0
                   IF STD-JSON-TEXT(W-LEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-LEN
               END-PERFORM
           END-IF
           MOVE 1 TO W-POS
           MOVE 0 TO W-SP
           MOVE "$" TO W-PATH
           MOVE 1 TO W-PLEN
           MOVE SPACES TO W-KEY
           MOVE "V" TO W-STATE
           PERFORM UNTIL W-STATE = "D" OR W-STATE = "E"
               EVALUATE W-STATE
                   WHEN "V" PERFORM P-VALUE
                   WHEN "A" PERFORM P-AFTER
                   WHEN "K" PERFORM P-KEY
               END-EVALUATE
           END-PERFORM
           IF W-STATE = "D"
               PERFORM SKIP-WS
               IF W-POS <= W-LEN
                   PERFORM SYNTAX-ERROR
               END-IF
           END-IF.

      *> W-C = the character at W-POS, or LOW-VALUE past the end.
       PEEK.
           IF W-POS > W-LEN
               MOVE LOW-VALUE TO W-C
           ELSE
               MOVE STD-JSON-TEXT(W-POS:1) TO W-C
           END-IF.

       SKIP-WS.
           PERFORM PEEK
           PERFORM UNTIL W-C NOT = SPACE AND W-C NOT = X"09"
                     AND W-C NOT = X"0A" AND W-C NOT = X"0D"
               ADD 1 TO W-POS
               PERFORM PEEK
           END-PERFORM.

       SYNTAX-ERROR.
           MOVE "SY" TO STD-JSON-STATUS
           MOVE W-POS TO STD-JSON-ERROR-POS
           MOVE "E" TO W-STATE.

       LIMIT-HIT.
           MOVE "OV" TO STD-JSON-STATUS
           MOVE W-POS TO STD-JSON-ERROR-POS
           MOVE "E" TO W-STATE.

       P-VALUE.
           PERFORM SKIP-WS
           EVALUATE TRUE
               WHEN W-C = "{" OR W-C = "["
                   IF W-C = "{"
                       MOVE "O" TO W-TYPE
                   ELSE
                       MOVE "A" TO W-TYPE
                   END-IF
                   MOVE 0 TO W-SLEN
                   PERFORM ADD-PARSED
                   IF W-STATE NOT = "E"
                       PERFORM PUSH
                   END-IF
                   IF W-STATE NOT = "E"
                       ADD 1 TO W-POS
                       PERFORM SKIP-WS
                       IF (W-TYPE = "O" AND W-C = "}")
                       OR (W-TYPE = "A" AND W-C = "]")
                           ADD 1 TO W-POS
                           PERFORM POP
                           MOVE "A" TO W-STATE
                       ELSE
                           IF W-TYPE = "O"
                               MOVE "K" TO W-STATE
                           ELSE
                               PERFORM CHILD-INDEX-PATH
                           END-IF
                       END-IF
                   END-IF
               WHEN W-C = '"'
                   PERFORM READ-STRING
                   IF W-STATE NOT = "E"
                       MOVE "S" TO W-TYPE
                       PERFORM ADD-PARSED
                   END-IF
               WHEN W-C = "-" OR (W-C >= "0" AND W-C <= "9")
                   PERFORM READ-NUMBER
                   IF W-STATE NOT = "E"
                       MOVE "N" TO W-TYPE
                       PERFORM ADD-PARSED
                   END-IF
               WHEN W-C = "t"
                   MOVE "true" TO W-STR
                   MOVE 4 TO W-SLEN
                   MOVE "T" TO W-TYPE
                   PERFORM READ-LITERAL
               WHEN W-C = "f"
                   MOVE "false" TO W-STR
                   MOVE 5 TO W-SLEN
                   MOVE "F" TO W-TYPE
                   PERFORM READ-LITERAL
               WHEN W-C = "n"
                   MOVE "null" TO W-STR
                   MOVE 4 TO W-SLEN
                   MOVE "Z" TO W-TYPE
                   PERFORM READ-LITERAL
               WHEN OTHER
                   PERFORM SYNTAX-ERROR
           END-EVALUATE
           IF W-STATE = "V" AND W-TYPE NOT = "O" AND W-TYPE NOT = "A"
               MOVE "A" TO W-STATE
           END-IF.

       READ-LITERAL.
           IF W-POS + W-SLEN - 1 <= W-LEN
               IF STD-JSON-TEXT(W-POS:W-SLEN) = W-STR(1:W-SLEN)
                   ADD W-SLEN TO W-POS
                   PERFORM ADD-PARSED
               ELSE
                   PERFORM SYNTAX-ERROR
               END-IF
           ELSE
               PERFORM SYNTAX-ERROR
           END-IF.

      *> After a value: a comma, or the end of the open container.
       P-AFTER.
           IF W-SP = 0
               MOVE "D" TO W-STATE
           ELSE
               PERFORM SKIP-WS
               EVALUATE TRUE
                   WHEN W-C = ","
                       ADD 1 TO W-POS
                       IF W-F-TYPE(W-SP) = "O"
                           MOVE "K" TO W-STATE
                       ELSE
                           ADD 1 TO W-F-IDX(W-SP)
                           PERFORM CHILD-INDEX-PATH
                       END-IF
                   WHEN (W-C = "}" AND W-F-TYPE(W-SP) = "O")
                     OR (W-C = "]" AND W-F-TYPE(W-SP) = "A")
                       ADD 1 TO W-POS
                       PERFORM POP
                   WHEN OTHER
                       PERFORM SYNTAX-ERROR
               END-EVALUATE
           END-IF.

      *> A member name and its colon; the value follows.
       P-KEY.
           PERFORM SKIP-WS
           IF W-C NOT = '"'
               PERFORM SYNTAX-ERROR
           ELSE
               PERFORM READ-STRING
           END-IF
           IF W-STATE NOT = "E"
               IF W-SLEN > 64
                   PERFORM LIMIT-HIT
               ELSE
                   MOVE SPACES TO W-KEY
                   IF W-SLEN > 0
                       MOVE W-STR(1:W-SLEN) TO W-KEY
                   END-IF
                   PERFORM SKIP-WS
                   IF W-C NOT = ":"
                       PERFORM SYNTAX-ERROR
                   ELSE
                       ADD 1 TO W-POS
                       MOVE W-F-PLEN(W-SP) TO W-PLEN
                       COMPUTE W-PTR = W-PLEN + 1
                       IF W-SLEN > 0
                           STRING "." DELIMITED BY SIZE
                                  W-STR(1:W-SLEN) DELIMITED BY SIZE
                               INTO W-PATH WITH POINTER W-PTR
                               ON OVERFLOW PERFORM LIMIT-HIT
                           END-STRING
                       ELSE
                           STRING "." DELIMITED BY SIZE
                               INTO W-PATH WITH POINTER W-PTR
                               ON OVERFLOW PERFORM LIMIT-HIT
                           END-STRING
                       END-IF
                       COMPUTE W-PLEN = W-PTR - 1
                       IF W-STATE NOT = "E"
                           MOVE "V" TO W-STATE
                       END-IF
                   END-IF
               END-IF
           END-IF.

      *> Path of the next element of the innermost (array) container.
       CHILD-INDEX-PATH.
           MOVE W-F-PLEN(W-SP) TO W-PLEN
           MOVE W-F-IDX(W-SP) TO W-IDX-ED
           COMPUTE W-PTR = W-PLEN + 1
           STRING "[" DELIMITED BY SIZE
                  FUNCTION TRIM(W-IDX-ED) DELIMITED BY SIZE
                  "]" DELIMITED BY SIZE
               INTO W-PATH WITH POINTER W-PTR
               ON OVERFLOW PERFORM LIMIT-HIT
           END-STRING
           COMPUTE W-PLEN = W-PTR - 1
           MOVE SPACES TO W-KEY
           IF W-STATE NOT = "E"
               MOVE "V" TO W-STATE
           END-IF.

       PUSH.
           IF W-SP >= 100
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-SP
               MOVE W-TYPE TO W-F-TYPE(W-SP)
               MOVE W-PLEN TO W-F-PLEN(W-SP)
               MOVE 0 TO W-F-IDX(W-SP)
           END-IF.

       POP.
           MOVE W-F-PLEN(W-SP) TO W-PLEN
           SUBTRACT 1 FROM W-SP.

       ADD-PARSED.
           IF STD-JSON-COUNT >= STD-JSON-MAX
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO STD-JSON-COUNT
               MOVE W-PATH(1:W-PLEN) TO STD-JSON-E-PATH(STD-JSON-COUNT)
               MOVE W-SP TO STD-JSON-E-DEPTH(STD-JSON-COUNT)
               MOVE W-TYPE TO STD-JSON-E-TYPE(STD-JSON-COUNT)
               MOVE W-KEY TO STD-JSON-E-KEY(STD-JSON-COUNT)
               MOVE W-SLEN TO STD-JSON-E-LEN(STD-JSON-COUNT)
               MOVE SPACES TO STD-JSON-E-VALUE(STD-JSON-COUNT)
               IF W-SLEN > 0
                   MOVE W-STR(1:W-SLEN)
                     TO STD-JSON-E-VALUE(STD-JSON-COUNT)
               END-IF
           END-IF.

      *> A string literal at W-POS, decoded into W-STR(1:W-SLEN).
       READ-STRING.
           MOVE 0 TO W-SLEN
           ADD 1 TO W-POS
           PERFORM UNTIL W-STATE = "E"
               PERFORM PEEK
               EVALUATE TRUE
                   WHEN W-POS > W-LEN
                       PERFORM SYNTAX-ERROR
                   WHEN W-C = '"'
                       ADD 1 TO W-POS
                       EXIT PERFORM
                   WHEN W-C = "\"
                       PERFORM READ-ESCAPE
                   WHEN FUNCTION ORD(W-C) < 33
      *>               raw control characters are not allowed
                       PERFORM SYNTAX-ERROR
                   WHEN OTHER
                       PERFORM PUT-CHAR
                       ADD 1 TO W-POS
               END-EVALUATE
           END-PERFORM.

       PUT-CHAR.
           IF W-SLEN >= 1024
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-SLEN
               MOVE W-C TO W-STR(W-SLEN:1)
           END-IF.

       READ-ESCAPE.
           ADD 1 TO W-POS
           PERFORM PEEK
           ADD 1 TO W-POS
           EVALUATE W-C
               WHEN '"'
               WHEN "\"
               WHEN "/"
                   PERFORM PUT-CHAR
               WHEN "b"
                   MOVE X"08" TO W-C
                   PERFORM PUT-CHAR
               WHEN "f"
                   MOVE X"0C" TO W-C
                   PERFORM PUT-CHAR
               WHEN "n"
                   MOVE X"0A" TO W-C
                   PERFORM PUT-CHAR
               WHEN "r"
                   MOVE X"0D" TO W-C
                   PERFORM PUT-CHAR
               WHEN "t"
                   MOVE X"09" TO W-C
                   PERFORM PUT-CHAR
               WHEN "u"
                   PERFORM READ-HEX4
                   IF W-STATE NOT = "E"
                       PERFORM READ-SURROGATE
                   END-IF
                   IF W-STATE NOT = "E"
                       PERFORM PUT-UTF8
                   END-IF
               WHEN OTHER
                   SUBTRACT 1 FROM W-POS
                   PERFORM SYNTAX-ERROR
           END-EVALUATE.

      *> \uD83D\uDE00 pairs make one code point above U+FFFF.
       READ-SURROGATE.
           IF W-CP >= 56320 AND W-CP <= 57343
               PERFORM SYNTAX-ERROR
           END-IF
           IF W-CP >= 55296 AND W-CP <= 56319 AND W-STATE NOT = "E"
               MOVE W-CP TO W-CP2
               IF W-POS + 1 <= W-LEN
                   IF STD-JSON-TEXT(W-POS:2) = "\u"
                       ADD 2 TO W-POS
                       PERFORM READ-HEX4
                       IF W-STATE NOT = "E"
                           IF W-CP >= 56320 AND W-CP <= 57343
                               COMPUTE W-CP = 65536
                                   + (W-CP2 - 55296) * 1024
                                   + (W-CP - 56320)
                           ELSE
                               PERFORM SYNTAX-ERROR
                           END-IF
                       END-IF
                   ELSE
                       PERFORM SYNTAX-ERROR
                   END-IF
               ELSE
                   PERFORM SYNTAX-ERROR
               END-IF
           END-IF.

       READ-HEX4.
           MOVE 0 TO W-CP
           IF W-POS + 3 > W-LEN
               PERFORM SYNTAX-ERROR
           ELSE
               PERFORM VARYING W-I FROM 0 BY 1
                       UNTIL W-I > 3 OR W-STATE = "E"
                   MOVE STD-JSON-TEXT(W-POS + W-I:1) TO W-C
                   EVALUATE TRUE
                       WHEN W-C >= "0" AND W-C <= "9"
                           COMPUTE W-HEX = FUNCTION ORD(W-C)
                                         - FUNCTION ORD("0")
                       WHEN W-C >= "a" AND W-C <= "f"
                           COMPUTE W-HEX = FUNCTION ORD(W-C)
                                         - FUNCTION ORD("a") + 10
                       WHEN W-C >= "A" AND W-C <= "F"
                           COMPUTE W-HEX = FUNCTION ORD(W-C)
                                         - FUNCTION ORD("A") + 10
                       WHEN OTHER
                           MOVE 0 TO W-HEX
                           ADD W-I TO W-POS
                           PERFORM SYNTAX-ERROR
                   END-EVALUATE
                   COMPUTE W-CP = W-CP * 16 + W-HEX
               END-PERFORM
               IF W-STATE NOT = "E"
                   ADD 4 TO W-POS
               END-IF
           END-IF.

      *> Append code point W-CP to W-STR as UTF-8.
       PUT-UTF8.
           EVALUATE TRUE
               WHEN W-CP < 128
                   MOVE FUNCTION CHAR(W-CP + 1) TO W-C
                   PERFORM PUT-CHAR
               WHEN W-CP < 2048
                   COMPUTE W-N = W-CP / 64
                   COMPUTE W-N = 192 + W-N
                   PERFORM PUT-BYTE
                   COMPUTE W-N = 128 + FUNCTION MOD(W-CP, 64)
                   PERFORM PUT-BYTE
               WHEN W-CP < 65536
                   COMPUTE W-N = W-CP / 4096
                   COMPUTE W-N = 224 + W-N
                   PERFORM PUT-BYTE
                   COMPUTE W-J = W-CP / 64
                   COMPUTE W-N = 128 + FUNCTION MOD(W-J, 64)
                   PERFORM PUT-BYTE
                   COMPUTE W-N = 128 + FUNCTION MOD(W-CP, 64)
                   PERFORM PUT-BYTE
               WHEN OTHER
                   COMPUTE W-N = W-CP / 262144
                   COMPUTE W-N = 240 + W-N
                   PERFORM PUT-BYTE
                   COMPUTE W-J = W-CP / 4096
                   COMPUTE W-N = 128 + FUNCTION MOD(W-J, 64)
                   PERFORM PUT-BYTE
                   COMPUTE W-J = W-CP / 64
                   COMPUTE W-N = 128 + FUNCTION MOD(W-J, 64)
                   PERFORM PUT-BYTE
                   COMPUTE W-N = 128 + FUNCTION MOD(W-CP, 64)
                   PERFORM PUT-BYTE
           END-EVALUATE.

       PUT-BYTE.
           MOVE FUNCTION CHAR(W-N + 1) TO W-C
           PERFORM PUT-CHAR.

      *> JSON number: -?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)?
       READ-NUMBER.
           MOVE W-POS TO W-START
           PERFORM PEEK
           IF W-C = "-"
               ADD 1 TO W-POS
               PERFORM PEEK
           END-IF
           EVALUATE TRUE
               WHEN W-C = "0"
                   ADD 1 TO W-POS
               WHEN W-C >= "1" AND W-C <= "9"
                   PERFORM DIGITS
               WHEN OTHER
                   PERFORM SYNTAX-ERROR
           END-EVALUATE
           PERFORM PEEK
           IF W-STATE NOT = "E" AND W-C = "."
               ADD 1 TO W-POS
               PERFORM PEEK
               IF W-C >= "0" AND W-C <= "9"
                   PERFORM DIGITS
               ELSE
                   PERFORM SYNTAX-ERROR
               END-IF
           END-IF
           PERFORM PEEK
           IF W-STATE NOT = "E" AND (W-C = "e" OR W-C = "E")
               ADD 1 TO W-POS
               PERFORM PEEK
               IF W-C = "+" OR W-C = "-"
                   ADD 1 TO W-POS
                   PERFORM PEEK
               END-IF
               IF W-C >= "0" AND W-C <= "9"
                   PERFORM DIGITS
               ELSE
                   PERFORM SYNTAX-ERROR
               END-IF
           END-IF
           IF W-STATE NOT = "E"
               COMPUTE W-SLEN = W-POS - W-START
               IF W-SLEN > 1024
                   PERFORM LIMIT-HIT
               ELSE
                   MOVE STD-JSON-TEXT(W-START:W-SLEN) TO W-STR
               END-IF
           END-IF.

       DIGITS.
           PERFORM PEEK
           PERFORM UNTIL W-C < "0" OR W-C > "9"
               ADD 1 TO W-POS
               PERFORM PEEK
           END-PERFORM.

      *> ------------------------------------------------------- queries
       DO-GET.
           MOVE 0 TO STD-JSON-INDEX
           PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > STD-JSON-COUNT
               IF STD-JSON-E-PATH(W-I) = STD-JSON-PATH
                   MOVE W-I TO STD-JSON-INDEX
                   EXIT PERFORM
               END-IF
           END-PERFORM
           IF STD-JSON-INDEX = 0
               MOVE "NF" TO STD-JSON-STATUS
               MOVE SPACE TO STD-JSON-TYPE
               MOVE SPACES TO STD-JSON-VALUE STD-JSON-KEY
               MOVE 0 TO STD-JSON-VALUE-LEN
           ELSE
               MOVE STD-JSON-E-TYPE(W-I) TO STD-JSON-TYPE
               MOVE STD-JSON-E-VALUE(W-I) TO STD-JSON-VALUE
               MOVE STD-JSON-E-LEN(W-I) TO STD-JSON-VALUE-LEN
               MOVE STD-JSON-E-KEY(W-I) TO STD-JSON-KEY
               MOVE 0 TO STD-JSON-NUMBER
               IF STD-JSON-TYPE = "N"
                   PERFORM TO-NUMBER
               END-IF
           END-IF.

      *> STD-JSON-VALUE (a valid JSON number) into STD-JSON-NUMBER,
      *> without NUMVAL-F, which compilers treat differently.
       TO-NUMBER.
           MOVE 0 TO W-MANT W-MDIGITS W-SCALE W-EXP
           MOVE 1 TO W-ESIGN
           MOVE "N" TO W-NEG
           MOVE "I" TO W-PHASE
           PERFORM VARYING W-J FROM 1 BY 1
                   UNTIL W-J > STD-JSON-VALUE-LEN
               MOVE STD-JSON-VALUE(W-J:1) TO W-C
               EVALUATE TRUE
                   WHEN W-C = "-" AND W-PHASE = "I"
                       MOVE "Y" TO W-NEG
                   WHEN W-C = "-"
                       MOVE -1 TO W-ESIGN
                   WHEN W-C = "+"
                       CONTINUE
                   WHEN W-C = "."
                       MOVE "F" TO W-PHASE
                   WHEN W-C = "e" OR W-C = "E"
                       MOVE "E" TO W-PHASE
                   WHEN W-PHASE = "E"
                       COMPUTE W-EXP = W-EXP * 10
                           + FUNCTION ORD(W-C) - FUNCTION ORD("0")
                   WHEN W-MDIGITS >= 18
      *>               digits beyond 18 only move the decimal point
                       IF W-PHASE = "I"
                           ADD 1 TO W-SCALE
                       END-IF
                   WHEN OTHER
                       COMPUTE W-MANT = W-MANT * 10
                           + FUNCTION ORD(W-C) - FUNCTION ORD("0")
                       IF W-MANT > 0
                           ADD 1 TO W-MDIGITS
                       END-IF
                       IF W-PHASE = "F"
                           SUBTRACT 1 FROM W-SCALE
                       END-IF
               END-EVALUATE
           END-PERFORM
           COMPUTE W-SCALE = W-SCALE + W-ESIGN * W-EXP
           IF W-NEG = "Y"
               COMPUTE W-MANT = 0 - W-MANT
           END-IF
           EVALUATE TRUE
               WHEN W-MANT = 0
                   MOVE 0 TO STD-JSON-NUMBER
               WHEN W-SCALE > 17
                   MOVE "OV" TO STD-JSON-STATUS
               WHEN W-SCALE < -40
                   MOVE 0 TO STD-JSON-NUMBER
               WHEN W-SCALE >= 0
                   COMPUTE STD-JSON-NUMBER = W-MANT * (10 ** W-SCALE)
                       ON SIZE ERROR MOVE "OV" TO STD-JSON-STATUS
                   END-COMPUTE
               WHEN OTHER
                   COMPUTE W-SCALE = 0 - W-SCALE
                   COMPUTE STD-JSON-NUMBER ROUNDED =
                       W-MANT / (10 ** W-SCALE)
                       ON SIZE ERROR MOVE "OV" TO STD-JSON-STATUS
                   END-COMPUTE
           END-EVALUATE.

       DO-SIZE.
           PERFORM DO-GET
           MOVE 0 TO STD-JSON-SIZE
           IF STD-JSON-INDEX > 0
               MOVE STD-JSON-E-DEPTH(STD-JSON-INDEX) TO W-DEPTH
               COMPUTE W-I = STD-JSON-INDEX + 1
               PERFORM UNTIL W-I > STD-JSON-COUNT
                   IF STD-JSON-E-DEPTH(W-I) <= W-DEPTH
                       EXIT PERFORM
                   END-IF
                   IF STD-JSON-E-DEPTH(W-I) = W-DEPTH + 1
                       ADD 1 TO STD-JSON-SIZE
                   END-IF
                   ADD 1 TO W-I
               END-PERFORM
           END-IF.

      *> ------------------------------------------------------ building
       DO-ADD.
           MOVE STD-JSON-TYPE TO W-TYPE
           MOVE STD-JSON-CUR-DEPTH TO W-DEPTH
           IF STD-JSON-COUNT >= STD-JSON-MAX
               MOVE "OV" TO STD-JSON-STATUS
           END-IF
           IF W-TYPE NOT = "O" AND W-TYPE NOT = "A" AND W-TYPE NOT = "S"
              AND W-TYPE NOT = "N" AND W-TYPE NOT = "T"
              AND W-TYPE NOT = "F" AND W-TYPE NOT = "Z"
               MOVE "BA" TO STD-JSON-STATUS
           END-IF
           IF W-DEPTH = 0 AND STD-JSON-COUNT > 0
      *>       a document has one root value
               MOVE "BA" TO STD-JSON-STATUS
           END-IF
           IF STD-JSON-STATUS = "00"
               PERFORM ADD-VALUE-TEXT
           END-IF
           IF STD-JSON-STATUS = "00"
               PERFORM ADD-PATH
           END-IF
           IF STD-JSON-STATUS = "00"
               ADD 1 TO STD-JSON-COUNT
               MOVE W-PATH(1:W-PLEN) TO STD-JSON-E-PATH(STD-JSON-COUNT)
               MOVE W-DEPTH TO STD-JSON-E-DEPTH(STD-JSON-COUNT)
               MOVE W-TYPE TO STD-JSON-E-TYPE(STD-JSON-COUNT)
               MOVE W-KEY TO STD-JSON-E-KEY(STD-JSON-COUNT)
               MOVE W-SLEN TO STD-JSON-E-LEN(STD-JSON-COUNT)
               MOVE SPACES TO STD-JSON-E-VALUE(STD-JSON-COUNT)
               IF W-SLEN > 0
                   MOVE W-STR(1:W-SLEN)
                     TO STD-JSON-E-VALUE(STD-JSON-COUNT)
               END-IF
               IF W-TYPE = "O" OR W-TYPE = "A"
                   ADD 1 TO STD-JSON-CUR-DEPTH
               END-IF
           END-IF.

       ADD-VALUE-TEXT.
           MOVE 0 TO W-SLEN
           EVALUATE W-TYPE
               WHEN "S"
               WHEN "N"
                   MOVE STD-JSON-VALUE-LEN TO W-SLEN
                   IF W-SLEN = 0 OR W-SLEN > 1024
                       MOVE 1024 TO W-SLEN
                       PERFORM UNTIL W-SLEN = 0
                           IF STD-JSON-VALUE(W-SLEN:1) NOT = SPACE
                               EXIT PERFORM
                           END-IF
                           SUBTRACT 1 FROM W-SLEN
                       END-PERFORM
                   END-IF
                   IF W-SLEN > 0
                       MOVE STD-JSON-VALUE(1:W-SLEN) TO W-STR
                   END-IF
                   IF W-TYPE = "N" AND W-SLEN = 0
                       MOVE "BA" TO STD-JSON-STATUS
                   END-IF
               WHEN "T"
                   MOVE "true" TO W-STR
                   MOVE 4 TO W-SLEN
               WHEN "F"
                   MOVE "false" TO W-STR
                   MOVE 5 TO W-SLEN
               WHEN "Z"
                   MOVE "null" TO W-STR
                   MOVE 4 TO W-SLEN
           END-EVALUATE.

      *> The path of the new entry, from its open parent container.
       ADD-PATH.
           MOVE SPACES TO W-KEY
           IF W-DEPTH = 0
               MOVE "$" TO W-PATH
               MOVE 1 TO W-PLEN
           ELSE
               MOVE STD-JSON-COUNT TO W-J
               PERFORM UNTIL W-J < 1
                   IF STD-JSON-E-DEPTH(W-J) = W-DEPTH - 1
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-J
               END-PERFORM
               IF W-J < 1
                   MOVE "BA" TO STD-JSON-STATUS
               ELSE
                   MOVE STD-JSON-E-PATH(W-J) TO W-PATH
                   MOVE 256 TO W-PLEN
                   PERFORM UNTIL W-PLEN = 1
                       IF W-PATH(W-PLEN:1) NOT = SPACE
                           EXIT PERFORM
                       END-IF
                       SUBTRACT 1 FROM W-PLEN
                   END-PERFORM
                   COMPUTE W-PTR = W-PLEN + 1
                   IF STD-JSON-E-TYPE(W-J) = "O"
                       MOVE STD-JSON-KEY TO W-KEY
                       MOVE 64 TO W-N
                       PERFORM UNTIL W-N = 0
                           IF W-KEY(W-N:1) NOT = SPACE
                               EXIT PERFORM
                           END-IF
                           SUBTRACT 1 FROM W-N
                       END-PERFORM
                       STRING "." DELIMITED BY SIZE
                           INTO W-PATH WITH POINTER W-PTR
                           ON OVERFLOW MOVE "OV" TO STD-JSON-STATUS
                       END-STRING
                       IF W-N > 0
                           STRING W-KEY(1:W-N) DELIMITED BY SIZE
                               INTO W-PATH WITH POINTER W-PTR
                               ON OVERFLOW MOVE "OV" TO STD-JSON-STATUS
                           END-STRING
                       END-IF
                   ELSE
                       MOVE 0 TO W-N
                       COMPUTE W-I = W-J + 1
                       PERFORM UNTIL W-I > STD-JSON-COUNT
                           IF STD-JSON-E-DEPTH(W-I) = W-DEPTH
                               ADD 1 TO W-N
                           END-IF
                           ADD 1 TO W-I
                       END-PERFORM
                       MOVE W-N TO W-IDX-ED
                       STRING "[" DELIMITED BY SIZE
                              FUNCTION TRIM(W-IDX-ED) DELIMITED BY SIZE
                              "]" DELIMITED BY SIZE
                           INTO W-PATH WITH POINTER W-PTR
                           ON OVERFLOW MOVE "OV" TO STD-JSON-STATUS
                       END-STRING
                   END-IF
                   COMPUTE W-PLEN = W-PTR - 1
               END-IF
           END-IF.

      *> ------------------------------------------------------- writing
       DO-STRINGIFY.
           MOVE SPACES TO STD-JSON-TEXT
           MOVE 0 TO W-OUT W-SP
           MOVE "W" TO W-STATE
           PERFORM VARYING W-I FROM 1 BY 1
                   UNTIL W-I > STD-JSON-COUNT OR W-STATE = "E"
               MOVE STD-JSON-E-DEPTH(W-I) TO W-DEPTH
               PERFORM UNTIL W-SP <= W-DEPTH
                   PERFORM EMIT-CLOSE
               END-PERFORM
               IF W-SP < W-DEPTH OR (W-DEPTH = 0 AND W-I > 1)
                   MOVE "BA" TO STD-JSON-STATUS
                   MOVE "E" TO W-STATE
               ELSE
                   PERFORM EMIT-ENTRY
               END-IF
           END-PERFORM
           PERFORM UNTIL W-SP = 0 OR W-STATE = "E"
               PERFORM EMIT-CLOSE
           END-PERFORM
           MOVE W-OUT TO STD-JSON-TEXT-LEN.

       EMIT-ENTRY.
           IF W-SP > 0
               IF W-F-IDX(W-SP) > 0
                   MOVE "," TO W-C
                   PERFORM EMIT-CHAR
               END-IF
               ADD 1 TO W-F-IDX(W-SP)
               IF W-F-TYPE(W-SP) = "O"
                   MOVE STD-JSON-E-KEY(W-I) TO W-STR
                   MOVE 64 TO W-SLEN
                   PERFORM UNTIL W-SLEN = 0
                       IF W-STR(W-SLEN:1) NOT = SPACE
                           EXIT PERFORM
                       END-IF
                       SUBTRACT 1 FROM W-SLEN
                   END-PERFORM
                   PERFORM EMIT-QUOTED
                   MOVE ":" TO W-C
                   PERFORM EMIT-CHAR
               END-IF
           END-IF
           MOVE STD-JSON-E-LEN(W-I) TO W-SLEN
           IF W-SLEN > 0
               MOVE STD-JSON-E-VALUE(W-I)(1:W-SLEN) TO W-STR
           END-IF
           EVALUATE STD-JSON-E-TYPE(W-I)
               WHEN "O"
                   MOVE "{" TO W-C
                   PERFORM EMIT-CHAR
                   MOVE "O" TO W-TYPE
                   PERFORM PUSH
               WHEN "A"
                   MOVE "[" TO W-C
                   PERFORM EMIT-CHAR
                   MOVE "A" TO W-TYPE
                   PERFORM PUSH
               WHEN "S"
                   PERFORM EMIT-QUOTED
               WHEN "T"
                   MOVE "true" TO W-STR
                   MOVE 4 TO W-SLEN
                   PERFORM EMIT-RAW
               WHEN "F"
                   MOVE "false" TO W-STR
                   MOVE 5 TO W-SLEN
                   PERFORM EMIT-RAW
               WHEN "Z"
                   MOVE "null" TO W-STR
                   MOVE 4 TO W-SLEN
                   PERFORM EMIT-RAW
               WHEN "N"
                   PERFORM EMIT-RAW
               WHEN OTHER
                   MOVE "BA" TO STD-JSON-STATUS
                   MOVE "E" TO W-STATE
           END-EVALUATE.

       EMIT-CLOSE.
           IF W-F-TYPE(W-SP) = "O"
               MOVE "}" TO W-C
           ELSE
               MOVE "]" TO W-C
           END-IF
           PERFORM EMIT-CHAR
           SUBTRACT 1 FROM W-SP.

       EMIT-CHAR.
           IF W-OUT >= 32000
               IF W-STATE NOT = "E"
                   MOVE "OV" TO STD-JSON-STATUS
                   MOVE "E" TO W-STATE
               END-IF
           ELSE
               ADD 1 TO W-OUT
               MOVE W-C TO STD-JSON-TEXT(W-OUT:1)
           END-IF.

       EMIT-RAW.
           PERFORM VARYING W-J FROM 1 BY 1 UNTIL W-J > W-SLEN
               MOVE W-STR(W-J:1) TO W-C
               PERFORM EMIT-CHAR
           END-PERFORM.

      *> W-STR(1:W-SLEN) as a JSON string literal.
       EMIT-QUOTED.
           MOVE '"' TO W-C
           PERFORM EMIT-CHAR
           PERFORM VARYING W-J FROM 1 BY 1 UNTIL W-J > W-SLEN
               MOVE W-STR(W-J:1) TO W-C
               COMPUTE W-N = FUNCTION ORD(W-C) - 1
               EVALUATE TRUE
                   WHEN W-C = '"' OR W-C = "\"
                       MOVE "\" TO W-C
                       PERFORM EMIT-CHAR
                       MOVE W-STR(W-J:1) TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N = 10
                       PERFORM EMIT-BACKSLASH
                       MOVE "n" TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N = 13
                       PERFORM EMIT-BACKSLASH
                       MOVE "r" TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N = 9
                       PERFORM EMIT-BACKSLASH
                       MOVE "t" TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N = 8
                       PERFORM EMIT-BACKSLASH
                       MOVE "b" TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N = 12
                       PERFORM EMIT-BACKSLASH
                       MOVE "f" TO W-C
                       PERFORM EMIT-CHAR
                   WHEN W-N < 32
                       PERFORM EMIT-BACKSLASH
                       MOVE "u" TO W-C
                       PERFORM EMIT-CHAR
                       MOVE "0" TO W-C
                       PERFORM EMIT-CHAR
                       PERFORM EMIT-CHAR
                       COMPUTE W-CP = W-N / 16 + 1
                       MOVE W-HEXDIGITS(W-CP:1) TO W-C
                       PERFORM EMIT-CHAR
                       COMPUTE W-CP = FUNCTION MOD(W-N, 16) + 1
                       MOVE W-HEXDIGITS(W-CP:1) TO W-C
                       PERFORM EMIT-CHAR
                   WHEN OTHER
                       PERFORM EMIT-CHAR
               END-EVALUATE
           END-PERFORM
           MOVE '"' TO W-C
           PERFORM EMIT-CHAR.

       EMIT-BACKSLASH.
           MOVE "\" TO W-C
           PERFORM EMIT-CHAR.

       END PROGRAM STD-JSON.
