      *> cobstd STD-REGEX: regular expressions. Interface:
      *> copy/regex.cpy.
      *>
      *> A pattern is tokenized (counted repeats are expanded there),
      *> put in postfix order, and built into a Thompson NFA. Matching
      *> walks the NFA with an explicit backtracking stack, which also
      *> records old capture values to restore on the way back.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STD-REGEX.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *> the compiled pattern, kept between calls
       01 W-CACHE-OK     PIC X VALUE "N".
       01 W-CACHE-PAT    PIC X(256).
       01 W-CACHE-PLEN   PIC S9(9) COMP-5 VALUE -1.
       01 W-CACHE-ICASE  PIC X.
       01 W-START-STATE  PIC S9(9) COMP-5.

       01 W-PLEN         PIC S9(9) COMP-5.
       01 W-TLEN         PIC S9(9) COMP-5.
       01 W-WLEN         PIC S9(9) COMP-5.
       01 W-ICASE        PIC X.
       01 W-I            PIC S9(9) COMP-5.
       01 W-J            PIC S9(9) COMP-5.
       01 W-K            PIC S9(9) COMP-5.
       01 W-N            PIC S9(9) COMP-5.
       01 W-C            PIC X.
       01 W-ORD          PIC S9(9) COMP-5.
       01 W-LO           PIC S9(9) COMP-5.
       01 W-HI           PIC S9(9) COMP-5.
       01 W-TALLY        PIC S9(9) COMP-5.

      *> tokens: L literal, D dot, C class, ^ $ ( ) | * + ?
       01 W-NTOK         PIC S9(9) COMP-5.
       01 W-TOKS.
          05 W-TOK OCCURS 1000.
             10 W-T-TYPE    PIC X.
             10 W-T-VAL     PIC S9(9) COMP-5.
             10 W-T-LAZY    PIC X.
       01 W-LA-START     PIC S9(9) COMP-5.
       01 W-LA-END       PIC S9(9) COMP-5.
       01 W-NGROUP       PIC S9(9) COMP-5.
       01 W-GDEPTH       PIC S9(9) COMP-5.
       01 W-GSTACK.
          05 W-GS-TOK OCCURS 100 PIC S9(9) COMP-5.
       01 W-RM           PIC S9(9) COMP-5.
       01 W-RN           PIC S9(9) COMP-5.
       01 W-RUNLIM       PIC X.
       01 W-RLAZY        PIC X.
       01 W-RLEN         PIC S9(9) COMP-5.
       01 W-RCOPY.
          05 W-RC OCCURS 1000.
             10 W-RC-TYPE   PIC X.
             10 W-RC-VAL    PIC S9(9) COMP-5.
             10 W-RC-LAZY   PIC X.
       01 W-SAVE-I       PIC S9(9) COMP-5.

      *> character classes: byte n is "1" if CHAR(n) is in the class
       01 W-NCLS         PIC S9(9) COMP-5.
       01 W-CLASSES.
          05 W-CLS OCCURS 100 PIC X(256).
       01 W-SET          PIC X(256).
       01 W-NEG          PIC X.
       01 W-FIRST        PIC X.
       01 W-HAVE-LO      PIC X.

      *> postfix: tokens plus . (concat), E (empty), G (group)
       01 W-NPOST        PIC S9(9) COMP-5.
       01 W-POSTS.
          05 W-POST OCCURS 3000.
             10 W-P-TYPE    PIC X.
             10 W-P-VAL     PIC S9(9) COMP-5.
             10 W-P-LAZY    PIC X.
       01 W-NALT         PIC S9(9) COMP-5.
       01 W-NATOM        PIC S9(9) COMP-5.
       01 W-PSP          PIC S9(9) COMP-5.
       01 W-PSTACK.
          05 W-PS OCCURS 100.
             10 W-PS-NALT   PIC S9(9) COMP-5.
             10 W-PS-NATOM  PIC S9(9) COMP-5.
             10 W-PS-GROUP  PIC S9(9) COMP-5.
       01 W-ETYPE        PIC X.
       01 W-EVAL         PIC S9(9) COMP-5.
       01 W-ELAZY        PIC X.

      *> NFA: L D C ^ $ E(jump) S(split) V(save) M(match)
       01 W-NST          PIC S9(9) COMP-5.
       01 W-STATES.
          05 W-ST OCCURS 4000.
             10 W-S-TYPE    PIC X.
             10 W-S-VAL     PIC S9(9) COMP-5.
             10 W-S-OUT1    PIC S9(9) COMP-5.
             10 W-S-OUT2    PIC S9(9) COMP-5.
      *> dangling outs of a fragment, as linked lists
       01 W-NHOLE        PIC S9(9) COMP-5.
       01 W-HOLES.
          05 W-HOLE OCCURS 4000.
             10 W-H-STATE   PIC S9(9) COMP-5.
             10 W-H-WHICH   PIC 9.
             10 W-H-NEXT    PIC S9(9) COMP-5.
       01 W-NFRAG        PIC S9(9) COMP-5.
       01 W-FRAGS.
          05 W-FRAG OCCURS 3000.
             10 W-F-START   PIC S9(9) COMP-5.
             10 W-F-HEAD    PIC S9(9) COMP-5.
             10 W-F-TAIL    PIC S9(9) COMP-5.
       01 W-E1-START     PIC S9(9) COMP-5.
       01 W-E1-HEAD      PIC S9(9) COMP-5.
       01 W-E1-TAIL      PIC S9(9) COMP-5.
       01 W-E2-START     PIC S9(9) COMP-5.
       01 W-E2-HEAD      PIC S9(9) COMP-5.
       01 W-E2-TAIL      PIC S9(9) COMP-5.
       01 W-S            PIC S9(9) COMP-5.
       01 W-S2           PIC S9(9) COMP-5.
       01 W-HL           PIC S9(9) COMP-5.
       01 W-TARGET       PIC S9(9) COMP-5.

      *> matching
       01 W-CAPS.
          05 W-CAP OCCURS 20 PIC S9(9) COMP-5.
       01 W-NBT          PIC S9(9) COMP-5.
       01 W-BTS.
          05 W-BT OCCURS 50000.
             10 W-BT-KIND   PIC X.
             10 W-BT-A      PIC S9(9) COMP-5.
             10 W-BT-B      PIC S9(9) COMP-5.
       01 W-PC           PIC S9(9) COMP-5.
       01 W-SP           PIC S9(9) COMP-5.
       01 W-AT           PIC S9(9) COMP-5.
       01 W-END          PIC S9(9) COMP-5.
       01 W-OK           PIC X.
       01 W-FULL         PIC X.
       01 W-STEPS        PIC S9(18) COMP-5.
       01 W-POS          PIC S9(9) COMP-5.
       01 W-OUT          PIC S9(9) COMP-5.
       01 W-G            PIC S9(9) COMP-5.
       LINKAGE SECTION.
       COPY REGEX OF COBSTD.
       PROCEDURE DIVISION USING STD-REGEX.
       MAIN-PARA.
           MOVE "00" TO STD-REGEX-STATUS
           MOVE "N" TO STD-REGEX-FOUND
           MOVE 0 TO STD-REGEX-ERROR-POS STD-REGEX-MATCH-POS
           MOVE 0 TO STD-REGEX-MATCH-LEN W-STEPS
           PERFORM VARYING W-G FROM 1 BY 1 UNTIL W-G > 10
               MOVE 0 TO STD-REGEX-G-POS(W-G) STD-REGEX-G-LEN(W-G)
           END-PERFORM
           IF STD-REGEX-OP NOT = "FIND" AND NOT = "MATCH"
              AND NOT = "COUNT" AND NOT = "REPLACE"
              AND NOT = "COMPILE"
               MOVE "BO" TO STD-REGEX-STATUS
           ELSE
               PERFORM SET-LENGTHS
               PERFORM ENSURE-COMPILED
           END-IF
           IF STD-REGEX-STATUS = "00"
               EVALUATE STD-REGEX-OP
                   WHEN "FIND"     PERFORM DO-FIND
                   WHEN "MATCH"    PERFORM DO-MATCH
                   WHEN "COUNT"    PERFORM DO-COUNT
                   WHEN "REPLACE"  PERFORM DO-REPLACE
               END-EVALUATE
           END-IF
           GOBACK.

       SET-LENGTHS.
           MOVE STD-REGEX-PATTERN-LEN TO W-PLEN
           IF W-PLEN = 0 OR W-PLEN > 256
               MOVE 256 TO W-PLEN
               PERFORM UNTIL W-PLEN = 0
                   IF STD-REGEX-PATTERN(W-PLEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-PLEN
               END-PERFORM
           END-IF
           MOVE STD-REGEX-TEXT-LEN TO W-TLEN
           IF W-TLEN = 0 OR W-TLEN > 4096
               MOVE 4096 TO W-TLEN
               PERFORM UNTIL W-TLEN = 0
                   IF STD-REGEX-TEXT(W-TLEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-TLEN
               END-PERFORM
           END-IF
           MOVE STD-REGEX-WITH-LEN TO W-WLEN
           IF W-WLEN = 0 OR W-WLEN > 256
               MOVE 256 TO W-WLEN
               PERFORM UNTIL W-WLEN = 0
                   IF STD-REGEX-WITH(W-WLEN:1) NOT = SPACE
                       EXIT PERFORM
                   END-IF
                   SUBTRACT 1 FROM W-WLEN
               END-PERFORM
           END-IF
           MOVE 0 TO W-TALLY
           INSPECT STD-REGEX-FLAGS TALLYING W-TALLY FOR ALL "i"
           INSPECT STD-REGEX-FLAGS TALLYING W-TALLY FOR ALL "I"
           IF W-TALLY > 0
               MOVE "Y" TO W-ICASE
           ELSE
               MOVE "N" TO W-ICASE
           END-IF.

       ENSURE-COMPILED.
           IF W-CACHE-OK = "Y" AND W-CACHE-PLEN = W-PLEN
              AND W-CACHE-ICASE = W-ICASE
              AND W-CACHE-PAT = STD-REGEX-PATTERN
               CONTINUE
           ELSE
               MOVE "N" TO W-CACHE-OK
               PERFORM TOKENIZE
               IF STD-REGEX-STATUS = "00"
                   PERFORM TO-POSTFIX
               END-IF
               IF STD-REGEX-STATUS = "00"
                   PERFORM BUILD-NFA
               END-IF
               IF STD-REGEX-STATUS = "00"
                   MOVE "Y" TO W-CACHE-OK
                   MOVE W-PLEN TO W-CACHE-PLEN
                   MOVE W-ICASE TO W-CACHE-ICASE
                   MOVE STD-REGEX-PATTERN TO W-CACHE-PAT
               END-IF
           END-IF.

       PATTERN-ERROR.
           IF STD-REGEX-STATUS = "00"
               MOVE "PE" TO STD-REGEX-STATUS
               MOVE W-I TO STD-REGEX-ERROR-POS
           END-IF.

       LIMIT-HIT.
           IF STD-REGEX-STATUS = "00"
               MOVE "OV" TO STD-REGEX-STATUS
               MOVE W-I TO STD-REGEX-ERROR-POS
           END-IF.

      *> -------------------------------------------------------- tokens
       TOKENIZE.
           MOVE 0 TO W-NTOK W-NCLS W-NGROUP W-GDEPTH
           MOVE 0 TO W-LA-START W-LA-END
           MOVE 1 TO W-I
           PERFORM UNTIL W-I > W-PLEN OR STD-REGEX-STATUS NOT = "00"
               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
               EVALUATE TRUE
                   WHEN W-C = "\"
                       PERFORM TOK-ESCAPE
                   WHEN W-C = "["
                       PERFORM TOK-CLASS
                   WHEN W-C = "."
                       MOVE "D" TO W-ETYPE
                       MOVE 0 TO W-EVAL
                       PERFORM ADD-ATOM
                       ADD 1 TO W-I
                   WHEN W-C = "^" OR W-C = "$"
                       MOVE W-C TO W-ETYPE
                       MOVE 0 TO W-EVAL
                       PERFORM ADD-TOKEN
                       MOVE 0 TO W-LA-START
                       ADD 1 TO W-I
                   WHEN W-C = "("
                       PERFORM TOK-OPEN
                   WHEN W-C = ")"
                       PERFORM TOK-CLOSE
                   WHEN W-C = "|"
                       MOVE "|" TO W-ETYPE
                       MOVE 0 TO W-EVAL
                       PERFORM ADD-TOKEN
                       MOVE 0 TO W-LA-START
                       ADD 1 TO W-I
                   WHEN W-C = "*" OR W-C = "+" OR W-C = "?"
                       IF W-LA-START = 0
                           PERFORM PATTERN-ERROR
                       ELSE
                           MOVE W-C TO W-ETYPE
                           MOVE 0 TO W-EVAL
                           ADD 1 TO W-I
                           PERFORM TOK-LAZY
                           PERFORM ADD-TOKEN
                           MOVE 0 TO W-LA-START
                       END-IF
                   WHEN W-C = "{"
                       PERFORM TOK-COUNT
                   WHEN OTHER
                       COMPUTE W-ORD = FUNCTION ORD(W-C)
                       PERFORM ADD-LITERAL
                       ADD 1 TO W-I
               END-EVALUATE
           END-PERFORM
           IF STD-REGEX-STATUS = "00" AND W-GDEPTH > 0
               PERFORM PATTERN-ERROR
           END-IF.

      *> A trailing ? after a quantifier makes it lazy.
       TOK-LAZY.
           MOVE "N" TO W-ELAZY
           IF W-I <= W-PLEN
               IF STD-REGEX-PATTERN(W-I:1) = "?"
                   MOVE "Y" TO W-ELAZY
                   ADD 1 TO W-I
               END-IF
           END-IF.

       ADD-TOKEN.
           IF W-NTOK >= 1000
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-NTOK
               MOVE W-ETYPE TO W-T-TYPE(W-NTOK)
               MOVE W-EVAL TO W-T-VAL(W-NTOK)
               MOVE "N" TO W-T-LAZY(W-NTOK)
               IF W-ETYPE = "*" OR W-ETYPE = "+" OR W-ETYPE = "?"
                   MOVE W-ELAZY TO W-T-LAZY(W-NTOK)
               END-IF
           END-IF.

      *> A one-token atom: it is what a following quantifier repeats.
       ADD-ATOM.
           PERFORM ADD-TOKEN
           MOVE W-NTOK TO W-LA-START W-LA-END.

      *> Character W-ORD; with "i", a letter becomes a two-case class.
       ADD-LITERAL.
           IF W-ICASE = "Y" AND ((W-ORD >= 66 AND W-ORD <= 91)
                             OR (W-ORD >= 98 AND W-ORD <= 123))
               PERFORM NEW-CLASS
               IF STD-REGEX-STATUS = "00"
                   MOVE "1" TO W-CLS(W-NCLS)(W-ORD:1)
                   PERFORM FOLD-CASE
                   MOVE "C" TO W-ETYPE
                   MOVE W-NCLS TO W-EVAL
                   PERFORM ADD-ATOM
               END-IF
           ELSE
               MOVE "L" TO W-ETYPE
               MOVE W-ORD TO W-EVAL
               PERFORM ADD-ATOM
           END-IF.

       NEW-CLASS.
           IF W-NCLS >= 100
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-NCLS
               MOVE ALL "0" TO W-CLS(W-NCLS)
           END-IF.

      *> Both cases of every letter in class W-NCLS.
       FOLD-CASE.
           PERFORM VARYING W-K FROM 66 BY 1 UNTIL W-K > 91
               IF W-CLS(W-NCLS)(W-K:1) = "1"
                  OR W-CLS(W-NCLS)(W-K + 32:1) = "1"
                   MOVE "1" TO W-CLS(W-NCLS)(W-K:1)
                   MOVE "1" TO W-CLS(W-NCLS)(W-K + 32:1)
               END-IF
           END-PERFORM.

      *> W-SET = the class named by escape letter W-C (d, w, s).
       ESCAPE-SET.
           MOVE ALL "0" TO W-SET
           EVALUATE W-C
               WHEN "d" WHEN "D"
                   MOVE ALL "1" TO W-SET(49:10)
               WHEN "w" WHEN "W"
                   MOVE ALL "1" TO W-SET(49:10)
                   MOVE ALL "1" TO W-SET(66:26)
                   MOVE ALL "1" TO W-SET(98:26)
                   MOVE "1" TO W-SET(96:1)
               WHEN "s" WHEN "S"
                   MOVE "1" TO W-SET(33:1)
                   MOVE ALL "1" TO W-SET(10:5)
           END-EVALUATE
           IF W-C = "D" OR W-C = "W" OR W-C = "S"
               INSPECT W-SET CONVERTING "01" TO "10"
           END-IF.

       TOK-ESCAPE.
           ADD 1 TO W-I
           IF W-I > W-PLEN
               SUBTRACT 1 FROM W-I
               PERFORM PATTERN-ERROR
           ELSE
               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
               ADD 1 TO W-I
               EVALUATE TRUE
                   WHEN W-C = "d" OR "D" OR "w" OR "W" OR "s" OR "S"
                       PERFORM NEW-CLASS
                       IF STD-REGEX-STATUS = "00"
                           PERFORM ESCAPE-SET
                           MOVE W-SET TO W-CLS(W-NCLS)
                           MOVE "C" TO W-ETYPE
                           MOVE W-NCLS TO W-EVAL
                           PERFORM ADD-ATOM
                       END-IF
                   WHEN W-C = "n"
                       MOVE 11 TO W-ORD
                       PERFORM ADD-LITERAL
                   WHEN W-C = "t"
                       MOVE 10 TO W-ORD
                       PERFORM ADD-LITERAL
                   WHEN W-C = "r"
                       MOVE 14 TO W-ORD
                       PERFORM ADD-LITERAL
                   WHEN (W-C >= "a" AND W-C <= "z")
                     OR (W-C >= "A" AND W-C <= "Z")
                     OR (W-C >= "0" AND W-C <= "9")
      *>               \b, \1 and friends are not supported
                       SUBTRACT 1 FROM W-I
                       PERFORM PATTERN-ERROR
                   WHEN OTHER
                       COMPUTE W-ORD = FUNCTION ORD(W-C)
                       PERFORM ADD-LITERAL
               END-EVALUATE
           END-IF.

      *> [...] at W-I.
       TOK-CLASS.
           PERFORM NEW-CLASS
           ADD 1 TO W-I
           MOVE "N" TO W-NEG
           IF W-I <= W-PLEN
               IF STD-REGEX-PATTERN(W-I:1) = "^"
                   MOVE "Y" TO W-NEG
                   ADD 1 TO W-I
               END-IF
           END-IF
           MOVE "Y" TO W-FIRST
           PERFORM UNTIL STD-REGEX-STATUS NOT = "00"
               IF W-I > W-PLEN
                   PERFORM PATTERN-ERROR
                   EXIT PERFORM
               END-IF
               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
               IF W-C = "]" AND W-FIRST = "N"
                   ADD 1 TO W-I
                   EXIT PERFORM
               END-IF
               MOVE "N" TO W-FIRST
               MOVE "Y" TO W-HAVE-LO
               ADD 1 TO W-I
               IF W-C = "\"
                   IF W-I > W-PLEN
                       PERFORM PATTERN-ERROR
                       EXIT PERFORM
                   END-IF
                   MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
                   ADD 1 TO W-I
                   EVALUATE TRUE
                       WHEN W-C = "d" OR "D" OR "w" OR "W" OR "s" OR "S"
                           PERFORM ESCAPE-SET
                           PERFORM VARYING W-K FROM 1 BY 1
                                   UNTIL W-K > 256
                               IF W-SET(W-K:1) = "1"
                                   MOVE "1" TO W-CLS(W-NCLS)(W-K:1)
                               END-IF
                           END-PERFORM
                           MOVE "N" TO W-HAVE-LO
                       WHEN W-C = "n"
                           MOVE 11 TO W-LO
                       WHEN W-C = "t"
                           MOVE 10 TO W-LO
                       WHEN W-C = "r"
                           MOVE 14 TO W-LO
                       WHEN OTHER
                           COMPUTE W-LO = FUNCTION ORD(W-C)
                   END-EVALUATE
               ELSE
                   COMPUTE W-LO = FUNCTION ORD(W-C)
               END-IF
               IF W-HAVE-LO = "Y"
                   MOVE W-LO TO W-HI
                   IF W-I + 1 <= W-PLEN
                       IF STD-REGEX-PATTERN(W-I:1) = "-"
                          AND STD-REGEX-PATTERN(W-I + 1:1) NOT = "]"
                           MOVE STD-REGEX-PATTERN(W-I + 1:1) TO W-C
                           ADD 2 TO W-I
                           IF W-C = "\" AND W-I <= W-PLEN
                               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
                               ADD 1 TO W-I
                           END-IF
                           COMPUTE W-HI = FUNCTION ORD(W-C)
                           IF W-HI < W-LO
                               PERFORM PATTERN-ERROR
                           END-IF
                       END-IF
                   END-IF
                   IF STD-REGEX-STATUS = "00"
                       COMPUTE W-N = W-HI - W-LO + 1
                       MOVE ALL "1" TO W-CLS(W-NCLS)(W-LO:W-N)
                   END-IF
               END-IF
           END-PERFORM
           IF STD-REGEX-STATUS = "00"
               IF W-ICASE = "Y"
                   PERFORM FOLD-CASE
               END-IF
               IF W-NEG = "Y"
                   INSPECT W-CLS(W-NCLS) CONVERTING "01" TO "10"
               END-IF
               MOVE "C" TO W-ETYPE
               MOVE W-NCLS TO W-EVAL
               PERFORM ADD-ATOM
           END-IF.

       TOK-OPEN.
           MOVE 0 TO W-EVAL
           ADD 1 TO W-I
           IF W-I + 1 <= W-PLEN
               IF STD-REGEX-PATTERN(W-I:2) = "?:"
                   ADD 2 TO W-I
                   MOVE -1 TO W-EVAL
               END-IF
           END-IF
           IF W-EVAL = 0
               ADD 1 TO W-NGROUP
               MOVE W-NGROUP TO W-EVAL
           END-IF
           IF W-GDEPTH >= 100
               PERFORM LIMIT-HIT
           ELSE
               MOVE "(" TO W-ETYPE
               PERFORM ADD-TOKEN
               ADD 1 TO W-GDEPTH
               MOVE W-NTOK TO W-GS-TOK(W-GDEPTH)
               MOVE 0 TO W-LA-START
           END-IF.

       TOK-CLOSE.
           IF W-GDEPTH = 0
               PERFORM PATTERN-ERROR
           ELSE
               MOVE ")" TO W-ETYPE
               MOVE 0 TO W-EVAL
               PERFORM ADD-TOKEN
               MOVE W-GS-TOK(W-GDEPTH) TO W-LA-START
               MOVE W-NTOK TO W-LA-END
               SUBTRACT 1 FROM W-GDEPTH
               ADD 1 TO W-I
           END-IF.

      *> {m}, {m,} or {m,n}; anything else is a literal "{".
       TOK-COUNT.
           MOVE W-I TO W-SAVE-I
           MOVE 0 TO W-RM W-RN
           MOVE "N" TO W-RUNLIM
           ADD 1 TO W-I
           MOVE 0 TO W-N
           PERFORM UNTIL W-I > W-PLEN
               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
               IF W-C < "0" OR W-C > "9"
                   EXIT PERFORM
               END-IF
               COMPUTE W-RM = W-RM * 10 + FUNCTION ORD(W-C)
                                        - FUNCTION ORD("0")
               ADD 1 TO W-N
               ADD 1 TO W-I
           END-PERFORM
           MOVE W-RM TO W-RN
           MOVE SPACE TO W-C
           IF W-I <= W-PLEN
               MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
           END-IF
           IF W-N > 0 AND W-C = ","
               ADD 1 TO W-I
               MOVE 0 TO W-RN W-N
               PERFORM UNTIL W-I > W-PLEN
                   MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
                   IF W-C < "0" OR W-C > "9"
                       EXIT PERFORM
                   END-IF
                   COMPUTE W-RN = W-RN * 10 + FUNCTION ORD(W-C)
                                            - FUNCTION ORD("0")
                   ADD 1 TO W-N
                   ADD 1 TO W-I
               END-PERFORM
               IF W-N = 0
                   MOVE "Y" TO W-RUNLIM
               END-IF
               MOVE 1 TO W-N
               MOVE SPACE TO W-C
               IF W-I <= W-PLEN
                   MOVE STD-REGEX-PATTERN(W-I:1) TO W-C
               END-IF
           END-IF
           IF W-N > 0 AND W-C = "}"
               ADD 1 TO W-I
               PERFORM TOK-LAZY
               MOVE W-ELAZY TO W-RLAZY
               EVALUATE TRUE
                   WHEN W-LA-START = 0
                       MOVE W-SAVE-I TO W-I
                       PERFORM PATTERN-ERROR
                   WHEN W-RUNLIM = "N" AND W-RN < W-RM
                       MOVE W-SAVE-I TO W-I
                       PERFORM PATTERN-ERROR
                   WHEN W-RM > 100 OR W-RN > 100
                       MOVE W-SAVE-I TO W-I
                       PERFORM LIMIT-HIT
                   WHEN OTHER
                       PERFORM EXPAND-COUNT
               END-EVALUATE
           ELSE
      *>       not a repeat count: "{" stands for itself
               MOVE W-SAVE-I TO W-I
               MOVE 124 TO W-ORD
               PERFORM ADD-LITERAL
               ADD 1 TO W-I
           END-IF.

      *> Repeat tokens W-LA-START..W-LA-END: atom{m,n} becomes m
      *> copies then n-m optional ones; {m,} ends with a starred one.
      *> Copies of a group keep its number, so it reports the last
      *> repetition, as other engines do.
       EXPAND-COUNT.
           COMPUTE W-RLEN = W-LA-END - W-LA-START + 1
           PERFORM VARYING W-K FROM 1 BY 1 UNTIL W-K > W-RLEN
               COMPUTE W-J = W-LA-START + W-K - 1
               MOVE W-T-TYPE(W-J) TO W-RC-TYPE(W-K)
               MOVE W-T-VAL(W-J) TO W-RC-VAL(W-K)
               MOVE W-T-LAZY(W-J) TO W-RC-LAZY(W-K)
           END-PERFORM
           MOVE W-RLAZY TO W-ELAZY
           EVALUATE TRUE
               WHEN W-RM = 0 AND W-RUNLIM = "Y"
                   MOVE "*" TO W-ETYPE
                   PERFORM ADD-TOKEN
               WHEN W-RM = 0 AND W-RN = 0
                   COMPUTE W-NTOK = W-LA-START - 1
               WHEN W-RM = 0
                   MOVE "?" TO W-ETYPE
                   PERFORM ADD-TOKEN
                   PERFORM VARYING W-J FROM 2 BY 1 UNTIL W-J > W-RN
                       PERFORM APPEND-COPY
                       MOVE "?" TO W-ETYPE
                       PERFORM ADD-TOKEN
                   END-PERFORM
               WHEN OTHER
                   PERFORM VARYING W-J FROM 2 BY 1 UNTIL W-J > W-RM
                       PERFORM APPEND-COPY
                   END-PERFORM
                   IF W-RUNLIM = "Y"
                       PERFORM APPEND-COPY
                       MOVE "*" TO W-ETYPE
                       PERFORM ADD-TOKEN
                   ELSE
                       PERFORM VARYING W-J FROM W-RM BY 1
                               UNTIL W-J >= W-RN
                           PERFORM APPEND-COPY
                           MOVE "?" TO W-ETYPE
                           PERFORM ADD-TOKEN
                       END-PERFORM
                   END-IF
           END-EVALUATE
           MOVE 0 TO W-LA-START.

       APPEND-COPY.
           PERFORM VARYING W-K FROM 1 BY 1 UNTIL W-K > W-RLEN
               IF W-NTOK >= 1000
                   PERFORM LIMIT-HIT
                   EXIT PERFORM
               END-IF
               ADD 1 TO W-NTOK
               MOVE W-RC-TYPE(W-K) TO W-T-TYPE(W-NTOK)
               MOVE W-RC-VAL(W-K) TO W-T-VAL(W-NTOK)
               MOVE W-RC-LAZY(W-K) TO W-T-LAZY(W-NTOK)
           END-PERFORM.

      *> ------------------------------------------------------- postfix
      *> Russ Cox's re2post with an explicit stack, plus E for an
      *> empty alternative or group.
       TO-POSTFIX.
           MOVE 0 TO W-NPOST W-NALT W-NATOM W-PSP
           PERFORM VARYING W-J FROM 1 BY 1
                   UNTIL W-J > W-NTOK OR STD-REGEX-STATUS NOT = "00"
               EVALUATE W-T-TYPE(W-J)
                   WHEN "("
                       IF W-NATOM > 1
                           SUBTRACT 1 FROM W-NATOM
                           PERFORM EMIT-CONCAT
                       END-IF
                       ADD 1 TO W-PSP
                       MOVE W-NALT TO W-PS-NALT(W-PSP)
                       MOVE W-NATOM TO W-PS-NATOM(W-PSP)
                       MOVE W-T-VAL(W-J) TO W-PS-GROUP(W-PSP)
                       MOVE 0 TO W-NALT W-NATOM
                   WHEN "|"
                       PERFORM CLOSE-CONCATS
                       ADD 1 TO W-NALT
                   WHEN ")"
                       PERFORM CLOSE-CONCATS
                       PERFORM UNTIL W-NALT = 0
                           MOVE "|" TO W-ETYPE
                           MOVE 0 TO W-EVAL
                           PERFORM EMIT-POST
                           SUBTRACT 1 FROM W-NALT
                       END-PERFORM
                       MOVE W-PS-GROUP(W-PSP) TO W-EVAL
                       MOVE W-PS-NALT(W-PSP) TO W-NALT
                       MOVE W-PS-NATOM(W-PSP) TO W-NATOM
                       SUBTRACT 1 FROM W-PSP
                       MOVE "G" TO W-ETYPE
                       PERFORM EMIT-POST
                       ADD 1 TO W-NATOM
                   WHEN "*" WHEN "+" WHEN "?"
                       MOVE W-T-TYPE(W-J) TO W-ETYPE
                       MOVE 0 TO W-EVAL
                       MOVE W-T-LAZY(W-J) TO W-ELAZY
                       PERFORM EMIT-POST
                   WHEN OTHER
                       IF W-NATOM > 1
                           SUBTRACT 1 FROM W-NATOM
                           PERFORM EMIT-CONCAT
                       END-IF
                       MOVE W-T-TYPE(W-J) TO W-ETYPE
                       MOVE W-T-VAL(W-J) TO W-EVAL
                       PERFORM EMIT-POST
                       ADD 1 TO W-NATOM
               END-EVALUATE
           END-PERFORM
           IF STD-REGEX-STATUS = "00"
               PERFORM CLOSE-CONCATS
               PERFORM UNTIL W-NALT = 0
                   MOVE "|" TO W-ETYPE
                   MOVE 0 TO W-EVAL
                   PERFORM EMIT-POST
                   SUBTRACT 1 FROM W-NALT
               END-PERFORM
           END-IF.

      *> Join the atoms of the current branch into one (E if none).
       CLOSE-CONCATS.
           IF W-NATOM = 0
               MOVE "E" TO W-ETYPE
               MOVE 0 TO W-EVAL
               PERFORM EMIT-POST
               MOVE 1 TO W-NATOM
           END-IF
           SUBTRACT 1 FROM W-NATOM
           PERFORM UNTIL W-NATOM <= 0
               PERFORM EMIT-CONCAT
               SUBTRACT 1 FROM W-NATOM
           END-PERFORM
           MOVE 0 TO W-NATOM.

       EMIT-CONCAT.
           MOVE "." TO W-ETYPE
           MOVE 0 TO W-EVAL
           PERFORM EMIT-POST.

       EMIT-POST.
           IF W-NPOST >= 3000
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-NPOST
               MOVE W-ETYPE TO W-P-TYPE(W-NPOST)
               MOVE W-EVAL TO W-P-VAL(W-NPOST)
               MOVE "N" TO W-P-LAZY(W-NPOST)
               IF W-ETYPE = "*" OR W-ETYPE = "+" OR W-ETYPE = "?"
                   MOVE W-ELAZY TO W-P-LAZY(W-NPOST)
               END-IF
           END-IF.

      *> ----------------------------------------------------------- NFA
       BUILD-NFA.
           MOVE 0 TO W-NST W-NHOLE W-NFRAG
           PERFORM VARYING W-J FROM 1 BY 1
                   UNTIL W-J > W-NPOST OR STD-REGEX-STATUS NOT = "00"
               EVALUATE W-P-TYPE(W-J)
                   WHEN "."
                       PERFORM POP-E2
                       PERFORM POP-E1
                       MOVE W-E1-HEAD TO W-HL
                       MOVE W-E2-START TO W-TARGET
                       PERFORM PATCH
                       MOVE W-E1-START TO W-E2-START
                       PERFORM PUSH-E2
                   WHEN "|"
                       PERFORM POP-E2
                       PERFORM POP-E1
                       MOVE "S" TO W-ETYPE
                       PERFORM NEW-STATE
                       MOVE W-E1-START TO W-S-OUT1(W-S)
                       MOVE W-E2-START TO W-S-OUT2(W-S)
                       MOVE W-E1-TAIL TO W-K
                       MOVE W-E2-HEAD TO W-H-NEXT(W-K)
                       MOVE W-S TO W-E2-START
                       MOVE W-E1-HEAD TO W-E2-HEAD
                       PERFORM PUSH-E2
                   WHEN "?"
                       PERFORM POP-E2
                       MOVE "S" TO W-ETYPE
                       PERFORM NEW-STATE
                       IF W-P-LAZY(W-J) = "Y"
                           MOVE W-E2-START TO W-S-OUT2(W-S)
                           MOVE 1 TO W-K
                       ELSE
                           MOVE W-E2-START TO W-S-OUT1(W-S)
                           MOVE 2 TO W-K
                       END-IF
                       PERFORM NEW-HOLE
                       MOVE W-E2-TAIL TO W-K
                       MOVE W-NHOLE TO W-H-NEXT(W-K)
                       MOVE W-NHOLE TO W-E2-TAIL
                       MOVE W-S TO W-E2-START
                       PERFORM PUSH-E2
                   WHEN "*" WHEN "+"
                       PERFORM POP-E2
                       MOVE "S" TO W-ETYPE
                       PERFORM NEW-STATE
                       MOVE W-E2-HEAD TO W-HL
                       MOVE W-S TO W-TARGET
                       PERFORM PATCH
                       IF W-P-LAZY(W-J) = "Y"
                           MOVE W-E2-START TO W-S-OUT2(W-S)
                           MOVE 1 TO W-K
                       ELSE
                           MOVE W-E2-START TO W-S-OUT1(W-S)
                           MOVE 2 TO W-K
                       END-IF
                       PERFORM NEW-HOLE
                       MOVE W-NHOLE TO W-E2-HEAD W-E2-TAIL
                       IF W-P-TYPE(W-J) = "*"
                           MOVE W-S TO W-E2-START
                       END-IF
                       PERFORM PUSH-E2
                   WHEN "G"
                       IF W-P-VAL(W-J) >= 1 AND W-P-VAL(W-J) <= 9
                           PERFORM POP-E2
                           MOVE "V" TO W-ETYPE
                           PERFORM NEW-STATE
                           COMPUTE W-S-VAL(W-S) = W-P-VAL(W-J) * 2 + 1
                           MOVE W-E2-START TO W-S-OUT1(W-S)
                           MOVE W-S TO W-S2
                           PERFORM NEW-STATE
                           COMPUTE W-S-VAL(W-S) = W-P-VAL(W-J) * 2 + 2
                           MOVE W-E2-HEAD TO W-HL
                           MOVE W-S TO W-TARGET
                           PERFORM PATCH
                           MOVE 1 TO W-K
                           PERFORM NEW-HOLE
                           MOVE W-NHOLE TO W-E2-HEAD W-E2-TAIL
                           MOVE W-S2 TO W-E2-START
                           PERFORM PUSH-E2
                       END-IF
                   WHEN OTHER
      *>               L D C ^ $ E: one state with one open exit
                       MOVE W-P-TYPE(W-J) TO W-ETYPE
                       PERFORM NEW-STATE
                       MOVE W-P-VAL(W-J) TO W-S-VAL(W-S)
                       MOVE 1 TO W-K
                       PERFORM NEW-HOLE
                       MOVE W-S TO W-E2-START
                       MOVE W-NHOLE TO W-E2-HEAD W-E2-TAIL
                       PERFORM PUSH-E2
               END-EVALUATE
           END-PERFORM
           IF STD-REGEX-STATUS = "00"
               IF W-NFRAG NOT = 1
                   PERFORM PATTERN-ERROR
               ELSE
                   PERFORM POP-E2
                   MOVE "M" TO W-ETYPE
                   PERFORM NEW-STATE
                   MOVE W-E2-HEAD TO W-HL
                   MOVE W-S TO W-TARGET
                   PERFORM PATCH
                   MOVE W-E2-START TO W-START-STATE
               END-IF
           END-IF.

       NEW-STATE.
           IF W-NST >= 4000
               PERFORM LIMIT-HIT
               MOVE 4000 TO W-S
           ELSE
               ADD 1 TO W-NST
               MOVE W-NST TO W-S
               MOVE W-ETYPE TO W-S-TYPE(W-S)
               MOVE 0 TO W-S-VAL(W-S) W-S-OUT1(W-S) W-S-OUT2(W-S)
           END-IF.

      *> A hole for exit W-K (1 or 2) of state W-S.
       NEW-HOLE.
           IF W-NHOLE >= 4000
               PERFORM LIMIT-HIT
           ELSE
               ADD 1 TO W-NHOLE
               MOVE W-S TO W-H-STATE(W-NHOLE)
               MOVE W-K TO W-H-WHICH(W-NHOLE)
               MOVE 0 TO W-H-NEXT(W-NHOLE)
           END-IF.

      *> Point every hole in list W-HL at state W-TARGET.
       PATCH.
           PERFORM UNTIL W-HL = 0
               IF W-H-WHICH(W-HL) = 1
                   MOVE W-TARGET TO W-S-OUT1(W-H-STATE(W-HL))
               ELSE
                   MOVE W-TARGET TO W-S-OUT2(W-H-STATE(W-HL))
               END-IF
               MOVE W-H-NEXT(W-HL) TO W-HL
           END-PERFORM.

       POP-E1.
           MOVE W-F-START(W-NFRAG) TO W-E1-START
           MOVE W-F-HEAD(W-NFRAG) TO W-E1-HEAD
           MOVE W-F-TAIL(W-NFRAG) TO W-E1-TAIL
           SUBTRACT 1 FROM W-NFRAG.

       POP-E2.
           MOVE W-F-START(W-NFRAG) TO W-E2-START
           MOVE W-F-HEAD(W-NFRAG) TO W-E2-HEAD
           MOVE W-F-TAIL(W-NFRAG) TO W-E2-TAIL
           SUBTRACT 1 FROM W-NFRAG.

       PUSH-E2.
           ADD 1 TO W-NFRAG
           MOVE W-E2-START TO W-F-START(W-NFRAG)
           MOVE W-E2-HEAD TO W-F-HEAD(W-NFRAG)
           MOVE W-E2-TAIL TO W-F-TAIL(W-NFRAG).

      *> ------------------------------------------------------ matching
      *> Try a match starting at W-AT. W-OK "Y" and W-END on success.
       TRY-AT.
           MOVE "N" TO W-OK
           PERFORM VARYING W-G FROM 1 BY 1 UNTIL W-G > 20
               MOVE 0 TO W-CAP(W-G)
           END-PERFORM
           MOVE 1 TO W-NBT
           MOVE "T" TO W-BT-KIND(1)
           MOVE W-START-STATE TO W-BT-A(1)
           MOVE W-AT TO W-BT-B(1)
           PERFORM UNTIL W-NBT = 0 OR W-OK = "Y"
                      OR STD-REGEX-STATUS NOT = "00"
               IF W-BT-KIND(W-NBT) = "U"
                   MOVE W-BT-B(W-NBT) TO W-CAP(W-BT-A(W-NBT))
                   SUBTRACT 1 FROM W-NBT
               ELSE
                   MOVE W-BT-A(W-NBT) TO W-PC
                   MOVE W-BT-B(W-NBT) TO W-SP
                   SUBTRACT 1 FROM W-NBT
                   PERFORM RUN-THREAD
               END-IF
           END-PERFORM.

      *> Follow one thread until it fails (W-PC 0) or matches.
       RUN-THREAD.
           PERFORM UNTIL W-PC = 0 OR W-OK = "Y"
                      OR STD-REGEX-STATUS NOT = "00"
               ADD 1 TO W-STEPS
               IF W-STEPS > 5000000
                   MOVE "TL" TO STD-REGEX-STATUS
                   EXIT PERFORM
               END-IF
               EVALUATE W-S-TYPE(W-PC)
                   WHEN "L"
                       MOVE 0 TO W-ORD
                       IF W-SP <= W-TLEN
                           COMPUTE W-ORD =
                               FUNCTION ORD(STD-REGEX-TEXT(W-SP:1))
                       END-IF
                       IF W-ORD = W-S-VAL(W-PC)
                           ADD 1 TO W-SP
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       ELSE
                           MOVE 0 TO W-PC
                       END-IF
                   WHEN "D"
                       MOVE 0 TO W-ORD
                       IF W-SP <= W-TLEN
                           COMPUTE W-ORD =
                               FUNCTION ORD(STD-REGEX-TEXT(W-SP:1))
                       END-IF
                       IF W-ORD > 0 AND W-ORD NOT = 11
                           ADD 1 TO W-SP
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       ELSE
                           MOVE 0 TO W-PC
                       END-IF
                   WHEN "C"
                       MOVE 0 TO W-ORD
                       IF W-SP <= W-TLEN
                           COMPUTE W-ORD =
                               FUNCTION ORD(STD-REGEX-TEXT(W-SP:1))
                       END-IF
                       MOVE "N" TO W-C
                       IF W-ORD > 0
                           MOVE W-CLS(W-S-VAL(W-PC))(W-ORD:1) TO W-C
                       END-IF
                       IF W-C = "1"
                           ADD 1 TO W-SP
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       ELSE
                           MOVE 0 TO W-PC
                       END-IF
                   WHEN "^"
                       IF W-SP = 1
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       ELSE
                           MOVE 0 TO W-PC
                       END-IF
                   WHEN "$"
                       IF W-SP = W-TLEN + 1
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       ELSE
                           MOVE 0 TO W-PC
                       END-IF
                   WHEN "E"
                       MOVE W-S-OUT1(W-PC) TO W-PC
                   WHEN "S"
                       IF W-NBT >= 50000
                           MOVE "OV" TO STD-REGEX-STATUS
                       ELSE
                           ADD 1 TO W-NBT
                           MOVE "T" TO W-BT-KIND(W-NBT)
                           MOVE W-S-OUT2(W-PC) TO W-BT-A(W-NBT)
                           MOVE W-SP TO W-BT-B(W-NBT)
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       END-IF
                   WHEN "V"
                       IF W-NBT >= 50000
                           MOVE "OV" TO STD-REGEX-STATUS
                       ELSE
                           ADD 1 TO W-NBT
                           MOVE "U" TO W-BT-KIND(W-NBT)
                           MOVE W-S-VAL(W-PC) TO W-BT-A(W-NBT)
                           MOVE W-CAP(W-S-VAL(W-PC)) TO W-BT-B(W-NBT)
                           MOVE W-SP TO W-CAP(W-S-VAL(W-PC))
                           MOVE W-S-OUT1(W-PC) TO W-PC
                       END-IF
                   WHEN "M"
                       IF W-FULL = "Y" AND W-SP NOT = W-TLEN + 1
                           MOVE 0 TO W-PC
                       ELSE
                           MOVE "Y" TO W-OK
                           MOVE W-SP TO W-END
                       END-IF
               END-EVALUATE
           END-PERFORM.

      *> Record a successful match at W-AT..W-END.
       SET-RESULT.
           MOVE "Y" TO STD-REGEX-FOUND
           MOVE W-AT TO STD-REGEX-MATCH-POS STD-REGEX-G-POS(1)
           COMPUTE STD-REGEX-MATCH-LEN = W-END - W-AT
           MOVE STD-REGEX-MATCH-LEN TO STD-REGEX-G-LEN(1)
           PERFORM VARYING W-G FROM 1 BY 1 UNTIL W-G > 9
               IF W-CAP(W-G * 2 + 1) > 0 AND W-CAP(W-G * 2 + 2) > 0
                   MOVE W-CAP(W-G * 2 + 1) TO STD-REGEX-G-POS(W-G + 1)
                   COMPUTE STD-REGEX-G-LEN(W-G + 1) =
                       W-CAP(W-G * 2 + 2) - W-CAP(W-G * 2 + 1)
               ELSE
                   MOVE 0 TO STD-REGEX-G-POS(W-G + 1)
                   MOVE 0 TO STD-REGEX-G-LEN(W-G + 1)
               END-IF
           END-PERFORM.

      *> Leftmost match starting at or after W-POS.
       SEARCH-FROM.
           MOVE "N" TO W-FULL
           MOVE "N" TO W-OK
           PERFORM VARYING W-AT FROM W-POS BY 1
                   UNTIL W-AT > W-TLEN + 1 OR W-OK = "Y"
                      OR STD-REGEX-STATUS NOT = "00"
               PERFORM TRY-AT
               IF W-OK = "Y"
                   PERFORM SET-RESULT
                   EXIT PERFORM
               END-IF
           END-PERFORM.

       DO-FIND.
           MOVE STD-REGEX-START TO W-POS
           IF W-POS < 1
               MOVE 1 TO W-POS
           END-IF
           PERFORM SEARCH-FROM.

       DO-MATCH.
           MOVE "Y" TO W-FULL
           MOVE 1 TO W-AT
           PERFORM TRY-AT
           IF W-OK = "Y"
               PERFORM SET-RESULT
           END-IF.

       DO-COUNT.
           MOVE 0 TO STD-REGEX-COUNT
           MOVE 1 TO W-POS
           PERFORM UNTIL W-POS > W-TLEN + 1
                      OR STD-REGEX-STATUS NOT = "00"
               PERFORM SEARCH-FROM
               IF W-OK NOT = "Y"
                   EXIT PERFORM
               END-IF
               ADD 1 TO STD-REGEX-COUNT
               PERFORM NEXT-POS
           END-PERFORM.

      *> Resume after the match; an empty match moves on one byte.
       NEXT-POS.
           IF W-END = W-AT
               COMPUTE W-POS = W-END + 1
           ELSE
               MOVE W-END TO W-POS
           END-IF.

       DO-REPLACE.
           MOVE 0 TO STD-REGEX-COUNT W-OUT
           MOVE SPACES TO STD-REGEX-RESULT
           MOVE 1 TO W-POS
           PERFORM UNTIL W-POS > W-TLEN + 1
                      OR STD-REGEX-STATUS NOT = "00"
               MOVE W-POS TO W-J
               PERFORM SEARCH-FROM
               IF W-OK NOT = "Y"
                   EXIT PERFORM
               END-IF
               ADD 1 TO STD-REGEX-COUNT
      *>       the text before the match
               MOVE W-J TO W-K
               COMPUTE W-N = W-AT - W-J
               PERFORM COPY-TEXT
               PERFORM APPEND-WITH
               IF W-END = W-AT
                   IF W-AT <= W-TLEN
                       MOVE W-AT TO W-K
                       MOVE 1 TO W-N
                       PERFORM COPY-TEXT
                   END-IF
               END-IF
               PERFORM NEXT-POS
           END-PERFORM
           IF STD-REGEX-STATUS = "00" AND W-POS <= W-TLEN
               MOVE W-POS TO W-K
               COMPUTE W-N = W-TLEN - W-POS + 1
               PERFORM COPY-TEXT
           END-IF
           MOVE W-OUT TO STD-REGEX-RESULT-LEN
           IF STD-REGEX-COUNT > 0
               MOVE "Y" TO STD-REGEX-FOUND
           ELSE
               MOVE "N" TO STD-REGEX-FOUND
           END-IF.

      *> Append TEXT(W-K:W-N) to RESULT.
       COPY-TEXT.
           IF W-N > 0
               IF W-OUT + W-N > 4096
                   MOVE "OV" TO STD-REGEX-STATUS
                   COMPUTE W-N = 4096 - W-OUT
               END-IF
               IF W-N > 0
                   MOVE STD-REGEX-TEXT(W-K:W-N)
                     TO STD-REGEX-RESULT(W-OUT + 1:W-N)
                   ADD W-N TO W-OUT
               END-IF
           END-IF.

      *> Append WITH, with $0..$9 replaced by groups and $$ by $.
       APPEND-WITH.
           MOVE 1 TO W-I
           PERFORM UNTIL W-I > W-WLEN
               MOVE STD-REGEX-WITH(W-I:1) TO W-C
               IF W-C = "$" AND W-I < W-WLEN
                   MOVE STD-REGEX-WITH(W-I + 1:1) TO W-C
                   IF W-C >= "0" AND W-C <= "9"
                       COMPUTE W-G = FUNCTION ORD(W-C)
                                   - FUNCTION ORD("0") + 1
                       IF STD-REGEX-G-POS(W-G) > 0
                           MOVE STD-REGEX-G-POS(W-G) TO W-K
                           MOVE STD-REGEX-G-LEN(W-G) TO W-N
                           PERFORM COPY-TEXT
                       END-IF
                       ADD 2 TO W-I
                   ELSE
                       IF W-C = "$"
                           ADD 1 TO W-I
                       END-IF
                       MOVE "$" TO W-C
                       PERFORM APPEND-CHAR
                       ADD 1 TO W-I
                   END-IF
               ELSE
                   PERFORM APPEND-CHAR
                   ADD 1 TO W-I
               END-IF
           END-PERFORM.

       APPEND-CHAR.
           IF W-OUT >= 4096
               MOVE "OV" TO STD-REGEX-STATUS
           ELSE
               ADD 1 TO W-OUT
               MOVE W-C TO STD-REGEX-RESULT(W-OUT:1)
           END-IF.

       END PROGRAM STD-REGEX.
