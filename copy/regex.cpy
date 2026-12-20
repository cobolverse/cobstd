      *> cobstd regex: regular expressions.  COPY REGEX OF COBSTD.
      *>
      *>   MOVE "FIND" TO STD-REGEX-OP
      *>   MOVE "([A-Z]{3})-(\d+)" TO STD-REGEX-PATTERN
      *>   MOVE "order ABC-1042 shipped" TO STD-REGEX-TEXT
      *>   CALL "STD-REGEX" USING STD-REGEX
      *>   -> FOUND "Y", MATCH-POS 7, MATCH-LEN 8,
      *>      group 1 = G-POS(2)/G-LEN(2) "ABC", group 2 = "1042"
      *>
      *> Operations (STD-REGEX-OP):
      *>   FIND     first match at or after START (0 = 1)
      *>            -> FOUND, MATCH-POS, MATCH-LEN, GROUP
      *>   MATCH    does the whole TEXT match?  -> FOUND, GROUP
      *>   COUNT    non-overlapping matches     -> COUNT
      *>   REPLACE  every match by WITH, where $0..$9 insert groups
      *>            and $$ a dollar sign -> RESULT, RESULT-LEN, COUNT
      *>   COMPILE  only check PATTERN          -> STATUS, ERROR-POS
      *> Group n is STD-REGEX-GROUP(n + 1); group 0 is the match. An
      *> unset group has G-POS 0.
      *>
      *> Syntax: literals, ., [abc] [a-z] [^...], \d \w \s \D \W \S,
      *> \n \t \r, \ before punctuation, ^ $ (whole text), groups
      *> (...) and (?:...), alternation |, and * + ? {m} {m,} {m,n},
      *> each lazy with a trailing ?. FLAGS "i": ignore case.
      *> Backtracking, so a pattern can be slow: after 5,000,000
      *> steps STATUS is "TL". The last pattern stays compiled.
      *>
      *> Lengths: PATTERN-LEN and TEXT-LEN 0 mean "up to the last
      *> non-space"; WITH-LEN 0 means the same, and an all-space WITH
      *> is empty. STATUS: "00" ok, "PE" pattern error at ERROR-POS,
      *> "TL" too many steps, "OV" a limit was hit (1,000 pattern
      *> tokens, 100 classes, 50,000 backtracking entries, 4,096
      *> result bytes), "BO" unknown op.
       01 STD-REGEX.
          05 STD-REGEX-OP           PIC X(8).
          05 STD-REGEX-STATUS       PIC XX.
          05 STD-REGEX-FLAGS        PIC X(4) VALUE SPACES.
          05 STD-REGEX-ERROR-POS    PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-PATTERN-LEN  PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-PATTERN      PIC X(256).
          05 STD-REGEX-TEXT-LEN     PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-TEXT         PIC X(4096).
          05 STD-REGEX-START        PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-WITH-LEN     PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-WITH         PIC X(256).
          05 STD-REGEX-FOUND        PIC X.
          05 STD-REGEX-COUNT        PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-MATCH-POS    PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-MATCH-LEN    PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-GROUP        OCCURS 10 TIMES.
             10 STD-REGEX-G-POS        PIC 9(5) COMP-5.
             10 STD-REGEX-G-LEN        PIC 9(5) COMP-5.
          05 STD-REGEX-RESULT-LEN   PIC 9(5) COMP-5 VALUE 0.
          05 STD-REGEX-RESULT       PIC X(4096).
