# cobstd

**[cobolverse.github.io/cobstd](https://cobolverse.github.io/cobstd/)**: every module, with examples and what they print.

**A standard library for COBOL**, written in COBOL and shipped as a
[cobpkg](https://github.com/cobolverse/cobpkg) package: strings, dates, hash maps,
sorting, JSON and regular expressions.

```toml
# cobpkg.toml
[dependencies]
cobstd = { git = "https://github.com/cobolverse/cobstd", version = "^0.2" }
```

```cobol
       WORKING-STORAGE SECTION.
       COPY JSON OF COBSTD.
       ...
           MOVE "PARSE" TO STD-JSON-OP
           MOVE '{"id": 7, "tags": ["a", "b"]}' TO STD-JSON-TEXT
           CALL "STD-JSON" USING STD-JSON
           MOVE "GET" TO STD-JSON-OP
           MOVE "$.tags[1]" TO STD-JSON-PATH
           CALL "STD-JSON" USING STD-JSON
           DISPLAY STD-JSON-VALUE(1:STD-JSON-VALUE-LEN)    *> b
```

Every module works the same way: `COPY NAME OF COBSTD` declares one record,
you set its `OP` and inputs, `CALL "STD-NAME" USING` it, and read the outputs
and `STATUS` from the same record. No pointers, no `ANY LENGTH`, no compiler
extensions, so the same calls work on GnuCOBOL and gcobol. Each copybook
starts with its full reference.

| Copybook | Program | Operations |
|---|---|---|
| `STR` | `STD-STR` | `SPLIT`, `JOIN`, `REPLACE`, `FIND`, `COUNT`, `STARTS`, `ENDS`, `PAD-LEFT` |
| `DATE` | `STD-DATE` | `VALID`, `ADD-DAYS`, `ADD-MONTHS` (end-of-month clamped), `DIFF`, `DOW`, `DOY`, `ISO-WEEK`, `EOM`, `LEAP`, `TO-ISO`, `FROM-ISO`, `TODAY` |
| `MAP` | `STD-MAP` | `PUT`, `GET`, `DEL`, `HAS`, `CLEAR`, `FIRST`/`NEXT` iteration: open addressing, any capacity |
| `SORT` | `STD-SORT` | sort any table of fixed-length records in place, up to 8 keys, ascending or descending |
| `JSON` | `STD-JSON` | `PARSE` (strict RFC 8259, `\uXXXX` and surrogate pairs to UTF-8), `GET` by path, `SIZE`, `STRINGIFY`, and `RESET`/`ADD`/`CLOSE` to build documents |
| `REGEX` | `STD-REGEX` | `FIND` with capture groups, `MATCH` the whole text, `COUNT`, `REPLACE` with `$1`..`$9`; classes, `\d \w \s`, anchors, alternation, greedy and lazy `* + ? {m,n}`, case-insensitive flag |

## Examples

**Split and join**

```cobol
           MOVE "SPLIT" TO STD-STR-OP
           MOVE "alpha,beta,,gamma" TO STD-STR-TEXT
           MOVE "," TO STD-STR-ARG
           CALL "STD-STR" USING STD-STR
      *>   STD-STR-PART-COUNT = 4, STD-STR-PART-TEXT(2) = "beta"
```

**Dates**

```cobol
           MOVE "ADD-MONTHS" TO STD-DATE-OP
           MOVE 20240131 TO STD-DATE-A
           MOVE 1 TO STD-DATE-N
           CALL "STD-DATE" USING STD-DATE
      *>   STD-DATE-RESULT = 20240229
```

**A hash map with 20,011 slots**

```cobol
       COPY MAP OF COBSTD REPLACING ==1009== BY ==20011==.
       ...
           MOVE "PUT" TO STD-MAP-OP
           MOVE CUST-ID TO STD-MAP-KEY
           MOVE CUST-NAME TO STD-MAP-VALUE
           CALL "STD-MAP" USING STD-MAP
```

`STD-MAP` and `STD-JSON` declare their tables with `OCCURS DEPENDING ON` the
capacity stored in your copy, so `REPLACING` the number is all it takes to
resize them.

**Sort employees by department, then highest pay**

```cobol
           MOVE 500 TO STD-SORT-COUNT
           MOVE FUNCTION LENGTH(EMP(1)) TO STD-SORT-RECLEN
           MOVE 2 TO STD-SORT-KEYS
           MOVE 21 TO STD-SORT-KEY-POS(1)
           MOVE 4  TO STD-SORT-KEY-LEN(1)
           MOVE "A" TO STD-SORT-KEY-DIR(1)
           MOVE 25 TO STD-SORT-KEY-POS(2)
           MOVE 9  TO STD-SORT-KEY-LEN(2)
           MOVE "D" TO STD-SORT-KEY-DIR(2)
           CALL "STD-SORT" USING STD-SORT EMPLOYEES
```

**Regular expressions**

```cobol
           MOVE "REPLACE" TO STD-REGEX-OP
           MOVE "(\w+)@([\w.]+)" TO STD-REGEX-PATTERN
           MOVE "write to grace@navy.mil today" TO STD-REGEX-TEXT
           MOVE "$1 at $2" TO STD-REGEX-WITH
           CALL "STD-REGEX" USING STD-REGEX
      *>   STD-REGEX-RESULT = "write to grace at navy.mil today"
```

`STD-REGEX` compiles the pattern to a Thompson NFA and matches it with a
backtracking stack, so it has leftmost-first semantics like Perl, Python and
Java. Its 64 test cases are generated with expected results from Python's
`re` module (`tests/gen_regex.py`). The last pattern stays compiled between
calls. It has no backreferences, lookaround or `\b`, and gives up with status
`"TL"` after 5,000,000 steps rather than hang on a pattern like `(a+)+b`.

**Build JSON**

```cobol
           MOVE "RESET" TO STD-JSON-OP     CALL "STD-JSON" USING STD-JSON
           MOVE "ADD" TO STD-JSON-OP
           MOVE "O" TO STD-JSON-TYPE       CALL "STD-JSON" USING STD-JSON
           MOVE "name" TO STD-JSON-KEY
           MOVE "S" TO STD-JSON-TYPE
           MOVE "cobstd" TO STD-JSON-VALUE CALL "STD-JSON" USING STD-JSON
           MOVE "STRINGIFY" TO STD-JSON-OP CALL "STD-JSON" USING STD-JSON
      *>   STD-JSON-TEXT(1:STD-JSON-TEXT-LEN) = {"name":"cobstd"}
```

JSON numbers keep their exact text in `STD-JSON-VALUE`, and `GET` also
converts them to `STD-JSON-NUMBER` (`S9(17)V9(9)`), exponents included. cobstd
does this itself because `NUMVAL-F` disagrees across compilers.

## Limits

Text inputs are up to 4,096 bytes (`STR`, `REGEX` text), 32,000 (`JSON`
text), 1,024 (a JSON string) and 256 (a regex pattern). JSON nests 100 deep. Map keys are 64 bytes and values 256.
Sort keys compare as bytes, which is right for `PIC X` and unsigned `PIC 9`.
Each operation reports `"OV"` in its `STATUS` when it hits a limit, rather
than truncating silently.

## Compilers

CI runs every test on GnuCOBOL 3.1 (Ubuntu 24.04), GnuCOBOL 3.2 and gcobol 16.2
(Ubuntu 26.10), with expected output checked byte for byte. Three gcobol notes:

- gcobol's `DISPLAY` treats `PIC X` as CP1252 and converts it, so UTF-8 text
  from `STD-JSON` prints double-encoded there, though the bytes are right.
  The JSON test prints non-ASCII bytes as `<xx>` for that reason.
- Ubuntu 26.04's gcobol 16 snapshot crashes on a reference modification
  whose offset contains a `FUNCTION` call (`X(FUNCTION MOD(N, 16) + 1:1)`).
  gcobol 16.2 is fixed; cobstd avoids the construct either way.
- In gcobol 16.2, once a program `CALL`s any subprogram, its floating
  currency pictures (`PIC $$$,$$9.99`) stop floating and print the `$`
  signs literally. Use `PIC ZZZ,ZZ9.99` and place the `$` yourself, as
  cobpkg's `examples/order-report` does.

cobol2rust, ferrobol and ourobol aren't in CI yet. cobstd is built from
`CALL`ed subprograms: cobol2rust has no `CALL` in its classic backend, `CALL`
is milestone 7 on ourobol's roadmap, and ferrobol hasn't been tried.

## Not yet

HTTP needs sockets, which standard COBOL doesn't have.

## Development

```sh
cobpkg test                 # GnuCOBOL
cobpkg test -c gcobol       # gcobol
```

Each `tests/NAME.cbl` is a program whose output must match `tests/NAME.out`.
Each `tests/NAME.cut` is a [cutlass](https://github.com/cobolverse/cutlass) suite
that unit-tests a module's own paragraphs; `cobpkg test` runs them with the
cutlass commit pinned in `cobpkg.toml`. `tests/regex.cbl` and `regex.out` are
generated: edit `tests/regex.tmpl` or `tests/gen_regex.py` and rerun it.
