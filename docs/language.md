# The COBOL jobol understands

jobol aims at the COBOL found in business programs of the 1980s and 90s (COBOL-85 plus the common Micro Focus / IBM extensions), not at the full 2014 standard. This page lists what compiles, how it behaves where that is not obvious, and what does not compile yet.

## Source format

- **Fixed format:** sequence area (columns 1–6), indicator (7: `*` and `/` comments, `D` debug lines skipped, `-` continuation of literals), code in 8–72. Text past column 72 is ignored with a warning, unless the file is card-style (sequence numbers in 1–6), where 73–80 is the identification area.
- **Free format:** `>>SOURCE FORMAT FREE`, or detected automatically; `*>` starts a comment in either format.
- **Detection:** a file is fixed format when every line has a valid indicator in column 7 and at least half have digits or spaces in columns 1–6 (the rest may hold change tags such as `R2`). The `format` switch (`-f format=fixed|free`) overrides it, for the whole program and its copybooks.
- **Tabs** stop every 8 columns, as in GnuCOBOL and most editors; `-f tab-width=n` (1–12) sets another width, for source written with other tab stops.
- **Case:** everything outside literals is uppercased, so `move a to b` works.
- **`COPY name|"file" [OF|IN library] [SUPPRESS] [REPLACING …]`:** with `==pseudo text==`, words, qualified or subscripted identifiers (`A OF B (1)`) and literals as operands, and `LEADING`/`TRAILING`. Pseudo-text matches word by word: a comma or semicolon followed by a space counts as a space, and text in debugging lines (`D` in column 7) takes part before those lines are dropped. Operands that start or end with a separator, like `:TAG:`, also match inside words (`:TAG:-NAME`). Nested COPY works; recursion is an error. Copybooks are searched in the including file's directory, then each `-I` directory, then `COBCPY`, trying the name as given and with `.cpy`, `.cbl`, `.cob` and `.dcl` (DB2's DCLGEN output), in either case. A literal name (`COPY 'NAME'`) is tried as written first, then the same way. `COPY name IN library` looks in the directories given for that library (`--copy-lib LIBRARY=dir`, or `:copy-libs {"LIBRARY" [dir]}` from Clojure), or else in a subdirectory `library` of the copybook directories.
- **`REPLACE … BY … .`**, `REPLACE OFF`, and the COBOL 2002 `REPLACE ALSO` / `REPLACE LAST OFF`. It runs after COPY, so it reaches into copybooks.
- **Errors and warnings** name the file and line where the text came from, including inside copybooks.

## Identification and environment

- `PROGRAM-ID. name.` (a word or a literal). `AUTHOR`, `DATE-WRITTEN` and the like are accepted and ignored.
- `SOURCE-COMPUTER` and `OBJECT-COMPUTER` are accepted and ignored, except `PROGRAM COLLATING SEQUENCE IS alphabet` in `OBJECT-COMPUTER`.
- **`SPECIAL-NAMES`:**
  - `DECIMAL-POINT IS COMMA` swaps the roles of `.` and `,` in numeric literals (`1,5`), in `PICTURE` strings, in editing and de-editing, and in `DISPLAY`.
  - `CURRENCY SIGN IS "x" [WITH PICTURE SYMBOL "y"]`: the currency string `x` is printed where the picture has `y` (or `x`, when there is no `PICTURE SYMBOL`).
  - `CLASS name IS "A" THRU "Z" "0" …` defines a class for class conditions (`IF X IS name`). Integers are ordinal positions (`1` is the first character, as in COBOL).
  - `ALPHABET name IS STANDARD-1 | STANDARD-2 | NATIVE | ASCII | EBCDIC | literals`, with `THRU` ranges and `ALSO` for equal weights. Characters the alphabet does not list come after the listed ones, in native order. An alphabet is used by `PROGRAM COLLATING SEQUENCE` (alphanumeric comparisons, and `LOW-VALUE`/`HIGH-VALUE`, which become the first and last characters of the sequence) and by `SORT`/`MERGE … COLLATING SEQUENCE IS name`.
  - `SYMBOLIC CHARACTERS name IS n …` names a character by its ordinal position. It can be used like a figurative constant in the `PROCEDURE DIVISION`, but not yet in `VALUE` clauses.
  - `C01 IS name` (`C01`–`C12`, `CSP`) for `WRITE … ADVANCING name`: every channel is taken as a new page.
  - Switches: `SWITCH-1 IS name ON STATUS IS cond-on OFF STATUS IS cond-off`, tested as conditions and changed with `SET name TO ON | OFF`. A switch that no `SET` has changed reads the system property of the same name (`-DSWITCH-1=ON`) or else the environment variable with `_` for `-` (`SWITCH_1=ON`); `ON`, `YES`, `TRUE` and `1` mean on.
  - `CRT STATUS` and `CURSOR` are accepted and ignored.
- `INPUT-OUTPUT SECTION` / `FILE-CONTROL`: see [Files](#files).

## Data

- **Levels** 01–49, 77, and 88 condition names (several values, `THRU` ranges, used with `IF name` and `SET name TO TRUE`).
- **`PICTURE`:** `X`, `A`, `9`, `S`, `V`, `P`, and numeric editing: `Z`, `*`, `$`, `,`, `.`, `+`, `-`, `CR`, `DB`, `B`, `0`, `/`, with floating `$$$` / `+++` / `---`.
  - **`P`** marks digit positions that are not stored: `99PPP` holds a multiple of 1000 in two bytes, and `PPP99` or `VPPP99` holds hundred-thousandths. Moved to an alphanumeric item, the trailing `P`s of `99PPP` become zeros. In an edited picture P positions are not printed (`ZZZPP` shows 98765 as `987`), and `PIC P` alone always holds zero.
  - A floating `$`, `+` or `-` string may go on past the decimal point (`+++.++`); those positions print digits. A picture may end in a period that is followed by the entry's own (`PIC 999..`).
  - **Alphanumeric editing:** `X`, `A` and `9` with `B`, `0` and `/` insertions (`XXBXX/XX`). A value moved in fills the `X`, `A` and `9` positions from the left, and the insertions are added.
- **`SIGN [IS] LEADING | TRAILING [SEPARATE [CHARACTER]]`** on a signed `DISPLAY` item, or on a group to apply to the items in it. Without `SEPARATE`, the sign is overpunched on the first or last digit; with it, it takes a byte of its own holding `+` or `-`.
- **`JUSTIFIED RIGHT`:** a value moved into the item is aligned to the right, losing its leftmost characters when too long. Not applied to reference-modified receivers.
- **`BLANK WHEN ZERO`** on numeric `DISPLAY` and numeric-edited items: storing zero fills the item with spaces.
- **`IS EXTERNAL`** on a 01 record in `WORKING-STORAGE`: every program in the run that declares a record by that name shares one copy of it, without passing it on `CALL`. It starts out as spaces; the record must have the same length everywhere.
- **`IS GLOBAL`** on a 01 record (or `FD file GLOBAL`): programs contained in this one can use it by name, at any depth, unless they declare the same name themselves.
- **`SYNCHRONIZED [LEFT | RIGHT]`** is accepted and has no effect: items are never aligned with slack bytes.
- **`VALUE`** (literals and figurative constants), **`REDEFINES`**, **`FILLER`**. As an extension, an alphanumeric literal is accepted as the `VALUE` of a numeric `DISPLAY` item and stored as characters (`PIC 999 VALUE "000"`); on packed or binary items it is an error.
- **Level 66 `RENAMES a [THRU b]`** after a record: another name for item `a` of that record (same type), or, with `THRU`, an alphanumeric group of the bytes from the start of `a` to the end of `b`. Neither may be in a table.
- **`OCCURS n [TIMES]`** (nested), **`OCCURS m TO n [TIMES] DEPENDING ON item`**, with **`ASCENDING | DESCENDING KEY IS name …`** (for `SEARCH ALL`) and **`INDEXED BY name …`**.
  - **Index names** hold an occurrence number (1 for the first entry) and start at 1. Use them as subscripts (`ITEM(IDX)`, `ITEM(IDX + 1)`), and change them with `SET`. `USAGE INDEX` declares an item that can hold one; on a group, it applies to every elementary item in it.
  - **`DEPENDING ON`:** storage is reserved for the maximum, and the current value of the item sets how many entries the table has *now*. Every group that contains the table has a variable length: `MOVE`, comparisons, `DISPLAY`, `FUNCTION LENGTH`, `WRITE` of a line-sequential record, `SEARCH`, and `fields` from Clojure/Java use the current length. A receiving group that contains its own `DEPENDING ON` item uses the maximum length, as the standard says, so a whole record can be moved in before its count is known. A count below 0 or above the maximum is a runtime error. The table must be the last item of its record, and cannot be inside another `OCCURS`. Subscripts are checked against the maximum, not the current count.
- **`USAGE`:**

  | Usage | Storage |
  |---|---|
  | `DISPLAY` (default) | One byte per digit; a negative sign is overpunched on the last digit (ASCII `p`–`y`) |
  | `COMP-3`, `PACKED-DECIMAL` | Two digits per byte, sign in the last nibble: `C` positive, `D` negative, `F` unsigned. `S9(5)V99` +123.45 is `00 12 34 5C` |
  | `COMP`, `COMP-4`, `BINARY` | Big-endian two's complement in 2, 4 or 8 bytes (up to 4, 9 or 18 digits); values are truncated to the PICTURE's digits |
  | `COMP-5` | Like `COMP`, but truncated only by the binary size (`S9(4) COMP-5` holds −32768…32767) |

  A `USAGE` on a group applies to all its items. `COMP-1` and `COMP-2` (floating point) are rejected. Text is stored as Latin-1 bytes.
- **Hexadecimal literals** (IBM): `X'00FF'` or `X"00FF"`, an alphanumeric literal of the characters with those codes, anywhere a literal can go.
- **Figurative constants:** `ZERO(S|ES)`, `SPACE(S)`, `HIGH-VALUE(S)`, `LOW-VALUE(S)`, `QUOTE(S)`, and `ALL "literal"`, which repeats the literal to fill the item in `VALUE` and `MOVE`, and to the length of the other operand in comparisons (`MOVE ALL "AB" TO X(5)` gives `ABABA`). `DISPLAY ALL "AB"` shows it once.
- **`RETURN-CODE`** exists in every program as `S9(4)` unless the program declares it.
- **`LENGTH OF item`** (IBM) is the number of bytes the item takes, like `FUNCTION LENGTH(item)`, and goes wherever a number can (`MOVE`, `COMPUTE`, `PERFORM … FROM`). In a program that has an item named `LENGTH`, `LENGTH OF G` keeps meaning that item.

## Procedure division

- **Structure:** paragraphs and sections, `DECLARATIVES`, `PROCEDURE DIVISION USING …`. Paragraph and section names may be all digits (`GO TO 3 4 5 DEPENDING ON N`), and a paragraph name may be qualified by its section (`PERFORM P OF S`, `GO TO P IN S`); unqualified, the one in the current section is used first.
- **Data movement:** `MOVE` (elementary and group, with COBOL truncation, padding and editing), `INITIALIZE [REPLACING ALPHABETIC | ALPHANUMERIC | NUMERIC | ALPHANUMERIC-EDITED | NUMERIC-EDITED [DATA] BY value …]` (numeric items become zero and the others spaces, through their editing pictures; with `REPLACING`, only items of the categories named change; `FILLER` and index items are left alone), `SET … TO TRUE`, `SET … TO value`, `SET index … UP BY | DOWN BY n`.
- **`CORRESPONDING`** (or `CORR`): `MOVE CORR a TO b`, `ADD CORR a TO b [ROUNDED]`, `SUBTRACT CORR a FROM b [ROUNDED]`, the last two with `ON SIZE ERROR`. Items of the two groups pair up when they have the same name and the same qualifiers below `a` and `b`; `FILLER` and items with `REDEFINES` or `OCCURS` are left out, with everything under them. `MOVE` takes pairs where at least one item is elementary, `ADD` and `SUBTRACT` pairs of elementary numeric items.
- **Tables:**
  - `SEARCH table [VARYING item] [AT END …] WHEN condition … [WHEN …] [END-SEARCH]`: a linear search from the current value of the table's first index (or the `VARYING` item, when that is one of the table's own indexes) to the end of the table. The first `WHEN` that is true runs, and the index is left pointing at the entry it matched. A `VARYING` item that is not one of the table's indexes is incremented in step.
  - `SEARCH ALL table [AT END …] WHEN key = value [AND key = value …] … [END-SEARCH]`: a binary search over the declared keys, in their declared order. A condition name with a single value on a key stands for `key = value` (`WHEN LAST-ONE (IDX)`). The table must be sorted on them; with duplicate keys, which of the equal entries is found is not defined (as in COBOL).
- **Arithmetic:** `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE` in all forms (`TO`, `FROM`, `BY`, `INTO`, `GIVING`, `REMAINDER`), `COMPUTE` with `+ - * / **` and parentheses, `ROUNDED`, `[ON] SIZE ERROR …` and `NOT [ON] SIZE ERROR …`. Arithmetic is exact decimal (`BigDecimal`); division keeps 34 significant digits.

  A size error is a result that, once rounded or truncated to the receiver's decimals, has more integer digits than the receiver, or a division by zero. With `ON SIZE ERROR`, a receiver whose result does not fit keeps its old value (the others in the same statement are still stored), and the phrase runs. Without it, the high-order digits are dropped, and dividing by zero is a runtime error. Numeric-edited receivers are checked against their digit positions.
- **Conditions:** comparisons (`=`, `<`, `>`, `<=`, `>=`, `NOT`, and the word forms `EQUAL TO`, `GREATER THAN` …), `AND`/`OR`/`NOT` with parentheses, condition names, class tests `IS [NOT] NUMERIC | ALPHABETIC | ALPHABETIC-UPPER | ALPHABETIC-LOWER | class-name`, sign tests `expression [IS] [NOT] POSITIVE | NEGATIVE | ZERO`. Alphanumeric comparisons pad the shorter side with spaces; an unsigned numeric `DISPLAY` item compared with a nonnumeric operand compares as the characters it holds (so a `BLANK WHEN ZERO` item holding zero equals spaces).

  Abbreviated combined relations leave out the subject, or the subject and the operator, which then come from the relation before: `A = 1 OR 5` is `A = 1 OR A = 5`, and `A > 1 AND < 9` is `A > 1 AND A < 9`. The operator may start with `IS` (`A > 1 AND IS NOT LESS THAN B`). A bare name there is a condition name if one exists by that name, and otherwise the object of an abbreviated relation (`A = B OR C` compares `A` with `C`).
- **Control:** `IF … [ELSE] … END-IF`, `EVALUATE … END-EVALUATE` (subjects joined by `ALSO`, each a value, a condition, `TRUE` or `FALSE`; objects `ANY`, `TRUE`, `FALSE`, a condition, or `[NOT] value [THRU value]`; several `WHEN`s per branch; `WHEN OTHER`), `PERFORM` (out of line, `THRU`, inline with `END-PERFORM`, `n TIMES`, `UNTIL`, `VARYING … FROM … BY … UNTIL` with any number of `AFTER … FROM … BY … UNTIL`, `WITH TEST AFTER`), `GO TO`, `GO TO p1 p2 … DEPENDING ON n` (goes to the n-th procedure; any other value of n carries on with the next statement), `EXIT`, `EXIT PERFORM`, `EXIT PARAGRAPH`, `CONTINUE`, `NEXT SENTENCE` (continue after the next period).

  Without their `END-` words, `IF`, `EVALUATE`, `SEARCH` and statements with `AT END`, `INVALID KEY`, `SIZE ERROR`, `OVERFLOW` or `EXCEPTION` phrases end at the period, or where the statement around them continues: at its `ELSE`, `WHEN` (not for `EVALUATE` and `SEARCH`, which have `WHEN`s of their own) or `END-` word. An `ELSE` belongs to the nearest `IF` that has none, so `IF A IF B X ELSE Y ELSE Z.` works as in COBOL-85.

  `PERFORM` follows real COBOL rules, which matter in old code: control falls through from one paragraph into the next; `PERFORM A THRU B` runs everything between them; a `GO TO` out of a performed range works. A range performed from inside itself runs as a nested `PERFORM`; one that never stops ends the run with a Java `StackOverflowError`.
- **Strings:** `STRING … DELIMITED BY SIZE|x … INTO … [WITH POINTER p] [ON OVERFLOW …] [NOT ON OVERFLOW …]`; `UNSTRING … [DELIMITED BY [ALL] x [OR [ALL] y …]] INTO r [DELIMITER IN d] [COUNT IN c] … [WITH POINTER p] [TALLYING IN t] [ON OVERFLOW …]`; `INSPECT … TALLYING | REPLACING | TALLYING … REPLACING | CONVERTING … TO …` with `CHARACTERS`, `ALL`, `LEADING`, `FIRST` and `BEFORE`/`AFTER INITIAL`.

  INSPECT makes one left-to-right scan in which, at each position, the first clause that matches wins. So in `TALLYING A FOR ALL "X" B FOR CHARACTERS`, characters counted for `A` are not also counted for `B`.
- **Intrinsic functions:** they work anywhere an operand does, including with reference modification: `FUNCTION CURRENT-DATE(1:8)`.
  - Text: `LENGTH`, `UPPER-CASE`, `LOWER-CASE`, `TRIM [LEADING|TRAILING]`, `REVERSE`, `CONCATENATE`, `NUMVAL`, `NUMVAL-C`, `ORD`, `CHAR`. `ORD` and `CHAR` use COBOL's 1-based ordinals (`ORD("A")` is 66).
  - Arithmetic: `INTEGER`, `INTEGER-PART`, `ABS`, `MOD`, `REM`, `SQRT`, `FACTORIAL`, `RANDOM` (`RANDOM(seed)` starts a new sequence, `RANDOM` continues it).
  - Lists: `MAX`, `MIN`, `ORD-MAX`, `ORD-MIN` (also on alphanumeric arguments, compared in native order), `SUM`, `MEAN`, `MEDIAN`, `MIDRANGE`, `RANGE`, `VARIANCE`, `STANDARD-DEVIATION`. An argument with `ALL` subscripts, `X(ALL)` or `CELL(ALL, 2)`, stands for every element of the table; `ALL` is not allowed over an `OCCURS DEPENDING ON` table yet.
  - Trigonometric and logarithmic: `SIN`, `COS`, `TAN`, `ASIN`, `ACOS`, `ATAN`, `LOG`, `LOG10`, computed in double precision. An argument outside the domain (`LOG(0)`) gives 0.
  - Financial: `ANNUITY`, `PRESENT-VALUE`.
  - Dates: `CURRENT-DATE`, `WHEN-COMPILED`, `DATE-OF-INTEGER`, `DAY-OF-INTEGER`, `INTEGER-OF-DATE`, `INTEGER-OF-DAY` (day 1 is 1601-01-01; an invalid date gives 0).
  - Arguments are separated by spaces or commas. A `+` or `-` between arguments must be followed by a space to be an operator: `MOD(-11, -5)` has two arguments, and so has `MOD(A - 5, 3)`.
- **References:** qualification (`NAME OF CUSTOMER`), subscripts that are expressions, reference modification `X(start:length)`. Subscripts and reference modification are bounds-checked at run time.

## Programs and CALL

- A source file can hold several programs, each ending with `END PROGRAM name.` A program that starts before the one above it has ended is contained (nested) in it, and sees its `GLOBAL` items, files and `USE GLOBAL` declaratives. Contained programs are otherwise ordinary programs: any program can `CALL` them, with or without `COMMON`.
- **`PROGRAM-ID. name IS INITIAL [PROGRAM]`:** each `CALL` finds the program in its initial state, with its files closed.
- `CALL "NAME" | CALL identifier [USING [BY REFERENCE | BY CONTENT | BY VALUE] arg …] [ON EXCEPTION …] [NOT ON EXCEPTION …] [END-CALL]`.
  - `BY REFERENCE` (the default) lets the called program change the caller's item; `BY CONTENT` passes a copy. `BY VALUE` is treated like `BY CONTENT`.
  - `ON EXCEPTION` runs when the program cannot be found; without it, that is a runtime error.
  - After the call, `RETURN-CODE` holds the called program's `RETURN-CODE`.
- The called program declares `LINKAGE SECTION` items and `PROCEDURE DIVISION USING` them; they are laid over the caller's storage, so their layouts must match (share a copybook).
- `GOBACK` and `EXIT PROGRAM` return to the caller; `STOP RUN` ends the whole run, closing files on the way out.
- A called program keeps its `WORKING-STORAGE` between calls; `CANCEL "NAME"` resets it.
- How programs are found by name is described in [interop.md](interop.md#how-call-finds-programs).

## Files

- **`SELECT [OPTIONAL] file ASSIGN TO`** a literal path, a data item holding the path, or an external name looked up as environment variable `DD_name`, `dd_name` or `name`.
- **`ORGANIZATION`:** `LINE SEQUENTIAL` (text lines), `[RECORD] SEQUENTIAL` (fixed-length records), `RELATIVE`, `INDEXED`. **`ACCESS MODE`:** `SEQUENTIAL`, `RANDOM`, `DYNAMIC`. **Keys:** `RECORD KEY`, `ALTERNATE RECORD KEY [WITH DUPLICATES]`, `RELATIVE KEY`. **`FILE STATUS`**.
- **`FD`** with several record descriptions (they share one record area).
- **`FD file IS EXTERNAL`:** every program in the run that declares the file shares it: one open file, one position, one record area. The run's end closes it.
- **`LINAGE IS n [LINES] [WITH FOOTING AT f] [LINES AT TOP t] [LINES AT BOTTOM b]`**, with integers or data items (read again at `OPEN` and for each new page). `LINAGE-COUNTER` (or `LINAGE-COUNTER OF file`) is the line within the page body; `WRITE … [NOT] AT END-OF-PAGE | EOP` runs when a write reaches the footing area or overflows the page. On a `LINE SEQUENTIAL` file the top, bottom and skipped lines are written as blank lines; a record file only keeps the counter.
- **`I-O-CONTROL. SAME RECORD AREA FOR file file …`:** the files' records (`FD` or `SD`) share one record area, so a record read from one is in the other's record too.
- Accepted with no effect: `RESERVE n AREAS`, `PADDING CHARACTER`, `RECORD DELIMITER`, `CODE-SET` (data is always ASCII), `OPEN … REVERSED | WITH NO REWIND`, `SAME [SORT | SORT-MERGE] AREA`, `MULTIPLE FILE TAPE`, `RERUN`.
- **`RECORD IS VARYING [IN SIZE] [[FROM] min] [TO max] [CHARACTERS] [DEPENDING ON item]`** (or `RECORD CONTAINS min TO max`): each record keeps its own length. `WRITE` and `REWRITE` use the `DEPENDING ON` item's value as the length, or else the size of the record description named; `READ` sets the `DEPENDING ON` item to the length of the record read. A length outside `min`…`max` is status `44`, and a sequential `REWRITE` must keep the length. Such a file stores a 4-byte length before each record, so it cannot be read as a plain fixed-length file.
- **Statements:** `OPEN INPUT | OUTPUT | EXTEND | I-O`, `READ [NEXT] [INTO] [KEY IS]`, `WRITE [FROM] [BEFORE|AFTER ADVANCING n LINES | PAGE]`, `REWRITE`, `DELETE`, `START KEY [IS] = | > | >= | NOT <`, `CLOSE [WITH LOCK | REEL | UNIT | WITH NO REWIND]`, with `AT END` / `INVALID KEY` and their `NOT` forms.
- **`START` on an indexed file** names the record key, an alternate key, or any item that begins where one of them begins and is not longer, such as its first field. Then only that many leading bytes of the key are compared (a partial key): `MOVE "B" TO K1 START F KEY = K1` finds the first key starting with `B`.
- **Errors:** every operation sets the standard two-digit status (`00`, `10`, `22`, `23`, `35` …). `CLOSE REEL | UNIT` leaves the file open with status `07` (no file is on reels), `CLOSE WITH NO REWIND` closes it with `07`, and a file closed `WITH LOCK` cannot be opened again in the run (`38`). If a statement has no `AT END`/`INVALID KEY` for it, an applicable `USE [GLOBAL] AFTER ERROR PROCEDURE ON file | INPUT | OUTPUT | I-O | EXTEND` declarative runs (in a contained program without one of its own, a containing program's `USE GLOBAL`); if there is none and no `FILE STATUS` either, the run stops with an error.
- **Sorting:** `SD` files; `SORT file ON ASCENDING|DESCENDING KEY … [WITH DUPLICATES IN ORDER] USING … | INPUT PROCEDURE … GIVING … | OUTPUT PROCEDURE …`; `MERGE` (it merges the `USING` files as they are, taking each to be in key order already; on equal keys the earlier file's record comes first); `RELEASE [FROM]`; `RETURN [INTO] AT END`. Numeric keys compare by value, others byte by byte; equal keys keep their input order.
- Relative and indexed files use jobol's own on-disk format (fixed slots); they are not compatible with files written by other COBOL systems.

## Terminal I/O

- `DISPLAY item … [UPON name] [WITH NO ADVANCING]`, `ACCEPT item [FROM device]`, where the device is a mnemonic name of `SPECIAL-NAMES`, `SYSIN` or `CONSOLE`. `ACCEPT` reads one line; an item longer than an 80-column record takes the records that follow while each one read is a full 80 columns (input from cards or a file), so a short typed answer never waits for more. How the input goes into a numeric item is the `accept` switch (see [Compiler switches](#compiler-switches)).
- `ACCEPT item FROM DATE [YYYYMMDD] | DAY [YYYYDDD] | DAY-OF-WEEK | TIME`: `YYMMDD`, `YYDDD`, 1 (Monday) to 7, `HHMMSShh`.
- `DISPLAY item … AT LLCC | AT LLLCCC | [AT] LINE n COL[UMN] m [attributes]`, several positioned groups per statement, and `ACCEPT item AT … [attributes]`.
- Attributes: `BLANK SCREEN`, `BLANK LINE`, `ERASE [EOL | EOS]`, `HIGHLIGHT`, `LOWLIGHT`, `REVERSE-VIDEO`, `BLINK`, `UNDERLINE`, `BELL`, `FOREGROUND-COLOR n`, `BACKGROUND-COLOR n` (0–7, COBOL numbering); for input `UPDATE` (show and keep the current value), `SECURE` (echo `*`), `PROMPT [char]`, `AUTO` (move on when the field is full).
- Where the screen goes (a terminal, plain lines, a virtual screen) is chosen at run time: see [interop.md](interop.md#consoles-and-screens).

## Embedded SQL

`EXEC SQL … END-EXEC` runs SQL over JDBC, against any database with a JDBC driver. How a program finds its database, and how to put the driver on the classpath, is in [interop.md](interop.md#databases-exec-sql).

- **Statements:** any statement that changes data or the schema (`INSERT`, `UPDATE`, `DELETE`, `MERGE`, `CREATE …`), and `SELECT … INTO :a, :b …`, which must find exactly one row. The SQL text goes to the database as written, with `?` for each host variable, so it is the database's dialect.
- **Host variables:** `:NAME`, also qualified (`:GROUP.NAME` is `NAME OF GROUP`). A group is a host structure that stands for its elementary items in order (`INSERT … VALUES (:CUST-REC)`, `SELECT … INTO :CUST-REC`), except a group of two level-49 items (a binary length and the text), which is a `VARCHAR`. Numeric items are sent and read as decimals, everything else as text with its trailing spaces. Values read go into the host variables by `MOVE` rules.
- **Indicators:** `:VAR:IND` or `:VAR INDICATOR :IND`. Reading a NULL sets the indicator to -1 and leaves the variable as it was; otherwise it is set to 0. On input, a negative indicator sends NULL.
- **`EXEC SQL INCLUDE SQLCA END-EXEC`** defines DB2's `SQLCA`; `INCLUDE name` brings in a member like `COPY name`. After each statement jobol sets `SQLCODE`, `SQLSTATE`, `SQLERRML`/`SQLERRMC` (the message, cut to 70 characters), `SQLERRD(3)` (rows changed or found) and `SQLWARN0`, whichever of them the program has.
- **`SQLCODE`:** 0, or 100 when `SELECT INTO` finds no row and when `UPDATE`, `DELETE`, `INSERT … SELECT` or `MERGE` changes none. A DB2 driver's own SQLCODE is kept. For other databases jobol gives DB2's codes for the conditions programs usually test: -803 (duplicate key), -811 (`SELECT INTO` found more than one row), -305 (NULL with no indicator), -530, -407, -404, -406, -911, -204, -206, -104, -900 (no connection); anything else is -1. `SQLSTATE` is always the driver's.
- **Cursors:** `DECLARE name [SCROLL] CURSOR [WITH HOLD] FOR select`, in the `DATA DIVISION` or among the statements (it is a declaration: where it is does not matter, and it runs nothing). `OPEN name` runs the query with the host variables' values at that moment. `FETCH [NEXT] [FROM] name INTO :a, :b …` reads the next row, with `SQLCODE` 100 after the last; a `SCROLL` cursor can also `FETCH PRIOR | FIRST | LAST | CURRENT | ABSOLUTE n | RELATIVE n` (`n` a number or a host variable). `CLOSE name`. Opening an open cursor is -502; fetching from or closing one that is not open is -501. `COMMIT` closes the cursors not declared `WITH HOLD`; `ROLLBACK` and the end of the run close them all. Cursor names belong to their program.
- **Positioned `UPDATE table SET … WHERE CURRENT OF cursor` and `DELETE FROM table WHERE CURRENT OF cursor`** change the row the cursor last fetched; after a `DELETE` the cursor is on no row until the next `FETCH`. -507 when the cursor is not open, -508 when it is on no row. How it is done depends on the driver:
  - When the driver supports positioned statements (`DatabaseMetaData.supportsPositionedUpdate`/`Delete`: DB2, Derby, …), the statement goes to the database as written, for the cursor's name. The database's own rules apply: DB2 and Derby want `FOR UPDATE OF` listing the columns you change, and a cursor with `ORDER BY` cannot be updated.
  - Otherwise (H2, PostgreSQL, MySQL, …) jobol adds the table's primary key (or, without one, its smallest unique index) to the cursor's `SELECT`, out of the program's sight, and changes `WHERE CURRENT OF c` to `WHERE key = ` the fetched row's key. The `SET` can be anything the database accepts, and the columns need not be in the cursor's select list. A table with neither key nor unique index gets -510, and so does a cursor whose query is not a plain `SELECT` (`SELECT DISTINCT`, `WITH`, `VALUES`). If the row was deleted since the `FETCH`, or an earlier positioned `UPDATE` changed its key, the statement gets -508.
- **`WHENEVER SQLERROR | SQLWARNING | NOT FOUND CONTINUE | GO TO paragraph`** applies to the statements after it in the source text, whatever order they run in, as DB2's precompiler does.
- **`COMMIT [WORK]`, `ROLLBACK [WORK]`.** A run commits when it ends normally (`STOP RUN`, or the main program ending) and rolls back when it fails.
- `BEGIN`/`END DECLARE SECTION` and `DECLARE … TABLE` are accepted with no effect.
- **Not yet:** `CONNECT`, dynamic SQL (`PREPARE`, `EXECUTE`, `SQLDA`, cursors over prepared statements), multi-row `FETCH`, host variables in tables (`OCCURS`) and indicator arrays for host structures. jobol says so when a program uses them.

## Compiler switches

Some behaviour differs between COBOL compilers. A switch chooses one; the default is listed first. Set them with `-f name=value` on the command line, or `:options {:name :value}` from Clojure (see [interop.md](interop.md)).

| Switch | Values | What it changes |
|---|---|---|
| `format` | `auto`, `fixed`, `free` | The source format, for the program and its copybooks; `auto` detects it (see [Source format](#source-format)). IBM source is always fixed. |
| `tab-width` | `8`, or 1–12 | Columns between tab stops in source and copybooks (GnuCOBOL's `-ftab-width`). |
| `accept` | `truncate-move` (GnuCOBOL), `characters` (IBM) | `ACCEPT` into a numeric `DISPLAY` item. `truncate-move` cuts the input to the item's size, keeping the left part, then moves it as a number: `42` into `9(5)` is `00042`, and `0123456789` into `9(9)` is `012345678`. `characters` stores the characters left-justified with no conversion, as IBM Enterprise COBOL and a strict reading of COBOL-85 do: `42` into `9(5)` is `42   `, which is not valid numeric data. |

Candidates for further switches (not implemented):

- **Invalid numeric `DISPLAY` data**, as left by `accept=characters` or a `REDEFINES`. jobol reads any byte that is not a digit as `0`, so `42   ` in a `9(5)` item is 42000 in `DISPLAY`, arithmetic and comparisons. IBM shows the bytes as they are in `DISPLAY` and stops with a data exception (S0C7) in arithmetic; its options for invalid zoned data change some of this. A switch could choose between reading it as zeros, raising an error, or IBM's behaviour.
- **Dialect presets** (`-f dialect=ibm`) that set several switches at once, as GnuCOBOL's `-std` configurations do.

## Not supported yet

| Missing | Notes |
|---|---|
| `OCCURS DEPENDING ON` that is not last in its record, or inside another `OCCURS` | IBM's "complex ODO" |
| Variable-length records without `RECORD IS VARYING` or `RECORD CONTAINS n TO m` | A record shorter than the file's largest is written at the full length |
| `ENTRY` | |
| `SCREEN SECTION`, function keys, `CRT STATUS` | Only the positional `DISPLAY`/`ACCEPT … AT` forms |
| `RECURSIVE` programs, `LOCAL-STORAGE` | `LOCAL-STORAGE` is treated as `WORKING-STORAGE`; a program must not CALL itself |
| `COMP-1`, `COMP-2` | Floating point |
| `EXEC SQL CONNECT` and dynamic SQL | See [Embedded SQL](#embedded-sql) |
| `EXEC CICS`, `EXEC DLI` | Transaction-monitor code needs a different approach entirely |
| Report Writer (`RD`, `GENERATE`) | |
| Pointers, `ADDRESS OF`, `SET ADDRESS` | |
| EBCDIC | Data is Latin-1/ASCII; packed and binary numbers from a mainframe are read correctly, text is not |
| Compatibility with other compilers' indexed-file formats | |
