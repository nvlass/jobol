# Changelog

## Unreleased

Towards IBM Enterprise COBOL, from a survey of real IBM code (AWS CardDemo, IBM's samples, the Open Mainframe Project course):

- **Hexadecimal literals** `X'…'` and `X"…"`.
- **`LENGTH OF item`**, IBM's length special register.
- **Source:** tabs stop every 8 columns, or as the new `tab-width` switch says; fixed format is detected when half the lines (not 90%) have digits or spaces in columns 1–6, so change tags like `R2` no longer make a file free format; the new `format=auto|fixed|free` switch overrides the detection.
- **Copybooks:** a literal name (`COPY 'NAME'`) gets the copybook extensions; `.dcl` members (DB2's DCLGEN) are found; `--copy-lib NAME=dir` (or `:copy-libs`) maps `COPY … IN NAME` to directories.

## 0.2.0

Embedded SQL: COBOL programs with `EXEC SQL` run against any database with a JDBC driver.

- **Embedded SQL:** `EXEC SQL … END-EXEC` over JDBC, for any database with a driver. `SELECT … INTO`, `INSERT`, `UPDATE`, `DELETE` and other statements; host variables, host structures, `VARCHAR` groups and indicator variables; `INCLUDE SQLCA` (DB2's layout) and `INCLUDE member`; `SQLCODE` with DB2's codes for the common conditions, `SQLSTATE`, `SQLERRD(3)`; `WHENEVER`; `COMMIT` and `ROLLBACK`, with a commit when a run ends and a rollback when it fails. The database comes from `--sql-url`, `JOBOL_SQL_URL`, or a `Connection` or `DataSource` given through `jobol.rt.Sql`. See [docs/language.md](https://github.com/nvlass/jobol/blob/main/docs/language.md#embedded-sql) and [docs/interop.md](https://github.com/nvlass/jobol/blob/main/docs/interop.md#databases-exec-sql).
- **SQL cursors:** `DECLARE … CURSOR [WITH HOLD]` (in the `DATA DIVISION` or the procedure), `OPEN`, `FETCH … INTO` and `CLOSE`; `SCROLL` cursors with `FETCH PRIOR | FIRST | LAST | CURRENT | ABSOLUTE | RELATIVE`. `COMMIT` closes the cursors not held; -501 and -502 for cursors not open or already open.
- **Positioned `UPDATE`/`DELETE … WHERE CURRENT OF`:** as written when the driver supports positioned statements (DB2, Derby), otherwise by the table's primary key or unique index, which jobol adds to the cursor's query. -507, -508 and -510.
- **Drivers and other jars:** `JOBOL_CLASSPATH` adds jars to the launcher's classpath, and `compile --jar … --with lib.jar` bundles a jar's classes into the program's jar.
- **Build:** the release workflow uses the current major versions of its GitHub Actions. The tests use an in-memory H2 database, and Derby for drivers with positioned statements.

## 0.1.0

The first release. Since 0.1.0-rc1, jobol has been measured against the NIST COBOL-85 suite and grown to pass it; the changes below are the ones a program would notice.

- **NIST COBOL-85 suite:** `clojure -M:nist` downloads, extracts and runs it, and reports per module and against a saved baseline. See [docs/internals.md](https://github.com/nvlass/jobol/blob/main/docs/internals.md#the-nist-test-suite). In the eight modules it runs (nucleus, sequential, relative and indexed files, sort/merge, COPY/REPLACE, CALL, intrinsic functions), all 406 programs compile, 344 pass, and no test fails; the rest are subprograms, or programs with no tests to pass.
- **Big programs:** the parser works through long data and procedure divisions in chunks of a few dozen lines, so its memory no longer grows with the program. A 24,000-line program parses in a 512 MB heap, where a 12,000-line one used to run out of 2 GB; parsing is also about twice as fast.
- **Nested programs:** a program that starts before the one above it has its `END PROGRAM` is contained in it. `GLOBAL` data and files are shared with contained programs, and an I/O error in one runs a containing program's `USE GLOBAL` declarative. `IS INITIAL` resets a program on every `CALL`; `FD … IS EXTERNAL` shares a file and its record across the run.
- **`SPECIAL-NAMES`:** `DECIMAL-POINT IS COMMA`; `CURRENCY SIGN [WITH PICTURE SYMBOL]`; `CLASS` conditions; `ALPHABET` with `PROGRAM COLLATING SEQUENCE` and `SORT`/`MERGE … COLLATING SEQUENCE`; `SYMBOLIC CHARACTERS`; `C01`–`C12`/`CSP` for `WRITE … ADVANCING`; switches with `ON`/`OFF STATUS` and `SET switch TO ON | OFF` (an unset switch reads a system property or environment variable).
- **Intrinsic functions:** all of COBOL-85's: the statistical ones (`MEAN`, `MEDIAN`, `VARIANCE`, `STANDARD-DEVIATION`, `ORD-MAX` …) with `ALL` subscripts (`MAX(T(ALL))`), the trigonometric and logarithmic ones, `FACTORIAL`, `ANNUITY`, `PRESENT-VALUE`, the integer-date conversions, `RANDOM` and `WHEN-COMPILED`.
- **Statements:** `ALTER`; `GO TO` with no name; `STOP "literal"`; `ACCEPT FROM DATE | DAY | DAY-OF-WEEK | TIME` and from `SYSIN`, `CONSOLE` or a mnemonic name; `INITIALIZE … REPLACING`; sign conditions (`IS [NOT] POSITIVE | NEGATIVE | ZERO`); paragraph names qualified by section (`PERFORM P OF S`); a condition name on a key in `SEARCH ALL`; all-digit paragraph and section names.
- **Files:** `RECORD IS VARYING … DEPENDING ON` (each record keeps its length); `START … KEY IS`, also on a partial key (an item that begins where a key begins); `MERGE` merges its input files as they are (it used to sort all their records together); `I-O-CONTROL. SAME RECORD AREA`; `RECORD CONTAINS n TO m`; the obsolete `FD … VALUE OF`. File statuses: `23` for a keyed `READ` of a missing `OPTIONAL` file, `21` for a sequential indexed `WRITE` out of key order, `14` for a relative `READ` past what the `RELATIVE KEY` can hold, `44` for a `REWRITE` that changes a fixed record's length.
- **`COPY` and `REPLACE`:** `REPLACING` operands may be qualified, subscripted or decimal; pseudo-text matches across debugging lines; commas and semicolons separate like spaces. Columns 1–6 may hold any characters, and a literal closed in column 72 and continued with a quote holds a doubled quote.
- **Compiler switches:** `-f name=value` on the command line or `:options` from Clojure, starting with `accept=truncate-move | characters` (GnuCOBOL's or IBM's `ACCEPT` into a numeric item).
- **Language:** `ON SIZE ERROR` / `NOT ON SIZE ERROR` on `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE` and `COMPUTE`; `NEXT SENTENCE`; `ALL "literal"`; abbreviated combined relations (`A = 1 OR 2`, `A > 1 AND < 9`); `EVALUATE` and `SEARCH` ended by a period; an `IF … ELSE` or a statement with handler phrases (`AT END`, `INVALID KEY` …) and no `END-` word may also end at an outer `ELSE` or `WHEN`.
- **No size limit on paragraphs:** each paragraph is its own JVM method, and one that would pass the 64 KB method limit is split between sentences. `PERFORM` now uses the Java stack instead of a fixed 4096-entry one.
- **Data clauses:** `SIGN LEADING | TRAILING [SEPARATE]`, `JUSTIFIED RIGHT`, `BLANK WHEN ZERO`, `SYNCHRONIZED` (accepted, no effect), `P` scaling positions in a `PICTURE`, and alphanumeric-edited pictures (`XXBXX/XX`).
- **`PERFORM … VARYING … AFTER`**, any number of levels, with `TEST BEFORE` or `TEST AFTER`.
- **File clauses:** `LINAGE` with `FOOTING`, `TOP`, `BOTTOM`, `LINAGE-COUNTER` and `WRITE … AT END-OF-PAGE`; `CLOSE … WITH LOCK` (status `38` on a later `OPEN`); `CLOSE REEL | UNIT | WITH NO REWIND` (status `07`). `RESERVE`, `PADDING CHARACTER`, `RECORD DELIMITER`, `CODE-SET` and `OPEN … REVERSED | NO REWIND` are accepted with no effect.
- **`GO TO … DEPENDING ON`** and **`CORRESPONDING`** (`MOVE`, `ADD`, `SUBTRACT`).
- **`EVALUATE … ALSO`** with `ANY`, `TRUE`/`FALSE` and condition subjects and objects, and `NOT` ranges; **level 66 `RENAMES … [THRU …]`**.
- **`IS EXTERNAL`** records in `WORKING-STORAGE`, shared by name between the programs of a run.
- **Parse errors** name the word that could not be parsed, list what would have been accepted there in plain words, and say when a construct is not supported yet (`JUSTIFIED is not supported yet`).
- **Fixed:** an arithmetic statement with several receivers computes its result once, so a receiver that is also an operand (`DIVIDE 2 INTO A GIVING B A C`) no longer changes the result for the ones after it. `ROUNDED` works for numeric-edited receivers. A floating `$`, `+` or `-` goes right next to the first digit when a comma or `B` follows the floating string (`$$$,999.99` edits 987.65 as `   $987.65`). An alphanumeric value moved to a numeric-edited item is edited. `STRING` sends a numeric item's stored characters, sign included, and so does a `MOVE` of a numeric item to a group.
- **Fixed:** a literal continued over more than one continuation line got a line break in it and lost the spaces up to column 72.
- **Fixed:** a group moves to a numeric or edited item as plain characters, without conversion. Insertion characters (`B`, `0`, `/`) inside a zero-suppressed field take the fill character. `REMAINDER` uses the truncated quotient even when the quotient is `ROUNDED`. `INSPECT` on a signed `DISPLAY` item sees its digits and keeps its sign. Function arguments: `F(FUNCTION G(X))`, `MOD(-11, -5)` and `MAX(A * B, (C + 1) / 2)` parse as intended. `E(+3 +2)` is two subscripts. A group with `USAGE INDEX` passes it to its items. `PIC P` and `P` in edited pictures scale the value. A `BLANK WHEN ZERO` item compares as the characters it holds.

## 0.1.0-rc1

First release candidate.

- **Compiler:** COBOL source to JVM classes. Fixed and free format, `COPY … REPLACING`, `REPLACE`. Data with `PIC` editing, `OCCURS` (with `DEPENDING ON`, keys and index names), `REDEFINES`, and `DISPLAY`, `COMP-3` and binary usages in their real byte layouts. Arithmetic, `IF`/`EVALUATE`, every `PERFORM` form, `SEARCH`/`SEARCH ALL`, `STRING`/`UNSTRING`/`INSPECT`, intrinsic functions. `CALL … USING` with `LINKAGE SECTION`. Sequential, relative and indexed files, `SORT`/`MERGE`, `DECLARATIVES`. `DISPLAY`/`ACCEPT … AT` screen I/O. See [docs/language.md](https://github.com/nvlass/jobol/blob/main/docs/language.md).
- **CLI:** `jobol run | compile | parse | ast | expand | version`; `compile --jar` writes a runnable jar with the program, the programs it CALLs and the runtime.
- **Clojure and Java API:** load programs, set and read fields by name, check input against field definitions, independent copies for concurrent use, virtual screens. See [docs/interop.md](https://github.com/nvlass/jobol/blob/main/docs/interop.md).
- **Downloads:** `jobol-VERSION.tar.gz` / `.zip` (launcher and compiler, needs Java 17+), `jobol-VERSION.jar` (the compiler alone), `jobol-rt-VERSION.jar` (the runtime that compiled programs need, no dependencies).
