# Changelog

## Unreleased

- **NIST COBOL-85 suite:** `clojure -M:nist` downloads, extracts and runs it, and reports per module and against a saved baseline. See [docs/internals.md](https://github.com/nvlass/jobol/blob/main/docs/internals.md#the-nist-test-suite).
- **Language:** `ON SIZE ERROR` / `NOT ON SIZE ERROR` on `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE` and `COMPUTE`; `NEXT SENTENCE`; `ALL "literal"`; abbreviated combined relations (`A = 1 OR 2`, `A > 1 AND < 9`); `EVALUATE` and `SEARCH` ended by a period; an `IF … ELSE` or a statement with handler phrases (`AT END`, `INVALID KEY` …) and no `END-` word may also end at an outer `ELSE` or `WHEN`.
- **No size limit on paragraphs:** each paragraph is its own JVM method, and one that would pass the 64 KB method limit is split between sentences. `PERFORM` now uses the Java stack instead of a fixed 4096-entry one.
- **Data clauses:** `SIGN LEADING | TRAILING [SEPARATE]`, `JUSTIFIED RIGHT`, `BLANK WHEN ZERO`, `SYNCHRONIZED` (accepted, no effect), `P` scaling positions in a `PICTURE`, and alphanumeric-edited pictures (`XXBXX/XX`).
- **Files:** `RECORD IS VARYING … DEPENDING ON` (each record keeps its length), `START … KEY IS`, and `START` on a partial key (an item that begins where a key begins).
- **`PERFORM … VARYING … AFTER`**, any number of levels, with `TEST BEFORE` or `TEST AFTER`.
- **File clauses:** `LINAGE` with `FOOTING`, `TOP`, `BOTTOM`, `LINAGE-COUNTER` and `WRITE … AT END-OF-PAGE`; `CLOSE … WITH LOCK` (status `38` on a later `OPEN`); `CLOSE REEL | UNIT | WITH NO REWIND` (status `07`). `RESERVE`, `PADDING CHARACTER`, `RECORD DELIMITER`, `CODE-SET` and `OPEN … REVERSED | NO REWIND` are accepted with no effect.
- **`GO TO … DEPENDING ON`** and **`CORRESPONDING`** (`MOVE`, `ADD`, `SUBTRACT`).
- **`EVALUATE … ALSO`** with `ANY`, `TRUE`/`FALSE` and condition subjects and objects, and `NOT` ranges; **level 66 `RENAMES … [THRU …]`**.
- **`IS EXTERNAL`** records in `WORKING-STORAGE`, shared by name between the programs of a run.
- **Big programs:** the parser works through long data and procedure divisions in chunks of a few dozen lines, so its memory no longer grows with the program. A 24,000-line program parses in a 512 MB heap, where a 12,000-line one used to run out of 2 GB; parsing is also about twice as fast.
- **Parse errors** name the word that could not be parsed, list what would have been accepted there in plain words, and say when a construct is not supported yet (`JUSTIFIED is not supported yet`).
- **Fixed:** an arithmetic statement with several receivers computes its result once, so a receiver that is also an operand (`DIVIDE 2 INTO A GIVING B A C`) no longer changes the result for the ones after it. `ROUNDED` works for numeric-edited receivers. A floating `$`, `+` or `-` goes right next to the first digit when a comma or `B` follows the floating string (`$$$,999.99` edits 987.65 as `   $987.65`). An alphanumeric value moved to a numeric-edited item is edited. `STRING` sends a numeric item's stored characters, sign included, and so does a `MOVE` of a numeric item to a group.
- **Fixed:** a literal continued over more than one continuation line got a line break in it and lost the spaces up to column 72.

## 0.1.0-rc1

First release candidate.

- **Compiler:** COBOL source to JVM classes. Fixed and free format, `COPY … REPLACING`, `REPLACE`. Data with `PIC` editing, `OCCURS` (with `DEPENDING ON`, keys and index names), `REDEFINES`, and `DISPLAY`, `COMP-3` and binary usages in their real byte layouts. Arithmetic, `IF`/`EVALUATE`, every `PERFORM` form, `SEARCH`/`SEARCH ALL`, `STRING`/`UNSTRING`/`INSPECT`, intrinsic functions. `CALL … USING` with `LINKAGE SECTION`. Sequential, relative and indexed files, `SORT`/`MERGE`, `DECLARATIVES`. `DISPLAY`/`ACCEPT … AT` screen I/O. See [docs/language.md](https://github.com/nvlass/jobol/blob/main/docs/language.md).
- **CLI:** `jobol run | compile | parse | ast | expand | version`; `compile --jar` writes a runnable jar with the program, the programs it CALLs and the runtime.
- **Clojure and Java API:** load programs, set and read fields by name, check input against field definitions, independent copies for concurrent use, virtual screens. See [docs/interop.md](https://github.com/nvlass/jobol/blob/main/docs/interop.md).
- **Downloads:** `jobol-VERSION.tar.gz` / `.zip` (launcher and compiler, needs Java 17+), `jobol-VERSION.jar` (the compiler alone), `jobol-rt-VERSION.jar` (the runtime that compiled programs need, no dependencies).
