# jobol

A COBOL → JVM bytecode compiler, written in Clojure. Initial draft.

```
COBOL source ─► preprocess ─► instaparse ─► AST ─► data layout ─► ASM ─► .class
                (fixed/free,   (EBNF)       (maps)  (offsets,      (one     runs on any JVM
                 comments,                          PIC, image)    method)  with jobol-rt)
                 continuation)
```

## Quick start

```sh
clojure -X:build build/javac                       # compile the Java runtime (once)
clojure -M:jobol run examples/control.cbl          # compile in memory and run
clojure -M:jobol compile examples/hello.cbl -d out # write out/HELLO.class
java -cp target/classes:out HELLO                  # run on a plain JVM, no Clojure needed
clojure -M:jobol ast examples/arith.cbl            # inspect the AST
clojure -M:jobol expand examples/copybooks.cbl     # source after COPY expansion
clojure -M:jobol run prog.cbl -I copylib           # extra copybook directories (COBCPY also works)
clojure -M:jobol run examples/payroll.cbl          # CALLs NET-PAY, compiled from examples/netpay.cbl on demand
clojure -M:jobol run main.cbl sub1.cbl -L lib      # extra programs up front; -L: where CALL looks for NAME.cbl
clojure -M:jobol run examples/menu.cbl             # full-screen DISPLAY/ACCEPT AT (in a terminal)
clojure -M:test                                    # golden tests over examples/ + unit tests
clojure -X:build build/uber                        # target/jobol.jar (compiler + runtime)
```

## Design

| Piece | File | Notes |
|---|---|---|
| Preprocessor | `src/jobol/preprocess.clj` | Fixed format (cols 1–6 / 7 / 8–72), `*`/`/`/`D` lines, `-` continuation of literals, free format via `>>SOURCE FORMAT FREE` or auto-detect, `*>` comments. Uppercases outside literals. Expands `COPY`, then applies `REPLACE` in a second pass (blanking the statement, keeping line counts), and produces a **source map**: each output line knows its file and line, and the line of the `COPY` in the main program. Errors report `copybook.cpy:LINE`; the class file's line table (one file only) points at the `COPY` line. Warns about code past column 72 (unless the file is card-style, with sequence numbers, where 73–80 is the identification area), anything past column 80, and literals left open at column 72 without a continuation line. Warnings are printed even when compilation then fails. |
| Grammar | `resources/jobol/cobol.ebnf` | Plain EBNF. Every quoted keyword `'MOVE'` is rewritten into a word-boundary regex, and the set of all keywords becomes the reserved-word exclusion for `WORD`. This avoids a separate lexer, which is what makes instaparse usable for COBOL. |
| AST | `src/jobol/ast.clj` | All arithmetic verbs (ADD/SUBTRACT/MULTIPLY/DIVIDE … GIVING … REMAINDER) are reduced to `:compute` assignments. Statements carry `:line`. |
| Storage | `src/jobol/data.clj` | Working-storage is one `byte[]` per program. Numeric DISPLAY items are zoned decimal with ASCII overpunch sign, so group moves, REDEFINES and OCCURS behave the COBOL way. The initial image (with VALUEs) is computed at compile time *using the runtime itself* and embedded as a string constant. |
| Codegen | `src/jobol/codegen.clj` | One class per program. All paragraphs go into one `body()` method, entered through `run()` (starts a run unit; catches `STOP RUN`) or `call(byte[][], int[])` (a `CALL`: each argument is a buffer + offset, LINKAGE items read through those pointers, the result is `RETURN-CODE`). `PERFORM` pushes `(end-proc-id, return-id)` onto an `int[]` stack and jumps. Every paragraph/section end checks the top of that stack and dispatches back through a `lookupswitch`. This gives real COBOL semantics: fall-through, `PERFORM A THRU B`, `GO TO` out of a performed range. Arithmetic is `BigDecimal`. Emits `SourceFile`/`LineNumberTable`, so JVM stack traces point at COBOL lines. |
| Files | `src/java/jobol/rt/CobFile.java`, `CobSort.java` | Line sequential (text), record sequential, RELATIVE and INDEXED files. Relative and indexed files are fixed slots of a flag byte plus the record; indexes are rebuilt in memory on OPEN (one sorted map per key). SORT/MERGE sort in memory with a stable sort. Each operation returns a COBOL file status. Codegen stores it in `FILE STATUS`, performs the applicable `USE` declarative, or aborts the run when the program declared neither `FILE STATUS` nor a handler, and no `AT END`/`INVALID KEY` phrase applies. FD records share one record area (laid out like REDEFINES). `STOP RUN` closes open files. |
| Runtime | `src/java/jobol/rt/Rt.java` | Zoned-decimal get/set with truncation and ROUNDED, alphanumeric moves, numeric editing (`Z * $ , . + - CR DB B 0 /`, floating `$$$`/`---`), comparisons with space padding, bounds-checked subscripts and reference modification. |

## Supported subset

- **Data:** levels 01–49, 77, 88 (multiple values, `THRU`), `PIC` X/A/9/S/V and numeric-edited, `VALUE`, `OCCURS` (nested), `REDEFINES`, `FILLER`, figurative constants. `USAGE DISPLAY`; `COMP-3`/`PACKED-DECIMAL` in the IBM layout (two digits per byte, `C`/`D`/`F` sign nibble); `COMP`/`COMP-4`/`BINARY` big-endian, truncated to the PICTURE's digits; `COMP-5` big-endian, truncated only by its binary size. A group's `USAGE` applies to its items. `COMP-1`/`COMP-2` (floating point) are rejected.
- **Verbs:** `DISPLAY [WITH NO ADVANCING]`, `ACCEPT`, `MOVE`, `INITIALIZE`, `SET … TO TRUE`, `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE` (all forms, `GIVING`, `REMAINDER`, `ROUNDED`), `COMPUTE` (with `**`), `IF/ELSE/END-IF` (or period-terminated), `EVALUATE` (subject or `TRUE`, `THRU`, stacked `WHEN`, `OTHER`), `PERFORM` (out-of-line / inline, `THRU`, `TIMES`, `UNTIL`, `VARYING`, `WITH TEST AFTER`), `GO TO`, `EXIT [PERFORM|PARAGRAPH|PROGRAM]`, `CONTINUE`, `STOP RUN`, `GOBACK`.
- **Strings:** `STRING … DELIMITED BY SIZE|x INTO … [WITH POINTER] [ON OVERFLOW]`, `UNSTRING … [DELIMITED BY [ALL] x [OR …]] INTO r [DELIMITER IN] [COUNT IN] … [WITH POINTER] [TALLYING IN] [ON OVERFLOW]`, `INSPECT … TALLYING | REPLACING | TALLYING … REPLACING | CONVERTING` with `CHARACTERS`, `ALL`, `LEADING`, `FIRST` and `BEFORE`/`AFTER INITIAL`. Intrinsic functions: `LENGTH`, `UPPER-CASE`, `LOWER-CASE`, `TRIM [LEADING|TRAILING]`, `REVERSE`, `CONCATENATE`, `NUMVAL`, `NUMVAL-C`, `ORD`, `CHAR`, `CURRENT-DATE`, `INTEGER`, `INTEGER-PART`, `ABS`, `MOD`, `REM`, `SQRT`, `MAX`, `MIN`, `SUM`, also with reference modification (`FUNCTION CURRENT-DATE(1:8)`).
- **Programs:** several programs per source file (`END PROGRAM`; nested programs are accepted but become ordinary separate programs). `CALL literal|identifier [USING [BY REFERENCE|CONTENT|VALUE] …] [ON EXCEPTION] [NOT ON EXCEPTION]`, `CANCEL`, `LINKAGE SECTION`, `PROCEDURE DIVISION USING`, `RETURN-CODE` (implicit `S9(4)` unless declared; it is also the process exit status). `BY VALUE` is passed like `BY CONTENT`. A called program keeps its WORKING-STORAGE between calls until `CANCEL`; `STOP RUN` anywhere ends the whole run.
- **Screen:** `DISPLAY … AT LLCC|LLLCCC | [AT] LINE n COL[UMN] n` (several positioned items per statement) and `ACCEPT item AT …`, with `BLANK SCREEN`, `BLANK LINE`, `ERASE [EOL|EOS]`, `HIGHLIGHT`, `REVERSE-VIDEO`, `BLINK`, `UNDERLINE`, `BELL`, `FOREGROUND-COLOR`/`BACKGROUND-COLOR` 0–7, and for input `UPDATE`, `SECURE`, `PROMPT [char]`, `AUTO`. In a terminal this is ANSI output with field editing in raw mode (via `stty`); with redirected I/O it degrades to plain lines (`-Djobol.screen=ansi|line` forces either). From the REPL or tests a `VirtualScreen` records every screen (see below).
- **Files:** `SELECT [OPTIONAL] … ASSIGN TO` literal / data-name / external name (`DD_name`, `dd_name` or `name` env var), `ORGANIZATION LINE SEQUENTIAL | [RECORD] SEQUENTIAL | RELATIVE | INDEXED`, `ACCESS MODE SEQUENTIAL | RANDOM | DYNAMIC`, `RECORD KEY`, `ALTERNATE RECORD KEY [WITH DUPLICATES]`, `RELATIVE KEY`, `FILE STATUS`; `FD` with multiple records; `OPEN INPUT/OUTPUT/EXTEND/I-O`, `READ [NEXT] [INTO] [KEY IS]`, `WRITE [FROM] [ADVANCING]`, `REWRITE`, `DELETE`, `START KEY =/>/>=`, `CLOSE`, with `AT END`/`INVALID KEY` and their `NOT` forms. `DECLARATIVES` with `USE AFTER ERROR PROCEDURE ON file | INPUT | OUTPUT | I-O | EXTEND`.
- **Sorting:** `SD`, `SORT … ON ASCENDING/DESCENDING KEY … USING | INPUT PROCEDURE … GIVING | OUTPUT PROCEDURE`, `MERGE`, `RELEASE [FROM]`, `RETURN [INTO] AT END`. Numeric keys compare by value (signed), alphanumeric keys byte-wise; equal keys keep their input order.
- **COPY:** `COPY name|"file" [OF|IN library] [SUPPRESS] [REPLACING …]`, with `==pseudo text==`, words and literals, `LEADING`/`TRAILING`. Matches are whole words, except for operands such as `:TAG:` that start or end with a separator, which also match inside words (`:TAG:-NAME`). Nested COPY works and recursion is detected. Copybooks are searched in the including file's directory, then `-I` dirs, then `COBCPY`, with extensions none, `.cpy`, `.cbl`, `.cob` (either case). Each copybook's format is detected separately.
- **REPLACE:** `REPLACE … BY … .`, `REPLACE OFF`, and the COBOL 2002 `REPLACE ALSO` / `REPLACE LAST OFF` stack. Runs after COPY, so it reaches into copybooks, and uses the same operand matching as `COPY REPLACING`.
- **References:** `A OF B` qualification, subscripts with expressions, reference modification `X(start:len)`.

## Using COBOL from Clojure and Java

`jobol.repl` compiles and runs programs in the REPL. `DISPLAY` writes to `*out*`, `ACCEPT` reads `*in*`, and compiler warnings go to `*err*`:

```clojure
(require '[jobol.repl :as cob])

(cob/cobol "examples/hello.cbl")                       ; compile + run; returns the program
(with-in-str "Grace\n20\n" (cob/cobol "examples/greet.cbl"))
(cob/cobol "prog.cbl" {:copy-paths ["copylib"]})

(def p (cob/load-program "examples/control.cbl"))      ; compile + load without running
(cob/run p {:customer {:name "ADA" :balance 12.5M}})   ; MOVE values in, then run
(cob/fields p)
;; => {:total 550M, :customer {:name "ADA", :balance 12.50M},
;;     :table-area {:item-entry [{:item-name "ITEM-C", :item-qty 10M} ...]} ...}
(cob/fields p {:raw true})                             ; keep trailing spaces
(cob/reset p)                                          ; back to the initial VALUEs
```

- **Names:** COBOL names become kebab-case keywords (`CUST-ID` ↔ `:cust-id`). Groups are maps, `OCCURS` items are vectors, `FILLER` is left out.
- **Values:** numeric items are `BigDecimal`s with their PIC scale; everything else is a string, with trailing spaces trimmed by default. Setting a field goes through `MOVE` rules, so truncation, padding, sign and editing behave as in COBOL.
- **State:** a loaded program keeps its storage between runs, like a COBOL subprogram, until `reset`.
- **Screens:** `(cob/run-screens p ["2" "GRACE HOPPER" "" "9"])` runs a screen program on a 24×80 virtual screen, answering ACCEPTs from the list, and returns each screen the user would have seen as text. `(binding [cob/*screen* (cob/virtual-screen)] …)` does the same for any run.
- **CALL:** every program in a loaded file is registered, so `(cob/load-program "sub.cbl")` makes `SUB` callable; programs not loaded yet are compiled from `NAME.cbl` in `:call-paths`, then the loaded file's directory.
- **Errors:** compile and runtime errors are `ex-info` with `{:origin {:file .. :line ..}}`; `STOP RUN` returns to the caller and never exits the JVM.

Every compiled class describes its own storage (a `FIELDS` constant plus a `reset()` method), so plain Java gets the same API through `jobol.rt.Program`, with COBOL names as string keys:

```java
Program p = Program.of(Class.forName("CONTROL_FLOW"));
p.run(Map.of("CUSTOMER", Map.of("NAME", "ADA", "BALANCE", new BigDecimal("12.50"))));
Map<String, Object> fields = p.fields();
```

Output goes to `System.out` unless a `jobol.rt.Console` is installed with `Rt.setConsole` (per thread, inherited by threads it starts).

## Next steps (roughly by value)

1. **`ON SIZE ERROR` / `NOT ON SIZE ERROR`**, `ALL 'x'`, abbreviated combined relations (`A = 1 OR 2`).
2. **Screens, more:** `SCREEN SECTION` (screen descriptions with `USING`/`FROM`/`TO`), function keys and `CRT STATUS`.
3. **`RECURSIVE` programs and real `LOCAL-STORAGE`** (today `LOCAL-STORAGE` is treated as `WORKING-STORAGE`).
4. **Performance:** cache literal `BigDecimal`s in static fields; use `long` arithmetic when digits ≤ 18; split `body()` when it nears the 64 KB method limit.
5. **Files, remaining:** `READ PREVIOUS`, `START` with partial keys and `<`/`<=`, `REWRITE` of line-sequential files, file locking, a compact on-disk index (today the index is rebuilt on every OPEN), sort spill to disk for large SORTs.
6. **Diagnostics:** semantic checks with source spans; better parse errors (expected-keyword lists).

## License

Apache License 2.0, see [LICENSE](LICENSE). Programs compiled by jobol link only the runtime classes in `jobol.rt` and can be distributed under any license.
