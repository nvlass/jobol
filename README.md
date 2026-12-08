# jobol

A COBOL → JVM bytecode compiler, written in Clojure.

```
COBOL source ─► preprocess ─► instaparse ─► AST ─► data layout ─► ASM ─► .class
                (COPY, REPLACE, (EBNF)      (maps)  (offsets,      (one class  runs on any JVM
                 fixed/free                          PIC, USAGE)    per program) with jobol.rt
                 format)
```

Programs compile to ordinary JVM classes that run with only the small `jobol.rt` runtime on the classpath. From Clojure (or Java) you can load a program, set its fields by name, run it, and read the results back as data, which makes jobol a way to run, test and wrap legacy COBOL as well as a compiler.

## Install

Download `jobol-VERSION.tar.gz` (or `.zip` on Windows) from [Releases](https://github.com/nvlass/jobol/releases), unpack it, and put its `bin/` on your `PATH`. It needs Java 17 or newer; `JAVA_HOME` picks the JVM.

```sh
jobol run hello.cbl                        # compile in memory and run
jobol compile payroll.cbl --jar payroll.jar  # a runnable jar: the program, the programs it CALLs, the runtime
java -jar payroll.jar                      # runs on any Java 17+, no jobol needed
jobol compile hello.cbl -d out             # or plain .class files ...
java -cp jobol-rt-VERSION.jar:out HELLO    # ... with the 50 KB runtime jar
```

## Quick start from source

```sh
clojure -X:build build/javac                       # compile the Java runtime (once)
clojure -M:jobol run examples/control.cbl          # compile in memory and run
clojure -M:jobol compile examples/hello.cbl -d out # write out/HELLO.class
java -cp target/classes:out HELLO                  # plain JVM, no Clojure needed
clojure -M:jobol run examples/payroll.cbl          # CALLs NET-PAY, compiled from netpay.cbl on demand
clojure -M:jobol run examples/menu.cbl             # full-screen DISPLAY/ACCEPT AT, in a terminal
clojure -M:test                                    # golden tests over examples/ plus unit tests
clojure -M:nist                                    # the NIST COBOL-85 suite (downloads it once, ~3 min)
clojure -X:build build/dist                        # target/dist/jobol-VERSION/ and the runtime jar
bin/jobol run examples/hello.cbl                   # the launcher also finds target/jobol.jar
```

Release builds are made on Java 17: AOT-compiled Clojure built on a newer JDK may not load on 17. Tagging `vVERSION` (matching `resources/jobol/version.txt`, with a `CHANGELOG.md` section) runs `.github/workflows/release.yml`, which tests, builds and publishes the GitHub release.

From the REPL:

```clojure
(require '[jobol.repl :as cob])
(def p (cob/load-program "examples/control.cbl"))
(cob/run p {:customer {:name "ADA" :balance 12.5M}})   ; MOVE values in, run
(cob/fields p)                                         ; => {:customer {:name "ADA" :balance 12.50M} ...}
```

## What it covers

- **Data:** levels 01–49/77/88, `PIC` with editing, `VALUE`, `OCCURS` (with `DEPENDING ON`, keys and index names), `REDEFINES`; `DISPLAY`, `COMP-3` and binary usages in their real byte layouts.
- **Procedure:** arithmetic verbs and `COMPUTE` with `ON SIZE ERROR`, `IF`/`EVALUATE`, abbreviated conditions (`A = 1 OR 2`), every `PERFORM` form with true fall-through and `THRU` semantics, `GO TO`, `NEXT SENTENCE`; `SEARCH` and `SEARCH ALL`; `STRING`, `UNSTRING`, `INSPECT`, intrinsic functions. Paragraphs of any length (each is its own JVM method, split further when it would pass the 64 KB limit).
- **Programs:** several per source file, `CALL … USING` with `LINKAGE SECTION`, `RETURN-CODE` (also the exit status), `CANCEL`.
- **Files:** line/record sequential, `RELATIVE`, `INDEXED` with alternate keys, `FILE STATUS`, `DECLARATIVES`, `SORT`/`MERGE`.
- **Screens:** `DISPLAY`/`ACCEPT … AT` with attributes, on an ANSI terminal, as plain lines, or on a virtual screen you can inspect.
- **Source:** fixed and free format, `COPY … REPLACING`, `REPLACE`, column-72 warnings, errors reported at the copybook line.

Not yet: `JUSTIFIED`, `SIGN SEPARATE`, `SYNCHRONIZED`, `CORRESPONDING`, `PERFORM VARYING … AFTER`, `SCREEN SECTION`, `RECURSIVE`, floating point, `EXEC SQL`/`CICS`, EBCDIC. The full list is in [docs/language.md](docs/language.md#not-supported-yet).

## NIST COBOL-85 suite

`clojure -M:nist` compiles and runs the NIST validation suite (see [docs/internals.md](docs/internals.md#the-nist-test-suite)). For the modules of the language jobol covers:

| Module | Programs | Compile | All tests pass | Tests passed | Tests failed |
|---|---:|---:|---:|---:|---:|
| NC (nucleus) | 95 | 24 | 20 | 495 | 3 |
| SQ (sequential files) | 85 | 58 | 49 | 328 | 6 |
| RL (relative files) | 35 | 22 | 20 | 665 | 1 |
| IX (indexed files) | 42 | 23 | 18 | 133 | 3 |
| ST (sort/merge) | 40 | 27 | 16 | 128 | 8 |
| SM (COPY, REPLACE) | 17 | 14 | 9 | 260 | 2 |
| IC (CALL) | 47 | 38 | 15 | 195 | 1 |
| IF (intrinsic functions) | 45 | 9 | 3 | 67 | 0 |
| **All** | **406** | **215** | **150** | **2271** | **24** |

Most programs that fail do not compile because they use something from the list above; the harness ranks those by how many programs they block.

## Documentation

- [docs/language.md](docs/language.md): the supported COBOL, statement by statement, and what is missing.
- [docs/interop.md](docs/interop.md): the CLI, `jobol.repl`, the Java `Program` API, how `CALL` finds programs, consoles and virtual screens.
- [docs/internals.md](docs/internals.md): how the compiler and runtime work, and how to add a statement.
- [docs/wrapping-legacy.md](docs/wrapping-legacy.md): putting COBOL behind an HTTP API, and what goes wrong when you do.

## Examples

| File | Shows |
|---|---|
| `examples/hello.cbl`, `arith.cbl`, `control.cbl`, `fizzbuzz.cbl`, `greet.cbl` | The basics: data, arithmetic, control flow, `ACCEPT` |
| `examples/files.cbl`, `indexed.cbl`, `sort.cbl` | Sequential reports, indexed and relative files, `SORT`/`MERGE` |
| `examples/copybooks.cbl`, `replace.cbl` | `COPY … REPLACING`, `REPLACE` |
| `examples/payroll.cbl` + `netpay.cbl` | `CALL`, `LINKAGE SECTION`, `RETURN-CODE`, programs found by name |
| `examples/tables.cbl` | `SEARCH`, `SEARCH ALL`, index names, `OCCURS DEPENDING ON` |
| `examples/strings.cbl` | `STRING`, `UNSTRING`, `INSPECT`, functions |
| `examples/menu.cbl` | A DOS-style full-screen menu |
| `examples/http-wrapper/` | COBOL behind http-kit: pooling, validation, files and screens per request |

## Next steps (roughly by value)

1. **What blocks the most NIST programs** (`clojure -M:nist` prints the current ranking): `IS EXTERNAL`/`IS GLOBAL`, `START … KEY IS`, `RECORD IS VARYING` (26 programs); intrinsic functions (trigonometry, dates, `RANDOM`, `ALL` subscripts: ~25); `RESERVE`, `WITH LOCK`, `PADDING`, `LINAGE` file clauses (20); `PERFORM VARYING … AFTER` (10); `SIGN … SEPARATE` (9), `SYNCHRONIZED` (8), `JUSTIFIED` (8), `P` in a `PICTURE` (7); `GO TO … DEPENDING ON`, `CORRESPONDING`, `EVALUATE … ALSO`, `RENAMES`; `SPECIAL-NAMES` (`DECIMAL-POINT IS COMMA`, `CURRENCY SIGN`).
2. **Parser memory:** instaparse needs hundreds of MB for a 3000-line program and runs out of a 2 GB heap on one of 12,000 lines. Big legacy programs will hit this before anything else.
3. **Screens, more:** `SCREEN SECTION`, function keys and `CRT STATUS`.
4. **`RECURSIVE` programs and real `LOCAL-STORAGE`** (today `LOCAL-STORAGE` is treated as `WORKING-STORAGE`).
5. **EBCDIC** data files, for data that comes straight off a mainframe.
6. **Performance:** cache literal `BigDecimal`s; `long` arithmetic when digits ≤ 18.
7. **Files, remaining:** variable-length records in fixed-record files, `READ PREVIOUS`, partial-key `START`, file locking, a persistent index (it is rebuilt on every `OPEN`), sort spill to disk.
8. **Diagnostics:** semantic checks with source spans.

## License

Apache License 2.0, see [LICENSE](LICENSE). Programs compiled by jobol link only the runtime classes in `jobol.rt` and can be distributed under any license.
