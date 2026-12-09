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

- **Data:** levels 01–49/66/77/88, `PIC` with editing, `VALUE`, `OCCURS` (with `DEPENDING ON`, keys and index names), `REDEFINES`; `DISPLAY`, `COMP-3` and binary usages in their real byte layouts.
- **Procedure:** arithmetic verbs and `COMPUTE` with `ON SIZE ERROR`, `IF`/`EVALUATE`, abbreviated conditions (`A = 1 OR 2`), every `PERFORM` form with true fall-through and `THRU` semantics, `GO TO` (also `DEPENDING ON`), `NEXT SENTENCE`, `CORRESPONDING`; `SEARCH` and `SEARCH ALL`; `STRING`, `UNSTRING`, `INSPECT`, intrinsic functions. Paragraphs of any length (each is its own JVM method, split further when it would pass the 64 KB limit).
- **Programs:** several per source file, `CALL … USING` with `LINKAGE SECTION`, `RETURN-CODE` (also the exit status), `CANCEL`.
- **Files:** line/record sequential, `RELATIVE`, `INDEXED` with alternate keys, `FILE STATUS`, `DECLARATIVES`, `SORT`/`MERGE`, `LINAGE` for printed pages.
- **Screens:** `DISPLAY`/`ACCEPT … AT` with attributes, on an ANSI terminal, as plain lines, or on a virtual screen you can inspect.
- **Source:** fixed and free format, `COPY … REPLACING`, `REPLACE`, column-72 warnings, errors reported at the copybook line.

Not yet: `SCREEN SECTION`, `RECURSIVE`, floating point, `EXEC SQL`/`CICS`, EBCDIC. The full list is in [docs/language.md](docs/language.md#not-supported-yet).

## NIST COBOL-85 suite

`clojure -M:nist` compiles and runs the NIST validation suite (see [docs/internals.md](docs/internals.md#the-nist-test-suite)). For the modules of the language jobol covers:

| Module | Programs | Compile | All tests pass | Tests passed | Tests failed |
|---|---:|---:|---:|---:|---:|
| NC (nucleus) | 95 | 95 | 89 | 4364 | 0 |
| SQ (sequential files) | 85 | 85 | 74 | 499 | 0 |
| RL (relative files) | 35 | 35 | 32 | 1827 | 0 |
| IX (indexed files) | 42 | 42 | 36 | 479 | 27 |
| ST (sort/merge) | 40 | 40 | 29 | 278 | 0 |
| SM (COPY, REPLACE) | 17 | 17 | 14 | 290 | 0 |
| IC (CALL) | 47 | 47 | 24 | 246 | 0 |
| IF (intrinsic functions) | 45 | 45 | 42 | 732 | 0 |
| **All** | **406** | **406** | **340** | **8715** | **27** |

All 27 failed tests are in IX207A and IX208A; 23 of them in IX208A, which gets INVALID KEY while creating its files. Some ST programs only build or sort a file for the next one in their chain, so they print no report. Many "M" programs (IF401M–IF403M, NC302M, SQ302M and others) only check that a compiler flags obsolete or nonstandard features; they compile and run but produce no report. Every program now compiles; the harness ranks compile errors by how many programs they block, should any come back.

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

1. **The last NIST failures** (`clojure -M:nist` lists them): IX207A (alternate-key reads), IX208A (INVALID KEY while creating its files), SQ109M and SQ110M, which time out, and NC113M, which aborts.
2. **Parser memory:** instaparse needs hundreds of MB for a 3000-line program and runs out of a 2 GB heap on one of 12,000 lines. Big legacy programs will hit this before anything else.
3. **Screens, more:** `SCREEN SECTION`, function keys and `CRT STATUS`.
4. **`RECURSIVE` programs and real `LOCAL-STORAGE`** (today `LOCAL-STORAGE` is treated as `WORKING-STORAGE`).
5. **EBCDIC** data files, for data that comes straight off a mainframe.
6. **Performance:** cache literal `BigDecimal`s; `long` arithmetic when digits ≤ 18.
7. **Files, remaining:** `READ PREVIOUS`, file locking, a persistent index (it is rebuilt on every `OPEN`), sort spill to disk.
8. **Diagnostics:** semantic checks with source spans.

## License

Apache License 2.0, see [LICENSE](LICENSE). Programs compiled by jobol link only the runtime classes in `jobol.rt` and can be distributed under any license.
