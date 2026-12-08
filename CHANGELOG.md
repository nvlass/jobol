# Changelog

## Unreleased

- **NIST COBOL-85 suite:** `clojure -M:nist` downloads, extracts and runs it, and reports per module and against a saved baseline. See [docs/internals.md](https://github.com/nvlass/jobol/blob/main/docs/internals.md#the-nist-test-suite).
- **Language:** `ON SIZE ERROR` / `NOT ON SIZE ERROR` on `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE` and `COMPUTE`; `NEXT SENTENCE`; `ALL "literal"`; abbreviated combined relations (`A = 1 OR 2`, `A > 1 AND < 9`); `EVALUATE` and `SEARCH` ended by a period; an `IF … ELSE` or a statement with handler phrases (`AT END`, `INVALID KEY` …) and no `END-` word may also end at an outer `ELSE` or `WHEN`.
- **No size limit on paragraphs:** each paragraph is its own JVM method, and one that would pass the 64 KB method limit is split between sentences. `PERFORM` now uses the Java stack instead of a fixed 4096-entry one.
- **Parse errors** name the word that could not be parsed, list what would have been accepted there in plain words, and say when a construct is not supported yet (`JUSTIFIED is not supported yet`).
- **Fixed:** a literal continued over more than one continuation line got a line break in it and lost the spaces up to column 72.

## 0.1.0-rc1

First release candidate.

- **Compiler:** COBOL source to JVM classes. Fixed and free format, `COPY … REPLACING`, `REPLACE`. Data with `PIC` editing, `OCCURS` (with `DEPENDING ON`, keys and index names), `REDEFINES`, and `DISPLAY`, `COMP-3` and binary usages in their real byte layouts. Arithmetic, `IF`/`EVALUATE`, every `PERFORM` form, `SEARCH`/`SEARCH ALL`, `STRING`/`UNSTRING`/`INSPECT`, intrinsic functions. `CALL … USING` with `LINKAGE SECTION`. Sequential, relative and indexed files, `SORT`/`MERGE`, `DECLARATIVES`. `DISPLAY`/`ACCEPT … AT` screen I/O. See [docs/language.md](https://github.com/nvlass/jobol/blob/main/docs/language.md).
- **CLI:** `jobol run | compile | parse | ast | expand | version`; `compile --jar` writes a runnable jar with the program, the programs it CALLs and the runtime.
- **Clojure and Java API:** load programs, set and read fields by name, check input against field definitions, independent copies for concurrent use, virtual screens. See [docs/interop.md](https://github.com/nvlass/jobol/blob/main/docs/interop.md).
- **Downloads:** `jobol-VERSION.tar.gz` / `.zip` (launcher and compiler, needs Java 17+), `jobol-VERSION.jar` (the compiler alone), `jobol-rt-VERSION.jar` (the runtime that compiled programs need, no dependencies).
