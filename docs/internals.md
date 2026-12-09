# How jobol works

```
COBOL source ─► preprocess ─► instaparse ─► AST ─► data layout ─► ASM ─► .class
```

| Stage | File | What it does |
|---|---|---|
| Preprocessor | `src/jobol/preprocess.clj` | Fixed/free format, comments, continuation lines, uppercasing outside literals; expands `COPY`, then applies `REPLACE`. Keeps a source map: each output line knows its file, its line there, and the main-file line of the `COPY` it came from |
| Grammar | `resources/jobol/cobol.ebnf` | Plain EBNF for instaparse |
| Parser | `src/jobol/parser.clj` | Rewrites keywords (below), parses, turns failures into errors with a source position |
| AST | `src/jobol/ast.clj` | A tree of plain maps. Arithmetic verbs are all reduced to `:compute` assignments; statements carry `:line` (main file) and `:origin` (real file and line) |
| Data layout | `src/jobol/data.clj` | Assigns every data item an offset and size, resolves `REDEFINES`, `OCCURS` and `USAGE`, and builds the initial storage image |
| Codegen | `src/jobol/codegen.clj` | Emits one JVM class per program with ASM |
| Compiler | `src/jobol/compiler.clj` | Glue: source to classes, class loading, finding CALLed source |
| Runtime | `src/java/jobol/rt/` | Plain Java, no dependencies |

## Parsing COBOL without a lexer

COBOL has hundreds of reserved words and allows hyphens in names, so `MOVE-COUNT` is a name but `MOVE` is a verb. In the grammar, keywords are written plainly (`'MOVE'`). The parser rewrites each one into a regular expression that only matches a whole word (`MOVE` not followed by a letter, digit or hyphen). It also collects every keyword into the exclusion list of the `WORD` rule for user-defined names. That gives instaparse what a separate lexer would normally provide, and the grammar stays readable.

A consequence: every keyword the grammar knows is reserved. If an old program uses, say, `COUNT` as a data name, it fails to parse, exactly as it would on a modern compiler.

## Parsing in chunks

instaparse remembers every rule it tried at every position until the parse ends: a few KB per character of source, so a 12,000-line program needed about 3 GB. `jobol.parser` therefore parses big programs in pieces (`parse-chunked`), and memory then depends only on the largest piece:

1. A scanner cuts the preprocessed text into units, each ending at a period followed by whitespace, outside literals. That is the same period that ends a data entry or a sentence in the grammar, and nothing in COBOL carries across one.
2. Units are labelled by their first words: data entries (a level number, in the DATA DIVISION), procedure code (after `PROCEDURE DIVISION`, outside `DECLARATIVES`), and the frame (everything else). Runs of entries or procedure code become chunks of about `*chunk-chars*` (2000) characters.
3. The frame is parsed with the chunks turned into spaces. Every body in the grammar is optional, so it is still a valid program, and no position moves. Each chunk is parsed on its own, with the start rule `entries` or `proc-part`, and its spans are moved to where it sits in the text.
4. The chunks' nodes are spliced into the frame's tree. Data entries go into the FD, SD or section before them; procedure code goes into its PROCEDURE DIVISION, where a paragraph after a section goes into the section, as the whole grammar would put it.

The result is the tree a whole-program parse gives, spans included, so the AST and line numbers are the same. A failure is the first one in the text, positioned in the whole text. `clojure -M:parse-bench check` compares both ways on every example and NIST program; `clojure -M:parse-bench [synthetic|real]` measures time and memory, with `whole` to measure the old way.

## Storage

Each program has one `byte[] WS` holding all of its data: WORKING-STORAGE, file records, and `RETURN-CODE`. Every data item is an offset and a size in it, so group moves, `REDEFINES` and `OCCURS` behave exactly as in COBOL: a group is just a range of bytes.

Numeric routines in `Rt` take a length argument that encodes the storage format: `(format << 24) | digits`, with format 0 = DISPLAY, 1 = packed, 2 = binary, 3 = native binary. For DISPLAY items that is simply the size, so text routines can use the same argument (`Rt.byteLen` decodes it).

The initial image, with every `VALUE` applied, is computed at compile time using the runtime's own routines. It is stored in the class as a string constant and copied into `WS` by `reset()`.

## Generated classes

```java
public final class PAYROLL {
    public static byte[] WS;                     // all storage
    public static final String FIELDS;           // description of every data item, for jobol.rt.Program
    public static void run();                    // start a run: body(), then close files; catches STOP RUN
    public static int call(byte[][] bufs, int[] offs);  // entry for CALL; returns RETURN-CODE
    public static void reset();                  // close files, restore the initial image
    public static void main(String[] args);      // run(), exit with RETURN-CODE
    private static void body();                  // run$(0, -1): the procedure division from the top
    private static int run$(int start, int end); // runs paragraph methods (below)
    private static int P$0(); ...                // one per paragraph, or per part of a long one
}
```

**Paragraphs and PERFORM.** Each paragraph is a method `P$n()` (a section's leading sentences count as an unnamed paragraph). A paragraph too long for one JVM method, which may hold 64 KB of bytecode, is split between sentences into several methods that follow each other; `chunk-weight` in `codegen.clj` sets the size, counted in AST nodes. A paragraph method returns where control goes next: a paragraph number after `GO TO`, `-1` after `GOBACK`, or `-2 - n` when it falls off the end of paragraph `n`.

`run$(start, end)` is the loop that calls them. It starts at paragraph `start`, follows `GO TO`s, and on falling off the end of a paragraph either returns (that paragraph is `end`) or goes on to the next one, so control falls from paragraph to paragraph as COBOL requires. `PERFORM X THRU Y` is a call `run$(first method of X, last method of Y)`, with the Java stack as the PERFORM stack: only the innermost PERFORM's end is checked, which is what makes `GO TO` out of a performed range, `THRU` and overlapping performs behave as on a real COBOL system. `-1` coming back from `run$` (the program ended inside the performed range) is passed straight up. `body()` is `run$(0, -1)`; running off the last paragraph before the declaratives ends the program.

**CALL.** Arguments travel as two arrays: a buffer and an offset for each one. `BY REFERENCE` passes the caller's own `WS` and the item's offset, `BY CONTENT` a fresh copy. In the called program, each `LINKAGE SECTION` 01 item is a static `(byte[], int)` pair, and every access to a linkage item goes through it. When a program is not being called, the pair points into its own `WS`, so it can also be run on its own. `STOP RUN` throws `StopRun`: each `call()` on the way up closes that program's files and passes it on, and the `run()` that started everything catches it.

**Line numbers.** The class's `LineNumberTable` maps bytecode to COBOL lines, so JVM stack traces, and jobol's runtime errors, point at the COBOL source.

## Runtime classes (`jobol.rt`)

| Class | Purpose |
|---|---|
| `Rt` | Numeric get/set for every usage (truncation, `ROUNDED`), text moves, numeric editing, comparisons, subscript and reference-modification checks, STRING/UNSTRING, intrinsic functions, CALL lookup, the per-thread console |
| `Program` | Fields by name for Java: `run`, `fields`, `set`, `check`, `reset` |
| `ProgramLoader` | A class loader for one set of programs (one independent copy) |
| `CobFile` | Sequential, relative and indexed files; returns COBOL file status codes |
| `CobSort` | SORT and MERGE, in memory |
| `Inspect` | The INSPECT scan |
| `Console`, `Terminal`, `VirtualScreen` | Where DISPLAY and ACCEPT go |
| `StopRun` | Unwinds CALLs on `STOP RUN` |

## Adding a statement

Take `GO TO … DEPENDING ON` or a new verb as the example:

1. **Grammar:** add a rule to `cobol.ebnf` and list it under `<statement>`. Use `<'END-X'?>` for the optional scope terminator, and the existing handler rules (`at-end`, `on-size-error` …) as models: a statement with handlers ends with `(<'END-X'> | cond-end)`. New keywords become reserved words automatically.
2. **AST:** add a transform for each new rule in `xf` in `ast.clj`. A statement transform returns a map with an `:op`; it gets `:line` and `:origin` added automatically.
3. **Codegen:** add a `case` branch for the `:op` in `gen-stmt*`. Use `emit-loc` to address an item (it pushes buffer, offset, length), `emit-num` / `emit-str` for operand values, `store-num` / `store-str` to write, `gen-stmts` for nested statements, and `fail` for compile errors (they get the source position automatically).
4. **Runtime:** put anything more than a few instructions into a static method in `Rt` (or a new class), and call it with `rt`. After changing Java, run `clojure -X:build build/javac`.
5. **Tests:** a unit test in `test/jobol/compiler_test.clj`, and an example with a golden `.out` file if it is worth showing. Then run the NIST suite (below) to see what else it fixed, or broke.

## The NIST test suite

`clojure -M:nist` runs the NIST COBOL-85 validation suite (CCVS85, 1993). The first run downloads it (3.4 MB, from GnuCOBOL's mirror) into `target/nist/`; `nist/jobol/nist.clj` then does what the suite's own EXEC85 program would:

- splits `newcob.val` into programs (`target/nist/src`), copybooks (`lib`) and input data (`data`);
- replaces the `XXXXXnnn` placeholders ("X-cards") with file names and implementor names (`x-cards` in `nist.clj`), and comments out optional code that needs a feature switch (a letter in column 7);
- compiles every program of a module, runs the main programs in order in one directory per module (`target/nist/work/NC` …), since later programs read files earlier ones wrote; `SUBRTN` members are only compiled, for `CALL`;
- reads each program's report (`REPORT.OUT`, kept as `NAME.rpt`) for its `PASS`/`FAIL*` counts.

It prints a table per module, the most common compile errors, and how each program's status changed since `nist/baseline.edn`. `clojure -M:nist NC SQ` runs some modules, `all` every module including those for features jobol does not have (communication, debugging, report writer, segmentation); `--save-baseline` records the run as the new baseline. Statuses: `pass` (all tests passed), `fail` (some failed), `aborted` (stopped with a runtime error), `no-report`, `timeout` (20 s), `parse` / `semantic` (did not compile), `subroutine` (compiled, only run through `CALL`).
