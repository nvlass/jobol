# Using jobol: CLI, Clojure, Java

## Command line

```sh
jobol run file.cbl [more.cbl …] [-I copydir] [-L calldir] [-f switch=value …]
jobol compile file.cbl [more.cbl …] [-I copydir] [-d outdir] [-f switch=value …]
jobol compile file.cbl [more.cbl …] [-I copydir] [-L calldir] --jar out.jar [--with lib.jar …] [-f switch=value …]
jobol parse | ast | expand file.cbl
jobol version
```

`jobol` is the launcher from a release (`bin/jobol`); from a source checkout, `clojure -M:jobol` does the same.

- **`run`** compiles in memory and runs the first program of the first file. Further files are loaded first, so their programs can be CALLed. The exit status is the program's `RETURN-CODE`, as with a DOS program's `ERRORLEVEL`.
- **`compile`** writes one `.class` per program. Run them with the runtime on the classpath: `java -cp jobol-rt-VERSION.jar:outdir PROGRAM` (or `target/classes` in a source checkout). A compiled program's `main` also exits with `RETURN-CODE`.
- **`compile --jar out.jar`** writes one runnable jar instead: the programs in the files given, every program they `CALL "NAME"` by literal name that is found as source on the call path (and the programs those call, and so on), and the runtime. `java -jar out.jar` runs the first program. Literal CALL targets that are not found are reported as a warning. Programs CALLed through a data item (`CALL WS-NAME`) cannot be seen at compile time; pass their files explicitly. Anything not in the jar must be on the classpath at run time.
- **`--with lib.jar`** (repeatable) copies a jar's classes into the `--jar` output, typically a JDBC driver, so the program runs with `java -jar` alone. Driver registrations (`META-INF/services`) from several jars are merged.
- **`--sql-url url`**, **`--sql-user name`**, **`--sql-password secret`** (for `run`) set the database `EXEC SQL` uses; see [Databases](#databases-exec-sql).
- **`-I dir`** adds a copybook directory (`COBCPY` is searched too); **`--copy-lib NAME=dir`** says where `COPY member IN NAME` looks (repeatable). **`-L dir`** sets where `CALL` looks for source (default: the main file's directory).
- **`-f switch=value`** sets a compiler switch, for behaviour that differs between COBOL compilers (`-f accept=characters`). It is repeatable, and applies to programs compiled on `CALL` and put in a jar too. The switches are listed in [language.md](language.md#compiler-switches).
- **`parse`**, **`ast`** and **`expand`** print the parse tree, the AST, and the source after `COPY`/`REPLACE`.
- **`-Djobol.screen=ansi|line`** overrides the terminal detection for screen I/O.

## Clojure: `jobol.repl`

```clojure
(require '[jobol.repl :as cob])
```

| Function | Does |
|---|---|
| `(cob/cobol path [opts])` | Compile, load and run; returns the program |
| `(cob/cobol-source src [opts])` | The same for source text |
| `(cob/load-program path [opts])` | Compile and load without running |
| `(cob/load-source src [opts])` | The same for source text |
| `(cob/program-factory path [opts])` | Compile once; returns a function that loads a new independent copy on each call |
| `(cob/run p [values])` | Move `values` into the fields, then run |
| `(cob/fields p [{:raw true}])` | The program's storage as nested data |
| `(cob/set-fields! p values)` | Move values into fields without running |
| `(cob/check-fields p values)` | What `set-fields!` would lose, as messages; `[]` when the values fit |
| `(cob/reset p)` | Back to the initial `VALUE`s; closes files the program left open |
| `(cob/run-screens p inputs [values])` | Run on a virtual screen, answering `ACCEPT`s from `inputs`; returns every screen |
| `(cob/virtual-screen)`, `cob/*screen*`, `cob/screen-text`, `cob/screens` | Virtual screens for any run |
| `cob/*on-eof*` | `:empty` (default) or `:error`: what `ACCEPT` does when input runs out |

Options: `:copy-paths` (copybook directories), `:copy-libs` (`{"NAME" [dir …]}` for `COPY … IN NAME`), `:call-paths` (where `CALL` looks for source), `:with` (more files to load alongside, typically subprograms), `:set` (for `cobol`: values to move in first), `:options` (compiler switches, `{:accept :characters}`; see [language.md](language.md#compiler-switches)). `jobol.compiler/compile-source` and `compile-file` take `:options` too.

**Console.** `DISPLAY` writes to `*out*` and `ACCEPT` reads lines from `*in*`, so `with-out-str` and `with-in-str` work. Compiler warnings go to `*err*`.

**Names and values.** COBOL names become lower-case keywords: `CUST-ID` ↔ `:cust-id`. Groups are maps, `OCCURS` items vectors (an `OCCURS DEPENDING ON` table shows only its current entries); `FILLER` is left out. Numeric items come back as `BigDecimal`s with their PICTURE's scale, everything else as strings with trailing spaces trimmed (`{:raw true}` keeps them). Values you set go through COBOL `MOVE` rules: text is padded or truncated, numbers are truncated to the PICTURE, a negative number loses its sign in an unsigned item. `check-fields` tells you when that would happen:

```clojure
(cob/check-fields p {:rec {:name "GRACEH" :amt 1234.5M}})
;; => ["REC.NAME: 6 characters, the field holds 5"
;;     "REC.AMT: 1234.5 has 4 integer digits, the field holds 3"]
```

**State.** A loaded program keeps its storage between runs, like a COBOL subprogram does between CALLs. `reset` starts over; so does loading it again.

**Errors.** Compile errors and runtime errors are `ex-info`s whose data has `:origin {:file … :line …}`, the COBOL source position. `STOP RUN` ends the run and returns; it never exits the JVM.

## Java: `jobol.rt.Program`

Each compiled class carries a description of its storage, so any JVM language can use it without the compiler:

```java
Program p = Program.of(Class.forName("CONTROL_FLOW"));
List<String> problems = p.check(Map.of("CUSTOMER", Map.of("NAME", "ADA")));
p.run(Map.of("CUSTOMER", Map.of("NAME", "ADA", "BALANCE", new BigDecimal("12.50"))));
Map<String, Object> fields = p.fields();     // COBOL names as keys; fields(true) keeps trailing spaces
p.reset();
```

To load the same program more than once with separate storage, define it in separate `jobol.rt.ProgramLoader`s (`new ProgramLoader().define(name, bytes)`).

## Databases (EXEC SQL)

Programs with `EXEC SQL` (see [language.md](language.md#embedded-sql)) reach their database through JDBC. jobol does not ship a driver: the driver jar must be on the classpath when the program runs.

| How the program runs | Where the driver goes |
|---|---|
| `jobol run` | `JOBOL_CLASSPATH=/path/to/driver.jar jobol run prog.cbl` (several jars separated by `:`, `;` on Windows) |
| A jar from `compile --jar` | Bundled in it with `--with driver.jar`, then `java -jar prog.jar` |
| Classes from `compile` | `java -cp jobol-rt-VERSION.jar:driver.jar:outdir PROGRAM` |
| Clojure | A dependency of your project (`com.h2database/h2`, `org.postgresql/postgresql` …) |

**Which database.** Each thread uses one connection, found in this order:

1. **One you give it** with `jobol.rt.Sql.setConnection(conn)`. jobol neither commits nor closes it: transactions are yours. Use this when the program runs inside an application that owns the transaction, such as an HTTP handler.
2. **A pool you give it** with `jobol.rt.Sql.setDataSource(ds)`. jobol takes a connection from it on the first statement of a run, and commits and closes it (back to the pool) when the run ends.
3. **A URL:** `--sql-url` on the command line, the `jobol.sql.url` system property (`java -Djobol.sql.url=… -jar prog.jar`), or the `JOBOL_SQL_URL` environment variable, with `--sql-user`/`jobol.sql.user`/`JOBOL_SQL_USER` and `--sql-password`/`jobol.sql.password`/`JOBOL_SQL_PASSWORD`. Like a pool's, this connection is committed and closed when the run ends. Prefer the environment variable for the password: command lines are visible to other users of the machine.

Connections jobol opens have auto-commit off. The run commits when it ends normally and rolls back when it fails; `EXEC SQL COMMIT` and `ROLLBACK` work in between. With no database configured, every statement fails with `SQLCODE` -900 and `SQLSTATE` 08003.

From Clojure, for example with an in-memory H2 database:

```clojure
(System/setProperty "jobol.sql.url" "jdbc:h2:mem:demo;DB_CLOSE_DELAY=-1")
(cob/cobol "customers.cbl")
```

## How CALL finds programs

`CALL "NET-PAY"` looks for the class `NET_PAY` (the PROGRAM-ID with characters that are not allowed in a Java name replaced by `_`). It looks in this order:

1. **The caller's own loader.** These are programs loaded together with the caller: the same source file, `:with` files, or programs compiled earlier for this copy. This is why every copy from `program-factory` has its own subprograms.
2. **Programs registered by name**, i.e. everything loaded with `load-program`, `load-source` or the CLI. A later load of the same name replaces an earlier one.
3. **Source on the call path.** `NAME.cbl` (or `.cob`, lower case, with `-` for `_`, or with the `_` dropped, as in 8.3 DOS names like `netpay.cbl`) is compiled on first use, into the caller's loader. The call path is the CLI's `-L` directories (default: the main file's directory), or `:call-paths` plus the program file's directory from the REPL.
4. **The classpath**, for programs compiled ahead of time with `jobol compile`.

Not found: `ON EXCEPTION` runs if the CALL has one, otherwise the run stops with `CALL "NAME": program not found`.

## Consoles and screens

`DISPLAY` and `ACCEPT` go through a `jobol.rt.Console`, chosen per thread (threads a program starts inherit it):

| Console | When | Behaviour |
|---|---|---|
| `Terminal` | Default when stdin and stdout are a terminal | ANSI escape sequences for positions, colours and attributes; `ACCEPT … AT` edits its field in raw mode (via `stty`): typing stops at the field length, Backspace and the arrow keys edit |
| Plain lines | Default otherwise (pipes, files) | `DISPLAY … AT` prints the text as a line; `ACCEPT … AT` reads a line |
| `jobol.repl` console | During `cob/run` | Plain lines on `*out*`/`*in*` |
| `VirtualScreen` | `cob/*screen*`, `cob/run-screens` | A 24×80 character grid. It snapshots the screen each time the program asks for input, so a run leaves behind every screen the user would have seen |

From Java, install one with `Rt.setConsole(console)`; it returns the previous one.
