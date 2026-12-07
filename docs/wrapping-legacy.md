# Putting legacy COBOL behind an API

COBOL programs were written for a world with one user at a time, a terminal, and files with fixed names. Putting one behind an HTTP API means taking those assumptions apart, one by one. This page lists what goes wrong and how jobol helps; [`examples/http-wrapper`](../examples/http-wrapper) is a small server that does all of it, with each point marked `PITFALL n` in the code.

## The usage pattern

```clojure
(def make (cob/program-factory "cobol/loan.cbl"))       ; compile once
;; a pool of independent copies; for each request:
(cob/check-fields schema-copy values)                  ; reject what MOVE would mangle
(cob/reset p)                                          ; forget the previous request
(cob/run p values)                                     ; move inputs in, run
(cob/fields p)                                         ; read outputs back as data
```

## Pitfalls

### 1. One program, one copy of its data

A COBOL program's storage is a single block, just as it was on the mainframe. In jobol it is a static field of the program's class. Two requests running the same loaded program at once would overwrite each other's fields mid-calculation.

**Fix:** `program-factory` compiles once and loads independent copies, each in its own class loader. Every copy has its own storage, open files and CALLed subprograms. Keep a pool of copies and give each request one copy at a time. The example checks this with 200 concurrent requests, each verified against its own input.

### 2. State left over from the previous request

Storage persists between runs, by design: that is how a CALLed COBOL subprogram behaves. In a server, though, the last request's values are still in every field the next request does not set.

**Fix:** `cob/reset` before each run.

### 3. Silent truncation

`MOVE` never fails. 1234567 moved into `PIC 9(5)` becomes 34567, a 30-character name in `PIC X(20)` loses its end, −5 in an unsigned field becomes 5, and 0.125 in `PIC 9V99` becomes 0.12. A COBOL screen made such input impossible; JSON does not.

**Fix:** `cob/check-fields` checks values against the program's own field definitions and returns readable messages. Answer `422` with them.

### 4. Numbers through JSON

JSON parsers turn `0.1` into a double by default, and doubles cannot represent most decimal fractions. COBOL arithmetic is exact decimal, and the result is only as good as its input.

**Fix:** parse JSON numbers as `BigDecimal` (`clojure.data.json` with `:bigdec true`, or jsonista/Cheshire's equivalents). jobol returns numbers as `BigDecimal`s, which serialize exactly.

### 5. Fixed file names

`ASSIGN TO "SALES.DAT"` means every request reads and writes the same file. External names (`DD_SALES`) come from environment variables, which belong to the whole process.

**Fix:** if you can change the program, `ASSIGN TO` a data item and set it per request, using a per-request temporary directory. If you cannot, run such programs one at a time (a pool of one) and accept the queue.

### 6. Record layouts are not CSV

Input files are fixed-width records. A `PIC 9(7)V99` amount is nine digits with an *implied* decimal point: 12.50 is written `000001250`. Writing `12.50` would be read as junk; moving the record into a text field and then into a number would make it 1250.00.

**Fix:** generate records from the program's record description, padding text and scaling numbers exactly. Check the program's own declarations too: an amount declared `PIC X(9)` and moved to a number loses the decimal point. The example hit exactly this.

### 7. Programs that wait for the keyboard

An interactive program reads `ACCEPT`s, often in a loop such as "show the menu until the user picks 9". Given no more input, `ACCEPT` returns an empty answer, and such a loop spins forever.

**Fix:** drive screen programs with `cob/run-screens`, giving the keystrokes in the request. It records every screen and stops with `:input-exhausted`, plus the screens so far, when the program wants more input than it got.

### 8. Runaway programs

A program caught in a loop cannot be stopped from outside. JVM threads cannot be killed safely, and the generated code does not check for interruption.

**Fix:** run with a timeout and answer `504`. Retire the stuck copy (it keeps a thread busy until it finishes) and replace it in the pool. If it happens often, run the programs in a separate JVM you can restart.

### 9. Errors are return codes

COBOL programs report failure through `RETURN-CODE` or a status field, not exceptions. A run that "succeeded" may have rejected its input.

**Fix:** read `RETURN-CODE` (and any status fields) after every run and map them to HTTP statuses. Real runtime errors, such as a subscript out of range or a file that cannot be opened, come back as `ex-info` with the COBOL source line in `:origin`.

### 10. Character sets

jobol stores text as Latin-1. Characters outside it, such as `Ω`, curly quotes or emoji, cannot be stored. `check-fields` reports them.

### 11. Subprograms shared by name

A subprogram registered by name (`load-program "sub.cbl"`) is visible to every program in the JVM, and the last one loaded wins. Pooled copies must get their subprograms from their own loader: put them in the same file, pass them with `:with`, or let `CALL` compile them from the call path. Each of these gives every copy its own subprograms.

## Inside a larger application

The example uses plain http-kit to keep the COBOL side visible. With Integrant, each pool is a component:

```clojure
(defmethod ig/init-key :cobol/pool [_ {:keys [path size]}]
  (make-pool path {} size))
```

The pools then reach handlers like any other dependency, for instance through an `inject-system` middleware, and the `with-program` function from the example becomes a small library function.
