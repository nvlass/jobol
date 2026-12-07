# COBOL behind HTTP

A small http-kit server that puts three COBOL programs behind a JSON API. It shows a usage pattern, not a framework. Each `PITFALL n` comment in `src/wrapper/server.clj` marks one of the problems described in [docs/wrapping-legacy.md](../../docs/wrapping-legacy.md).

| Endpoint | COBOL | Kind of program |
|---|---|---|
| `POST /api/loan` | `cobol/loan.cbl`, which CALLs `cobol/amort.cbl`; layouts shared through `cobol/loanrec.cpy` | A calculation: set fields, run, read fields |
| `POST /api/report` | `cobol/report.cbl` | A batch job: input file in, SORT, control break, report file out |
| `POST /api/menu` | `../menu.cbl` | An interactive screen program, driven by keystrokes |

## Running

```sh
(cd ../.. && clojure -X:build build/javac)    # once: jobol's Java runtime
clojure -M:run                                # port 8080; clojure -M:run 9000 for another
```

## Trying it

```sh
curl -XPOST localhost:8080/api/loan -d '{"principal": 200000, "annual-rate": 6.5, "years": 30}'
# {"monthly-payment":1264.14,"total-paid":455090.40,"total-interest":255090.40,
#  "schedule":[{"month-no":1,"interest-part":1083.33,"principal-part":180.81,"balance":199819.19},…],
#  "log":["LOAN-CALC: 360 MONTHS AT 06.500%","AMORT: CALL 00001 OF THIS COPY"]}

curl -XPOST localhost:8080/api/loan -d '{"principal": 12345678.999, "annual-rate": -1, "years": 30}'
# 422 {"errors":["LOAN-REQUEST.PRINCIPAL: 12345678.999 has 8 integer digits, the field holds 7", …]}

curl -XPOST localhost:8080/api/loan -d '{"principal": 0, "annual-rate": 5, "years": 10}'
# 422 {"error":"the program rejected the request","return-code":8}

curl -XPOST localhost:8080/api/report -d '{"sales": [{"region":"NORTH","amount":125.5},
  {"region":"EAST","amount":1000}, {"region":"NORTH","amount":0.1}]}'
# {"return-code":0,"report":["EAST          1         1,000.00","NORTH         2           125.60",
#                            "TOTAL         0         1,125.60"],"log":[]}

curl -XPOST localhost:8080/api/menu -d '{"keys": [1, 9]}'
# {"screens":["…ACME LEDGER…OPTION: _", "…NAME : ADA LOVELACE…", "GOODBYE"]}

curl -XPOST localhost:8080/api/menu -d '{"keys": [2, "GRACE"]}'
# 422 {"error":"the program wanted more keystrokes","waiting-at":{"file":"menu.cbl","line":50},"screens":[…]}
```

The `AMORT: CALL n OF THIS COPY` log line counts calls per pooled copy. Send a few loan requests and the count rises separately in each of the four copies: every copy has its own AMORT.

## What to look at

- `make-pool` / `with-program`: copies, reset, timeout, and replacing a stuck copy.
- `checked`: input validation against the COBOL field definitions.
- `record`: writing a fixed-width record with an implied decimal point.
- `report`: per-request files through `ASSIGN TO` data items.
- `menu`: screens as data, and what happens when keystrokes run out.
- `read-json`: numbers as `BigDecimal` end to end.
