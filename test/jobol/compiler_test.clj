(ns jobol.compiler-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [jobol.compiler :as c]
            [jobol.ast :as ast]
            [jobol.data :as data]
            [jobol.parser :as parser]
            [jobol.preprocess :refer [preprocess preprocess-source]]
            [jobol.repl :as cob]
            [jobol.sql :as sql])
  (:import [jobol.rt Program Rt]))

(defn- run-capturing [compiled ^String stdin]
  (with-out-str
    (with-in-str stdin
      (let [prev (Rt/setConsole (#'cob/console *out* *in*))]
        (try (c/run-compiled compiled)
             (finally (Rt/setConsole prev)))))))

(defn- run-src [src]
  (run-capturing (c/compile-source src) ""))

(defn- program
  "Wraps fixed-format DATA/PROCEDURE lines (column 8 onwards) in a minimal program."
  [data & proc]
  (let [indent #(str "       " %)]
    (str/join "\n" (concat (map indent ["IDENTIFICATION DIVISION." "PROGRAM-ID. T." "DATA DIVISION."
                                        "WORKING-STORAGE SECTION."])
                           (map indent data)
                           [(indent "PROCEDURE DIVISION.")]
                           (map indent proc)))))

(deftest golden-examples
  (doseq [f (.listFiles (io/file "examples"))
          :let [path (str f)]
          :when (str/ends-with? path ".cbl")
          :let [base (subs path 0 (- (count path) 4))
                expected (io/file (str base ".out"))
                in (io/file (str base ".in"))]
          :when (.exists expected)]
    (testing path
      (let [prev (Rt/setResolver (c/source-resolver ["examples"] {}))]
        (try
          (is (= (slurp expected)
                 (run-capturing (c/compile-file path) (if (.exists in) (slurp in) ""))))
          (finally (Rt/setResolver prev)))))))

(defn- are-edits [cases]
  (doseq [[v mask expected] cases]
    (is (= expected (Rt/edit v mask)) (str v " " mask))))

(deftest numeric-editing
  (are-edits [[2149.95M "$$,$$9.99" "$2,149.95"]
              [5M "$$,$$9.99" "    $5.00"]
              [-42.5M "-ZZ,ZZ9.99" "-    42.50"]
              [42.5M "ZZZ9.99CR" "  42.50  "]
              [-42.5M "ZZZ9.99DB" "  42.50DB"]
              [1234M "***,**9" "**1,234"]
              [0M "ZZZ" "   "]
              [-7M "---9" "  -7"]
              [7M "+ZZ9" "+  7"]
              [98765M "ZZZPP" "987"]
              [0.00123M "PPZZ" "12"]
              [12M "+++.++" "+12.00"]
              [-12.34M "---.--" "-12.34"]
              [0.02M "$$$.$$" "  $.02"]
              [1234.56M "$$,$$$.$$" "$1,234.56"]
              [0M "**.**" "**.**"]
              [0M "+++.++" "      "]]))

(deftest zoned-decimal-storage
  (let [m (byte-array 4)]
    (Rt/setNum m 0 4 -12.5M 1 true false)
    (is (= "012u" (Rt/getStr m 0 4)) "negative sign is overpunched on the last digit")
    (is (= -12.5M (Rt/getNum m 0 4 1 true)))
    (Rt/setNum m 0 4 123456M 0 false false)
    (is (= "3456" (Rt/getStr m 0 4)) "high-order digits are truncated")
    (Rt/setNum m 0 4 1.25M 1 false true)
    (is (= "0013" (Rt/getStr m 0 4)) "ROUNDED rounds half up")))

(deftest fixed-format-preprocessing
  (is (= "\n       DISPLAY \"A\"" (preprocess "000100* comment\n000200        display \"A\"")))
  (testing "free format is detected and *> comments are dropped"
    (is (= "\nDISPLAY 'x'  " (preprocess ">>SOURCE FORMAT FREE\ndisplay 'x'  *> hi"))))
  (testing "the sequence area may hold any characters"
    (is (= (str (apply str (repeat 9 "\n")) "    DISPLAY \"A\"")
           (preprocess (str/join "\n" (concat (repeat 9 "000100*") ["*/+(>'     display \"A\""]))))))
  (testing "tabs stop every 8 columns, so tab-indented fixed-format code keeps its comment lines"
    (is (= "\n     DISPLAY \"A\"" (preprocess "      * COPY X. REPLACE ==A== BY ==B==.\n\t    DISPLAY \"A\""))))
  (testing "the tab-width switch sets other tab stops"
    (is (= "    05 A PIC X." (:text (preprocess-source "\t\t     05 A PIC X." {:options {:tab-width 3}}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"tab-width cannot be 13"
                          (c/compile-source "" {:options {:tab-width 13}}))))
  (testing "change tags in columns 1-6 on a third of the lines still mean fixed format"
    (is (= "\n\n    DISPLAY \"A\"" (preprocess "R2    * COPY X.\n000200* REPLACE.\n000300     DISPLAY \"A\""))))
  (testing "the format switch overrides the detection"
    (is (= "000100 DISPLAY \"A\"" (:text (preprocess-source "000100 DISPLAY \"A\"" {:options {:format :free}}))))
    (is (= "    DISPLAY \"A\"" (:text (preprocess-source "ABCDEF     DISPLAY \"A\"" {:options {:format :fixed}})))))
  (testing "a literal closed in column 72 and continued with a quote holds a doubled quote"
    (is (= (str "    DISPLAY \"" (apply str (repeat 51 "X")) "\"\"C\".\n")
           (preprocess (str "000100     DISPLAY \"" (apply str (repeat 51 "X")) "\"\n000200-    \"\"C\".\n"))))))

(deftest perform-semantics
  (testing "a paragraph runs inline by fall-through and again when performed"
    (is (= "A\nB\nA\nB\n"
           (run-src (program []
                             "    PERFORM P1 THRU P2."
                             "P1. DISPLAY \"A\"."
                             "P2. DISPLAY \"B\".")))))
  (testing "nested PERFORMs return to the right place"
    (is (= "1\n2\n3\n"
           (run-src (program []
                             "    PERFORM OUTER STOP RUN."
                             "OUTER. DISPLAY \"1\" PERFORM INNER DISPLAY \"3\"."
                             "INNER. DISPLAY \"2\".")))))
  (testing "EXIT PERFORM leaves an inline loop"
    (is (= "01\n02\n"
           (run-src (program ["01 I PIC 99."]
                             "    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 9"
                             "        IF I = 3 EXIT PERFORM END-IF"
                             "        DISPLAY I"
                             "    END-PERFORM.")))))
  (testing "WITH TEST AFTER runs the body at least once"
    (is (= "once\n"
           (run-src (program ["01 I PIC 9 VALUE 5."]
                             "    PERFORM WITH TEST AFTER UNTIL I > 1"
                             "        DISPLAY \"once\""
                             "    END-PERFORM.")))))
  (testing "VARYING … AFTER augments the outer variable before resetting the inner one"
    (is (= "11 12 13 22 23 33 |44\n"
           (run-src (program ["01 I PIC 9." "01 J PIC 9." "01 S PIC X(30) VALUE SPACES." "01 P PIC 99 VALUE 1."]
                             "    PERFORM ADD-IJ VARYING I FROM 1 BY 1 UNTIL I > 3"
                             "        AFTER J FROM I BY 1 UNTIL J > 3"
                             "    DISPLAY S(1:P - 1) \"|\" I J"
                             "    STOP RUN."
                             "ADD-IJ. STRING I J \" \" DELIMITED BY SIZE INTO S POINTER P.")))))
  (testing "three levels, and WITH TEST AFTER"
    (is (= "24|11 12 21 22 |22\n"
           (run-src (program ["01 A PIC 9." "01 B PIC 9." "01 C PIC 9." "01 N PIC 99 VALUE 0."
                              "01 I PIC 9." "01 J PIC 9." "01 S PIC X(30) VALUE SPACES." "01 P PIC 99 VALUE 1."]
                             "    PERFORM CNT VARYING A FROM 1 BY 1 UNTIL A > 2"
                             "        AFTER B FROM 1 BY 1 UNTIL B > 3"
                             "        AFTER C FROM 1 BY 1 UNTIL C > 4"
                             "    PERFORM ADD-IJ WITH TEST AFTER"
                             "        VARYING I FROM 1 BY 1 UNTIL I >= 2"
                             "        AFTER J FROM 1 BY 1 UNTIL J >= 2"
                             "    DISPLAY N \"|\" S(1:P - 1) \"|\" I J"
                             "    STOP RUN."
                             "CNT. ADD 1 TO N."
                             "ADD-IJ. STRING I J \" \" DELIMITED BY SIZE INTO S POINTER P."))))))

(deftest group-moves-and-redefines
  (is (= "AB12\n12\nXYZW\n"
         (run-src (program ["01 G."
                            "   05 G1 PIC XX VALUE \"AB\"."
                            "   05 G2 PIC 99 VALUE 12."
                            "   05 G2X REDEFINES G2 PIC XX."
                            "01 H PIC X(4)."]
                           "    MOVE G TO H DISPLAY H"
                           "    DISPLAY G2X"
                           "    MOVE \"XYZW\" TO G DISPLAY G."))))
  (testing "a numeric item moved to a group sends its stored characters, sign included"
    (is (= "+00007\n"
           (run-src (program ["01 N PIC S9(5) SIGN LEADING SEPARATE VALUE 7."
                              "01 G." "   05 F PIC X." "   05 R PIC 9(5)."]
                             "    MOVE N TO G DISPLAY G."))))))

(deftest compile-errors-carry-line-numbers
  (let [e (try (c/compile-source (program ["01 X PIC 9."] "    MOVE 1 TO X" "    ADD 1 TO NOPE."))
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= 8 (:line (:origin (ex-data e)))))
    (is (re-find #"Undefined data item NOPE" (ex-message e)))))

(defn- file-program
  "Free-format program (temp paths exceed column 72) with one file F, record R PIC X(5)."
  [path select-extra data & proc]
  (str/join "\n" (concat [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                                        "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                                        (str "    SELECT F ASSIGN TO \"" path "\" " select-extra ".")
                                        "DATA DIVISION." "FILE SECTION." "FD F." "01 R PIC X(5)."
                                        "WORKING-STORAGE SECTION."]
                                       data
                                       ["PROCEDURE DIVISION."]
                                       proc)))

(defn- temp-path [suffix]
  (str (doto (java.io.File/createTempFile "jobol" suffix) (.delete))))

(defn- linage-program [path fd-clauses data & proc]
  (str/join "\n" (concat [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                          "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                          (str "    SELECT F ASSIGN TO \"" path "\" ORGANIZATION LINE SEQUENTIAL.")
                          "DATA DIVISION." "FILE SECTION." (str "FD F " fd-clauses ".") "01 R PIC X(5)."
                          "WORKING-STORAGE SECTION."]
                         data
                         ["PROCEDURE DIVISION."]
                         proc)))

(deftest file-clauses
  (testing "RESERVE, PADDING, RECORD DELIMITER and NO REWIND are accepted; CLOSE REEL gives 07; CLOSE WITH LOCK stops a reopen"
    (let [path (temp-path ".dat")]
      (is (= "07|00|38\n"
             (run-src (file-program path (str "RESERVE 2 AREAS PADDING CHARACTER IS \"*\""
                                              " RECORD DELIMITER IS STANDARD-1 FILE STATUS IS FS")
                                    ["01 FS PIC XX." "01 S PIC XX." "01 S2 PIC XX."]
                                    "    OPEN OUTPUT F WITH NO REWIND"
                                    "    WRITE R FROM \"A\""
                                    "    CLOSE F REEL MOVE FS TO S2"
                                    "    CLOSE F WITH LOCK MOVE FS TO S"
                                    "    OPEN INPUT F"
                                    "    DISPLAY S2 \"|\" S \"|\" FS."))))))
  (testing "a record may be qualified by its file name"
    (let [path (temp-path ".dat")]
      (is (= "XY   \n"
             (run-src (file-program path "" []
                                    "    OPEN OUTPUT F MOVE \"XY\" TO R OF F WRITE R IN F CLOSE F"
                                    "    OPEN INPUT F READ F DISPLAY R IN F CLOSE F."))))))
  (testing "the obsolete VALUE OF clause is accepted and ignored"
    (let [path (temp-path ".dat")]
      (is (= "AB   \n"
             (run-src (str/replace (file-program path "" ["01 V PIC X(4)."]
                                                 "    OPEN OUTPUT F WRITE R FROM \"AB\" CLOSE F"
                                                 "    OPEN INPUT F READ F DISPLAY R CLOSE F.")
                                   "FD F." "FD F LABEL RECORDS STANDARD VALUE OF FILE-ID IS \"X.DAT\" VOL IS V DATA RECORD IS R."))))))
  (testing "LINAGE with FOOTING, TOP and BOTTOM: LINAGE-COUNTER, END-OF-PAGE and the page's blank lines"
    (let [path (temp-path ".txt")]
      (is (= "2-\n3-\n4E\n5E\n1E\n2-\n"
             (run-src (linage-program path "LINAGE IS 5 LINES WITH FOOTING AT 4 LINES AT TOP 1 LINES AT BOTTOM 2"
                                      ["01 I PIC 9." "01 D PIC 9." "01 X PIC X."]
                                      "    OPEN OUTPUT F"
                                      "    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 6"
                                      "        WRITE R FROM I"
                                      "            AT END-OF-PAGE MOVE \"E\" TO X"
                                      "            NOT AT EOP MOVE \"-\" TO X"
                                      "        END-WRITE"
                                      "        MOVE LINAGE-COUNTER OF F TO D"
                                      "        DISPLAY D X"
                                      "    END-PERFORM"
                                      "    CLOSE F."))))
      (is (= "\n1\n2\n3\n4\n5\n\n\n\n6\n" (slurp path)))))
  (testing "LINAGE from a data item is read again for each new page; AFTER ADVANCING and PAGE"
    (let [path (temp-path ".txt")]
      (is (= "311\n"
             (run-src (linage-program path "LINAGE N"
                                      ["01 N PIC 9 VALUE 3." "01 D1 PIC 9." "01 D2 PIC 9." "01 D3 PIC 9."]
                                      "    OPEN OUTPUT F"
                                      "    WRITE R FROM \"A\" AFTER ADVANCING 2 LINES"
                                      "    MOVE LINAGE-COUNTER TO D1"
                                      "    MOVE 2 TO N"
                                      "    WRITE R FROM \"B\" AFTER 1"
                                      "    MOVE LINAGE-COUNTER TO D2"
                                      "    WRITE R FROM \"C\" AFTER PAGE"
                                      "    MOVE LINAGE-COUNTER TO D3"
                                      "    CLOSE F"
                                      "    DISPLAY D1 D2 D3."))))
      (is (= "\nA\nB\n\nC\n" (slurp path))))))

(deftest record-sequential-round-trip
  (let [path (temp-path ".dat")]
    (is (= "AB   |CDEFG|\n"
           (run-src (file-program path "" ["01 A PIC X(5)." "01 B PIC X(5)."]
                                  "    OPEN OUTPUT F"
                                  "    WRITE R FROM \"AB\""
                                  "    CLOSE F"
                                  "    OPEN EXTEND F"
                                  "    WRITE R FROM \"CDEFGH\""
                                  "    CLOSE F"
                                  "    OPEN INPUT F"
                                  "    READ F INTO A READ F INTO B"
                                  "    DISPLAY A \"|\" B \"|\""
                                  "    CLOSE F."))))
    (is (= "AB   CDEFG" (slurp path)) "fixed-length records, no separators")))

(deftest file-status-vs-abort
  (let [missing (temp-path ".nope")]
    (testing "with FILE STATUS the program sees the code and carries on"
      (is (= "35\n"
             (run-src (file-program missing "FILE STATUS IS FS" ["01 FS PIC XX."]
                                    "    OPEN INPUT F DISPLAY FS.")))))
    (testing "without FILE STATUS a failing OPEN aborts the run"
      (is (= "COBOL: OPEN F failed with file status 35"
             (try (run-src (file-program missing "" [] "    OPEN INPUT F."))
                  (catch java.lang.reflect.InvocationTargetException e (.getMessage (.getCause e)))))))
    (testing "READ past the end without AT END or FILE STATUS aborts too"
      (let [empty-file (temp-path ".txt")]
        (spit empty-file "")
        (is (thrown? java.lang.reflect.InvocationTargetException
                     (run-src (file-program empty-file "ORGANIZATION LINE SEQUENTIAL" []
                                            "    OPEN INPUT F READ F."))))))))

(defn- copybook-dir
  "Creates a temp directory holding the given {filename content} copybooks."
  [books]
  (let [dir (doto (java.io.File/createTempFile "jobol-copy" "") (.delete) (.mkdirs))]
    (doseq [[n content] books] (spit (io/file dir n) content))
    (str dir)))

(defn- run-with-books [books & lines]
  (let [dir (copybook-dir books)]
    (run-capturing (c/compile-source (apply program lines) {:copy-paths [dir]}) "")))

(deftest copy-books
  (testing "data and procedure copybooks, with REPLACING"
    (is (= "0007 SEVEN\n"
           (run-with-books {"rec.cpy" "       01 :P:-REC.\n          05 :P:-N PIC 9(4).\n          05 :P:-S PIC X(5).\n"
                            "show.cpy" "           DISPLAY WHAT \" \" ALSO.\n"}
                           ["COPY REC REPLACING ==:P:== BY ==A==."]
                           "    MOVE 7 TO A-N MOVE \"SEVEN\" TO A-S"
                           "    COPY SHOW REPLACING ==WHAT== BY ==A-N== ==ALSO== BY ==A-S==."))))
  (testing "REPLACING matches whole words only, LEADING/TRAILING match word parts"
    (is (= "1|2|3\n"
           (run-with-books {"vars.cpy" (str "       01 X PIC 9 VALUE 1.\n       01 X-OLD PIC 9 VALUE 2.\n"
                                            "       01 Y-OLD PIC 9 VALUE 3.\n")}
                           ["COPY VARS REPLACING ==X== BY ==A== LEADING ==Y== BY ==B==."]
                           "    DISPLAY A \"|\" X-OLD \"|\" B-OLD."))))
  (testing "REPLACING operands may be qualified, subscripted or decimal"
    (is (= "2.25|0.00\n"
           (run-with-books {"show.cpy" "           MOVE 1.5 TO N OF G DISPLAY N OF G \"|\" N.\n"}
                           ["01 G. 05 N PIC 9V99." "01 H. 05 M PIC 9V99 OCCURS 2."]
                           "    COPY SHOW REPLACING N OF G BY M (2) 1.5 BY 2.25."))))
  (testing "pseudo-text matches across debugging lines, which are dropped afterwards"
    (let [book {"bk.cpy" "           DISPLAY \"A\"\n      D    DISPLAY \"B\"\n           DISPLAY \"C\".\n"}]
      (is (= "A\nC\n" (run-with-books book [] "    COPY BK.")))
      (is (= "X\nC\n" (run-with-books book [] "    COPY BK REPLACING ==DISPLAY \"A\" DISPLAY \"B\"=="
                                        "        BY ==DISPLAY \"X\"==.")))))
  (testing "in REPLACE, a comma or semicolon followed by a space separates like a space"
    (is (= "B\n" (run-with-books {} [] "    REPLACE ==DISPLAY; \"A\"== BY ==DISPLAY \"B\"==."
                                  "    DISPLAY , \"A\"." "    REPLACE OFF."))))
  (testing "COPY inside a literal is left alone"
    (is (= "COPY X.\n" (run-with-books {} [] "    DISPLAY \"COPY X.\"."))))
  (testing "errors inside a copybook point at the copybook"
    (let [e (try (run-with-books {"bad.cpy" "           ADD 1 TO NOPE.\n"} [] "    COPY BAD.")
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (str/ends-with? (:file (:origin (ex-data e))) "bad.cpy"))
      (is (= 1 (:line (:origin (ex-data e)))))))
  (testing "a literal COPY name is a member name: copybook extensions apply"
    (is (= "B\n" (run-with-books {"BK.cpy" "           DISPLAY \"B\".\n"} [] "    COPY 'BK'."))))
  (testing "COPY name IN lib: a directory given for lib, else a subdirectory lib"
    (let [lib (copybook-dir {"BK.cpy" "           DISPLAY \"FROM LIB\".\n"})
          dir (copybook-dir {})]
      (.mkdirs (io/file dir "SUB"))
      (spit (io/file dir "SUB" "BK.cpy") "           DISPLAY \"FROM SUB\".\n")
      (is (= "FROM LIB\n" (run-capturing (c/compile-source (program [] "    COPY BK IN MYLIB.")
                                                           {:copy-paths [dir] :copy-libs {"MYLIB" [lib]}}) "")))
      (is (= "FROM SUB\n" (run-capturing (c/compile-source (program [] "    COPY BK IN SUB.") {:copy-paths [dir]}) "")))))
  (testing "DB2's DCLGEN members (.dcl) are found by EXEC SQL INCLUDE"
    (is (= "0\n" (run-with-books {"DCLT.dcl" "       01 DCLT. 05 T-ID PIC 9.\n"}
                                 ["EXEC SQL INCLUDE DCLT END-EXEC."] "    DISPLAY T-ID."))))
  (testing "recursive COPY is reported"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Recursive COPY"
                          (run-with-books {"a.cpy" "           COPY B.\n" "b.cpy" "           COPY A.\n"} [] "    COPY A.")))))

(defn- warnings-of [src]
  (map (juxt :line :message) (:warnings (preprocess-source src))))

(deftest column-72-warnings
  (testing "code past column 72 in a modern (no sequence numbers) file"
    (is (= [[2 "text after column 72 is ignored: \"+ 2\""]]
           (warnings-of (str "       IDENTIFICATION DIVISION.\n"
                             "           COMPUTE X = X + 1" (apply str (repeat 44 " ")) "+ 2\n")))))
  (testing "card-style files may use the identification area, columns 73-80"
    (is (empty? (warnings-of (str "000100 IDENTIFICATION DIVISION." (apply str (repeat 41 " ")) "CARD0001\n")))))
  (testing "anything past column 80 is always reported"
    (is (= [1] (map first (warnings-of (str "000100 PROGRAM-ID. X." (apply str (repeat 51 " ")) "CARD0001 extra\n"))))))
  (testing "comment lines may be as long as they like"
    (is (empty? (warnings-of (str "      * " (apply str (repeat 100 "x")) "\n")))))
  (testing "a literal cut at column 72 without a continuation line"
    (is (= [2] (map first (filter #(str/starts-with? (second %) "literal is not closed")
                                  (warnings-of (str "       PROCEDURE DIVISION.\n"
                                                    "           DISPLAY \"" (apply str (repeat 70 "a")) "\"\n"
                                                    "           STOP RUN.\n")))))))
  (testing "a properly continued literal is fine"
    (is (empty? (warnings-of (slurp "examples/greet.cbl")))))
  (testing "warnings travel with compile errors"
    (let [e (try (c/compile-source (str "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. W.\n"
                                        "       PROCEDURE DIVISION.\n"
                                        "           DISPLAY \"" (apply str (repeat 70 "a")) "\".\n"))
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= [4 4] (map :line (:warnings (ex-data e))))))))

(deftest literal-continued-over-several-lines
  (let [cols (fn [ind s] (str "      " ind s))
        src (str/join "\n" [(cols " " "PROCEDURE DIVISION.")
                            (cols " " (str "    DISPLAY \"" (apply str (repeat 52 "a"))))
                            (cols "-" (str "    \"" (apply str (repeat 56 "b"))))
                            (cols "*" " a comment between continuation lines")
                            (cols "-" "    \"cc\".")])]
    (testing "each continuation resumes after column 72 of the line before it"
      (is (= (str "DISPLAY \"" (apply str (repeat 52 "a")) (apply str (repeat 56 "b")) "    cc\".")
             (str/trim (first (filter #(str/includes? % "DISPLAY") (str/split-lines (:text (preprocess-source src)))))))))))

(deftest examples-compile-without-warnings
  (doseq [f (.listFiles (io/file "examples"))
          :let [path (str f)]
          :when (str/ends-with? path ".cbl")]
    (is (empty? (:warnings (c/compile-file path))) path)))

(deftest replace-statement
  (testing "applies only to the text after it, until REPLACE OFF"
    (is (= "ONE\nTWO\nONE\n"
           (run-src (program ["01 A PIC X(3) VALUE \"ONE\"." "01 B PIC X(3) VALUE \"TWO\"."]
                             "    DISPLAY A"
                             "    REPLACE ==A== BY ==B==."
                             "    DISPLAY A"
                             "    REPLACE OFF."
                             "    DISPLAY A.")))))
  (testing "a new REPLACE cancels the previous one; ALSO stacks, LAST OFF pops"
    (is (= "B\nC\nC\nD\n"
           (run-src (program ["01 A PIC X VALUE \"A\"." "01 B PIC X VALUE \"B\"." "01 C PIC X VALUE \"C\"."
                              "01 D PIC X VALUE \"D\"."]
                             "    REPLACE ==A== BY ==B==."
                             "    DISPLAY A"
                             "    REPLACE ==A== BY ==C==."
                             "    DISPLAY A"
                             "    REPLACE ALSO ==SHOW== BY ==DISPLAY==."
                             "    SHOW A"
                             "    REPLACE LAST OFF."
                             "    REPLACE ==A== BY ==D==."
                             "    DISPLAY A.")))))
  (testing "applies to copybook text, after COPY REPLACING"
    (is (= "42\n"
           (run-with-books {"num.cpy" "       01 :P:-N PIC 99 VALUE :V:.\n"}
                           ["REPLACE ==:V:== BY ==42==."
                            "COPY NUM REPLACING ==:P:== BY ==X==."]
                           "    DISPLAY X-N."))))
  (testing "line numbers are unchanged by REPLACE"
    (let [e (try (c/compile-source (program ["01 X PIC 9."]
                                            "    REPLACE ==X== BY ==Y==."
                                            "    DISPLAY"
                                            "      X."))
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (re-find #"Undefined data item Y" (ex-message e)))
      (is (= 8 (:line (:origin (ex-data e)))))))
  (testing "malformed REPLACE is reported"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"REPLACE needs at least one"
                          (c/compile-source (program [] "    REPLACE ."))))))

(defn- keyed-program
  "Free-format program with file F, whose FD has the given clauses and record lines."
  [path select fd-clauses records data & proc]
  (str/join "\n" (concat [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                          "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                          (str "    SELECT F ASSIGN TO \"" path "\" " select ".")
                          "DATA DIVISION." "FILE SECTION." (str "FD F " fd-clauses ".")]
                         records ["WORKING-STORAGE SECTION."] data ["PROCEDURE DIVISION."] proc)))

(deftest record-is-varying
  (testing "DEPENDING ON sets the length written and receives the length read; a length out of range is status 44"
    (let [path (temp-path ".dat")]
      (is (= "44\n3 ABC|5 DEFGH|\n"
             (run-src (keyed-program path "FILE STATUS IS FS"
                                     "RECORD IS VARYING IN SIZE FROM 2 TO 5 CHARACTERS DEPENDING ON LEN"
                                     ["01 R PIC X(5)."] ["01 FS PIC XX." "01 LEN PIC 9."]
                                     "    OPEN OUTPUT F"
                                     "    MOVE \"ABCXX\" TO R MOVE 3 TO LEN WRITE R"
                                     "    MOVE 1 TO LEN WRITE R DISPLAY FS"
                                     "    MOVE \"DEFGH\" TO R MOVE 5 TO LEN WRITE R CLOSE F"
                                     "    OPEN INPUT F MOVE 0 TO LEN"
                                     "    READ F DISPLAY LEN \" \" R(1:LEN) \"|\" WITH NO ADVANCING"
                                     "    READ F DISPLAY LEN \" \" R(1:LEN) \"|\" CLOSE F."))))))
  (testing "without DEPENDING ON, each record is as long as the record description written"
    (let [path (temp-path ".dat")]
      (is (= "00 00\n"
             (run-src (keyed-program path "ORGANIZATION RELATIVE FILE STATUS IS FS"
                                     "RECORD VARYING 2 TO 5"
                                     ["01 R PIC X(5)." "01 R-SHORT PIC XX."] ["01 FS PIC XX."]
                                     "    OPEN OUTPUT F WRITE R-SHORT FROM \"AB\" DISPLAY FS \" \" WITH NO ADVANCING"
                                     "    WRITE R FROM \"CDEFG\" DISPLAY FS CLOSE F.")))))))

(deftest missing-optional-file
  (testing "an OPTIONAL file that is not there opens with 05; a sequential READ is at end (10), a keyed READ finds nothing (23)"
    (let [path (temp-path ".dat")]
      (is (= "05|10|23\n"
             (run-src (str/replace (keyed-program path "ORGANIZATION INDEXED ACCESS DYNAMIC RECORD KEY IS K FILE STATUS IS FS" ""
                                                  ["01 R." "   05 K PIC X." "   05 V PIC X."] ["01 FS PIC XX." "01 S1 PIC XX." "01 S2 PIC XX."]
                                                  "    OPEN INPUT F MOVE FS TO S1"
                                                  "    READ F NEXT AT END CONTINUE END-READ MOVE FS TO S2"
                                                  "    MOVE \"A\" TO K READ F INVALID KEY CONTINUE END-READ"
                                                  "    DISPLAY S1 \"|\" S2 \"|\" FS CLOSE F.")
                                   "SELECT F" "SELECT OPTIONAL F")))))))

(deftest file-status-codes
  (testing "sequential WRITE to an indexed file must ascend by key: 21"
    (is (= "00 21\n"
           (run-src (keyed-program (temp-path ".dat") "ORGANIZATION INDEXED ACCESS SEQUENTIAL RECORD KEY IS K FILE STATUS IS FS" ""
                                   ["01 R." "   05 K PIC X." "   05 V PIC X."] ["01 FS PIC XX." "01 S1 PIC XX."]
                                   "    OPEN OUTPUT F MOVE \"B\" TO K WRITE R MOVE FS TO S1"
                                   "    MOVE \"A\" TO K WRITE R DISPLAY S1 \" \" FS CLOSE F.")))))
  (testing "RECORD CONTAINS 2 TO 5: records keep their length, REWRITE cannot change it (44), and the next REWRITE needs a READ again (43)"
    (is (= "44 43 ABCDE\n"
           (run-src (keyed-program (temp-path ".dat") "FILE STATUS IS FS" "RECORD CONTAINS 2 TO 5 CHARACTERS"
                                   ["01 R5 PIC X(5)." "01 R2 PIC XX."] ["01 FS PIC XX." "01 S1 PIC XX."]
                                   "    OPEN OUTPUT F MOVE \"ABCDE\" TO R5 WRITE R5 CLOSE F"
                                   "    OPEN I-O F READ F MOVE \"XY\" TO R2 REWRITE R2 MOVE FS TO S1"
                                   "    MOVE \"ABCDE\" TO R5 REWRITE R5 DISPLAY S1 \" \" FS \" \" R5 CLOSE F.")))))
  (testing "a sequential READ of a relative record whose number the RELATIVE KEY cannot hold: 14"
    (is (= "9 00 14\n"
           (run-src (keyed-program (temp-path ".dat") "ORGANIZATION RELATIVE ACCESS SEQUENTIAL RELATIVE KEY IS RK FILE STATUS IS FS" ""
                                   ["01 R PIC X."] ["01 FS PIC XX." "01 S1 PIC XX." "01 RK PIC 9."]
                                   "    OPEN OUTPUT F PERFORM 10 TIMES WRITE R END-PERFORM CLOSE F"
                                   "    OPEN INPUT F PERFORM 9 TIMES READ F MOVE FS TO S1 END-PERFORM"
                                   "    READ F DISPLAY RK \" \" S1 \" \" FS CLOSE F."))))))

(deftest start-on-a-partial-key
  (let [path (temp-path ".dat")]
    (is (= "B1 B2 C1|C1|23\n"
           (run-src (keyed-program path "ORGANIZATION INDEXED ACCESS DYNAMIC RECORD KEY IS K FILE STATUS IS FS" ""
                                   ["01 R." "   05 K." "      10 K1 PIC X." "      10 K2 PIC X." "   05 V PIC X."]
                                   ["01 FS PIC XX."]
                                   "    OPEN OUTPUT F"
                                   "    WRITE R FROM \"A1x\" WRITE R FROM \"B1x\" WRITE R FROM \"B2x\" WRITE R FROM \"C1x\""
                                   "    CLOSE F OPEN INPUT F"
                                   "    MOVE \"B\" TO K1 START F KEY IS EQUAL TO K1"
                                   "    READ F NEXT DISPLAY K \" \" WITH NO ADVANCING READ F NEXT DISPLAY K \" \" WITH NO ADVANCING"
                                   "    READ F NEXT DISPLAY K \"|\" WITH NO ADVANCING"
                                   "    MOVE \"B\" TO K1 START F KEY IS GREATER THAN K1 READ F NEXT DISPLAY K \"|\" WITH NO ADVANCING"
                                   "    MOVE \"D\" TO K1 START F KEY NOT LESS THAN K1 DISPLAY FS CLOSE F."))))))

(deftest sequential-rewrite
  (let [path (temp-path ".dat")]
    (is (= "43\nAAAAA|XXXXX|CCCCC\n"
           (run-src (file-program path "FILE STATUS IS FS" ["01 FS PIC XX." "01 A PIC X(5)." "01 B PIC X(5)." "01 C PIC X(5)."]
                                  "    OPEN OUTPUT F"
                                  "    WRITE R FROM \"AAAAA\" WRITE R FROM \"BBBBB\" WRITE R FROM \"CCCCC\""
                                  "    CLOSE F"
                                  "    OPEN I-O F"
                                  "    REWRITE R FROM \"?????\" DISPLAY FS"
                                  "    READ F READ F"
                                  "    REWRITE R FROM \"XXXXX\""
                                  "    CLOSE F"
                                  "    OPEN INPUT F"
                                  "    READ F INTO A READ F INTO B READ F INTO C"
                                  "    DISPLAY A \"|\" B \"|\" C"
                                  "    CLOSE F.")))))
  (testing "keyed verbs are rejected on sequential files"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"DELETE needs a RELATIVE or INDEXED file"
                          (c/compile-source (file-program "x" "" [] "    DELETE F RECORD."))))))

(deftest declaratives
  (let [missing (temp-path ".nope")
        empty-file (doto (temp-path ".dat") (spit ""))]
    (testing "a USE procedure for the file runs instead of aborting, then execution continues"
      (is (= "IN DECLARATIVE\nCONTINUED\n"
             (run-src (file-program missing "" []
                                    "DECLARATIVES."
                                    "F-ERR SECTION."
                                    "    USE AFTER STANDARD ERROR PROCEDURE ON F."
                                    "    DISPLAY \"IN DECLARATIVE\"."
                                    "END DECLARATIVES."
                                    "MAIN SECTION."
                                    "    OPEN INPUT F"
                                    "    DISPLAY \"CONTINUED\""
                                    "    STOP RUN.")))))
    (testing "USE ON INPUT catches end of file when READ has no AT END"
      (is (= "EOF VIA USE\nDONE\n"
             (run-src (file-program empty-file "" []
                                    "DECLARATIVES."
                                    "INPUT-ERR SECTION."
                                    "    USE AFTER ERROR PROCEDURE ON INPUT."
                                    "    DISPLAY \"EOF VIA USE\"."
                                    "END DECLARATIVES."
                                    "MAIN SECTION."
                                    "    OPEN INPUT F READ F"
                                    "    DISPLAY \"DONE\""
                                    "    CLOSE F STOP RUN.")))))
    (testing "an AT END phrase takes precedence over the declarative"
      (is (= "AT END\n"
             (run-src (file-program empty-file "" []
                                    "DECLARATIVES."
                                    "INPUT-ERR SECTION."
                                    "    USE AFTER ERROR PROCEDURE ON INPUT."
                                    "    DISPLAY \"USE\"."
                                    "END DECLARATIVES."
                                    "MAIN SECTION."
                                    "    OPEN INPUT F"
                                    "    READ F AT END DISPLAY \"AT END\" END-READ"
                                    "    CLOSE F STOP RUN.")))))
    (testing "declaratives are never reached by falling through"
      (is (= "MAIN\n"
             (run-src (file-program missing "FILE STATUS IS FS" ["01 FS PIC XX."]
                                    "DECLARATIVES."
                                    "F-ERR SECTION."
                                    "    USE AFTER ERROR PROCEDURE ON F."
                                    "    DISPLAY \"NEVER\"."
                                    "END DECLARATIVES."
                                    "MAIN SECTION."
                                    "    DISPLAY \"MAIN\".")))))))

(deftest sort-semantics
  (let [src (str/join "\n" [">>SOURCE FORMAT FREE"
                            "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                            "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                            "    SELECT S ASSIGN TO \"work\"."
                            "DATA DIVISION." "FILE SECTION."
                            "SD S." "01 SR." "   05 SK PIC S99." "   05 SN PIC X."
                            "WORKING-STORAGE SECTION."
                            "01 DONE PIC X."
                            "PROCEDURE DIVISION."
                            "MAIN."
                            "    SORT S ON ASCENDING KEY SK INPUT PROCEDURE FEED OUTPUT PROCEDURE SHOW"
                            "    SORT S ON DESCENDING KEY SN INPUT PROCEDURE FEED OUTPUT PROCEDURE SHOW"
                            "    STOP RUN."
                            "FEED."
                            "    MOVE 5 TO SK MOVE \"A\" TO SN RELEASE SR"
                            "    MOVE -3 TO SK MOVE \"B\" TO SN RELEASE SR"
                            "    MOVE 5 TO SK MOVE \"C\" TO SN RELEASE SR"
                            "    MOVE 0 TO SK RELEASE SR FROM \"00D\"."
                            "SHOW."
                            "    MOVE \"N\" TO DONE"
                            "    PERFORM UNTIL DONE = \"Y\""
                            "        RETURN S AT END MOVE \"Y\" TO DONE NOT AT END DISPLAY SK SN WITH NO ADVANCING DISPLAY \" \" WITH NO ADVANCING END-RETURN"
                            "    END-PERFORM"
                            "    DISPLAY \"\"."])]
    (is (= "-03B +00D +05A +05C \n+00D +05C -03B +05A \n" (run-src src))
        "signed numeric keys, stable for equal keys, keys chosen per SORT statement")))

(def ^:private interop-src
  (str/join "\n" [">>SOURCE FORMAT FREE"
                   "IDENTIFICATION DIVISION." "PROGRAM-ID. INTEROP."
                   "DATA DIVISION." "WORKING-STORAGE SECTION."
                   "01 RATE PIC 9V999 VALUE 0.05."
                   "01 RUNS PIC 99 VALUE 0."
                   "01 ACCOUNT."
                   "   05 OWNER PIC X(8)."
                   "   05 BALANCE PIC S9(5)V99."
                   "   05 FILLER PIC X(3) VALUE \"---\"."
                   "01 HISTORY."
                   "   05 ENTRY OCCURS 3."
                   "      10 AMOUNT PIC 9(3)."
                   "01 NAME PIC X(5)."
                   "PROCEDURE DIVISION."
                   "    ADD 1 TO RUNS"
                   "    COMPUTE BALANCE ROUNDED = BALANCE * (1 + RATE)"
                   "    DISPLAY OWNER \" \" BALANCE"
                   "    ACCEPT NAME"
                   "    STOP RUN."]))

(deftest repl-interop
  (testing ":options sets compiler switches"
    (let [src (str/join "\n" [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T." "DATA DIVISION."
                              "WORKING-STORAGE SECTION." "01 N PIC 9(5)." "01 B REDEFINES N PIC X(5)."
                              "PROCEDURE DIVISION." "    ACCEPT N DISPLAY B."])]
      (is (= "42   \n" (with-in-str "42\n" (with-out-str (cob/cobol-source src {:options {:accept :characters}})))))))
  (let [p (cob/load-source interop-src)]
    (testing "DISPLAY and ACCEPT follow *out* and *in*"
      (is (= "ada      +00105.00\n"
             (with-in-str "GRACE\n" (with-out-str (cob/run p {:account {:owner "ada" :balance 100}}))))))
    (testing "fields come back as nested data; text is trimmed unless :raw; FILLER is left out"
      (is (= {:rate 0.050M :runs 1M :account {:owner "ada" :balance 105.00M}
              :history {:entry [{:amount 0M} {:amount 0M} {:amount 0M}]} :name "GRACE" :return-code 0M}
             (cob/fields p)))
      (is (= "ada     " (get-in (cob/fields p {:raw true}) [:account :owner]))))
    (testing "storage persists between runs until reset"
      (with-out-str (with-in-str "" (cob/run p)))
      (is (= [2M 110.25M] ((juxt :runs (comp :balance :account)) (cob/fields p))))
      (cob/reset p)
      (is (= [0M 0.00M] ((juxt :runs (comp :balance :account)) (cob/fields p)))))
    (testing "setting fields uses MOVE rules: truncation, scale, tables"
      (cob/set-fields! p {:name "TOOLONGNAME" :rate 1.23456 :history {:entry [{:amount 7} {:amount 1234}]}})
      (is (= ["TOOLO" 1.234M [7M 234M 0M]]
             ((juxt :name :rate #(mapv :amount (:entry (:history %)))) (cob/fields p)))))
    (testing "unknown fields and bad values are rejected"
      (is (thrown-with-msg? IllegalArgumentException #"No field NOPE in ACCOUNT"
                            (cob/set-fields! p {:account {:nope 1}})))
      (is (thrown-with-msg? IllegalArgumentException #"needs a list"
                            (cob/set-fields! p {:history {:entry 1}})))))
  (testing "runtime errors carry the COBOL source line"
    (let [e (try (cob/cobol-source (program ["01 T PIC 9 OCCURS 3." "01 I PIC 9 VALUE 5."]
                                            "    DISPLAY T(I).")
                                   {:file "boom.cbl"})
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (re-find #"subscript 5 out of range" (ex-message e)))
      (is (= {:file "boom.cbl" :line 8} (:origin (ex-data e))))))
  (testing "the Java API works on a plain class"
    (let [p (Program/of (c/load-class (c/compile-source interop-src)))]
      (with-out-str
        (with-in-str ""
          (let [prev (Rt/setConsole (#'cob/console *out* *in*))]
            (try (.run p {"ACCOUNT" {"OWNER" "JAVA" "BALANCE" 200}})
                 (finally (Rt/setConsole prev))))))
      (is (= 210.00M (get-in (into {} (.fields p)) ["ACCOUNT" "BALANCE"]))))))

(defn- programs
  "Several free-format programs in one source, each [program-id data-lines using proc-lines]."
  [& specs]
  (str/join "\n"
            (cons ">>SOURCE FORMAT FREE"
                  (mapcat (fn [[id ws linkage using proc]]
                            (concat ["IDENTIFICATION DIVISION." (str "PROGRAM-ID. " id ".") "DATA DIVISION."
                                     "WORKING-STORAGE SECTION."]
                                    ws
                                    (when (seq linkage) (cons "LINKAGE SECTION." linkage))
                                    [(str "PROCEDURE DIVISION" (when using (str " USING " using)) ".")]
                                    proc
                                    [(str "END PROGRAM " id ".")]))
                          specs))))

(defn- free-source [& lines] (str/join "\n" (cons ">>SOURCE FORMAT FREE" lines)))

(deftest merge-and-same-record-area
  (let [[a b c] (repeatedly 3 #(temp-path ".dat"))
        src (fn [& proc]
              (apply free-source
                     (concat ["IDENTIFICATION DIVISION." "PROGRAM-ID. T." "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION."
                              "FILE-CONTROL." (str "SELECT A ASSIGN TO \"" a "\".") (str "SELECT B ASSIGN TO \"" b "\".")
                              (str "SELECT C ASSIGN TO \"" c "\".") "SELECT S ASSIGN TO \"work\"."
                              "I-O-CONTROL." "    SAME RECORD AREA FOR S, C."
                              "DATA DIVISION." "FILE SECTION." "FD A. 01 AR PIC X." "FD B. 01 BR PIC X."
                              "FD C. 01 CR PIC X." "SD S. 01 SR. 05 K PIC X."
                              "WORKING-STORAGE SECTION." "01 OUT PIC X(5) VALUE SPACES." "01 I PIC 9 VALUE 1."
                              "PROCEDURE DIVISION."]
                             proc)))]
    (testing "MERGE merges the files as they are, rather than sorting their records"
      (is (= "12453\n"
             (run-src (src "    OPEN OUTPUT A B"
                           "    MOVE \"1\" TO AR WRITE AR MOVE \"5\" TO AR WRITE AR MOVE \"3\" TO AR WRITE AR"
                           "    MOVE \"2\" TO BR WRITE BR MOVE \"4\" TO BR WRITE BR CLOSE A B"
                           "    MERGE S ON ASCENDING KEY K USING A B GIVING C"
                           "    OPEN INPUT C"
                           "    PERFORM 5 TIMES READ C MOVE CR TO OUT(I:1) ADD 1 TO I END-PERFORM"
                           "    DISPLAY OUT STOP RUN.")))))
    (testing "SAME RECORD AREA: the files' records share one area"
      (is (= "Q\n" (run-src (src "    MOVE \"Q\" TO CR DISPLAY SR STOP RUN.")))))))

(deftest nested-programs
  (testing "a contained program sees its ancestors' GLOBAL items, unless it declares the name itself"
    (is (= "B2|OWN\nB2|7\n"
           (run-src (free-source
                     "IDENTIFICATION DIVISION." "PROGRAM-ID. OUTER." "DATA DIVISION." "WORKING-STORAGE SECTION."
                     "01 G IS GLOBAL." "   05 G-X PIC XX VALUE \"A1\"." "01 H PIC 9 GLOBAL VALUE 5."
                     "PROCEDURE DIVISION." "    CALL \"INNER\" DISPLAY G-X \"|\" H STOP RUN."
                     "IDENTIFICATION DIVISION." "PROGRAM-ID. INNER." "DATA DIVISION." "WORKING-STORAGE SECTION."
                     "01 H PIC XXX VALUE \"OWN\"."
                     "PROCEDURE DIVISION." "    CALL \"DEEPER\" DISPLAY G-X \"|\" H GOBACK."
                     "IDENTIFICATION DIVISION." "PROGRAM-ID. DEEPER."
                     "PROCEDURE DIVISION." "    MOVE \"B2\" TO G-X MOVE 7 TO H GOBACK."
                     "END PROGRAM DEEPER." "END PROGRAM INNER." "END PROGRAM OUTER.")))))
  (testing "a GLOBAL file is shared, and its I/O errors in a contained program run USE GLOBAL"
    (let [path (temp-path ".dat")]
      (is (= "USE 10|1\n"
             (run-src (free-source
                       "IDENTIFICATION DIVISION." "PROGRAM-ID. OUTER." "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION."
                       "FILE-CONTROL." (str "    SELECT OPTIONAL F ASSIGN TO \"" path "\" FILE STATUS IS FS.")
                       "DATA DIVISION." "FILE SECTION." "FD F GLOBAL." "01 R PIC X."
                       "WORKING-STORAGE SECTION." "01 FS PIC XX." "01 N PIC 9 GLOBAL VALUE 0."
                       "PROCEDURE DIVISION." "DECLARATIVES." "D SECTION." "    USE GLOBAL AFTER ERROR PROCEDURE ON INPUT."
                       "D1. DISPLAY \"USE \" FS \"|\" WITH NO ADVANCING ADD 1 TO N." "END DECLARATIVES."
                       "M SECTION." "M1. CALL \"INNER\" DISPLAY N STOP RUN."
                       "IDENTIFICATION DIVISION." "PROGRAM-ID. INNER."
                       "PROCEDURE DIVISION." "    OPEN INPUT F READ F CLOSE F GOBACK."
                       "END PROGRAM INNER." "END PROGRAM OUTER."))))))
  (testing "IS INITIAL: each CALL starts from the initial values"
    (is (= "1\n1\n"
           (run-src (free-source
                     "IDENTIFICATION DIVISION." "PROGRAM-ID. MAIN." "PROCEDURE DIVISION." "    CALL \"CNT\" CALL \"CNT\" STOP RUN."
                     "END PROGRAM MAIN."
                     "IDENTIFICATION DIVISION." "PROGRAM-ID. CNT IS INITIAL PROGRAM." "DATA DIVISION." "WORKING-STORAGE SECTION."
                     "01 N PIC 9 VALUE 0." "PROCEDURE DIVISION." "    ADD 1 TO N DISPLAY N GOBACK." "END PROGRAM CNT."))))))

(deftest call-and-linkage
  (testing "BY REFERENCE shares the caller's storage, BY CONTENT passes a copy, groups keep their layout"
    (is (= "ADA-X|7|BOB|+0003\n"
           (run-src (programs ["MAIN" ["01 REC." "   05 NM PIC X(5) VALUE \"ADA\"." "   05 QTY PIC 9 VALUE 6."
                                       "01 OTH PIC X(3) VALUE \"BOB\"."] nil nil
                               ["    CALL \"SUB\" USING REC BY CONTENT OTH"
                                "    DISPLAY NM \"|\" QTY \"|\" OTH \"|\" RETURN-CODE."]]
                              ["SUB" [] ["01 L-REC." "   05 L-NM PIC X(5)." "   05 L-QTY PIC 9." "01 L-OTHER PIC X(3)."]
                               "L-REC L-OTHER"
                               ["    MOVE \"-X\" TO L-NM(4:2) ADD 1 TO L-QTY"
                                "    MOVE \"ZZZ\" TO L-OTHER MOVE 3 TO RETURN-CODE"
                                "    GOBACK."]])))))
  (testing "WORKING-STORAGE persists between calls until CANCEL; CALL by identifier"
    (is (= "1\n2\n1\n"
           (run-src (programs ["MAIN" ["01 PGM PIC X(8) VALUE \"COUNTER\"."] nil nil
                               ["    CALL PGM CALL \"COUNTER\" CANCEL \"COUNTER\" CALL PGM."]]
                              ["COUNTER" ["01 N PIC 9 VALUE 0."] nil nil
                               ["    ADD 1 TO N DISPLAY N EXIT PROGRAM."]])))))
  (testing "STOP RUN in a called program ends the whole run"
    (is (= "IN SUB\n"
           (run-src (programs ["MAIN" [] nil nil ["    CALL \"SUB\" DISPLAY \"NOT REACHED\"."]]
                              ["SUB" [] nil nil ["    DISPLAY \"IN SUB\" STOP RUN."]])))))
  (testing "ON EXCEPTION when the program cannot be found; otherwise a runtime error"
    (is (= "MISSING\nFOUND\n"
           (run-src (programs ["MAIN" [] nil nil
                               ["    CALL \"NOPE\" ON EXCEPTION DISPLAY \"MISSING\" END-CALL"
                                "    CALL \"SUB\" ON EXCEPTION DISPLAY \"MISSING\""
                                "        NOT ON EXCEPTION DISPLAY \"FOUND\" END-CALL."]]
                              ["SUB" [] nil nil ["    GOBACK."]]))))
    (let [e (try (cob/cobol-source (programs ["MAIN" [] nil nil ["    CALL \"NOPE\"."]]))
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (re-find #"CALL \"NOPE\": program not found" (ex-message e)))))
  (testing "an EXTERNAL record is shared by name between programs, without being passed"
    (is (= "ZZ|0011|ZZ\n"
           (run-src (programs ["MAIN" ["01 EXT-T1 IS EXTERNAL." "   05 E-X PIC XX." "   05 E-N PIC 9(4)." "01 W PIC 9."] nil nil
                               ["    MOVE \"AA\" TO E-X MOVE 1 TO E-N"
                                "    CALL \"SUB\" DISPLAY E-X \"|\" E-N \"|\" WITH NO ADVANCING CALL \"SHOW\"."]]
                              ["SUB" ["01 EXT-T1 EXTERNAL." "   05 S-X PIC XX." "   05 S-N PIC 9(4)."] nil nil
                               ["    MOVE \"ZZ\" TO S-X ADD 10 TO S-N GOBACK."]]
                              ["SHOW" ["01 EXT-T1 IS EXTERNAL PIC X(6)."] nil nil
                               ["    DISPLAY EXT-T1(1:2) GOBACK."]])))))
  (testing "an EXTERNAL file is one file, with one record area, for every program that declares it"
    (let [path (temp-path ".dat")
          sel (str "SELECT F ASSIGN TO \"" path "\".")
          prog (fn [id ws proc]
                 (concat ["IDENTIFICATION DIVISION." (str "PROGRAM-ID. " id ".") "ENVIRONMENT DIVISION."
                          "INPUT-OUTPUT SECTION." "FILE-CONTROL." sel "DATA DIVISION." "FILE SECTION."
                          "FD F IS EXTERNAL." "01 R PIC XX." "WORKING-STORAGE SECTION."]
                         ws ["PROCEDURE DIVISION."] proc [(str "END PROGRAM " id ".")]))]
      (is (= "AB|CD\n"
             (run-src (apply free-source
                             (concat (prog "MAIN" ["01 A PIC XX."]
                                           ["    OPEN OUTPUT F MOVE \"AB\" TO R WRITE R CALL \"SUB\" CLOSE F"
                                            "    OPEN INPUT F READ F MOVE R TO A READ F DISPLAY A \"|\" R STOP RUN."])
                                     (prog "SUB" [] ["    MOVE \"CD\" TO R WRITE R GOBACK."]))))))))
  (testing "a LINKAGE 01 that REDEFINES another shares the caller's argument"
    (is (= "4\n"
           (run-src (programs ["MAIN" ["01 A PIC 9 VALUE 4." "01 B PIC 9."] nil nil ["    CALL \"SUB\" USING A B DISPLAY B."]]
                              ["SUB" [] ["01 L-A PIC 9." "01 L-A1 REDEFINES L-A PIC 9." "01 L-B PIC 9."] "L-A L-B"
                               ["    MOVE L-A1 TO L-B GOBACK."]])))))
  (testing "a program with a LINKAGE SECTION also runs on its own, on its own storage"
    (let [p (cob/load-source (programs ["DOUBLE" [] ["01 L-N PIC 99."] "L-N" ["    COMPUTE L-N = L-N * 2."]]))]
      (cob/run p {:l-n 21})
      (is (= 42M (:l-n (cob/fields p))))))
  (testing "CALL compiles NAME.cbl from the call path on first use"
    (let [dir (doto (io/file (System/getProperty "java.io.tmpdir") (str "jobol-call-" (System/nanoTime))) .mkdirs)]
      (spit (io/file dir "greeter.cbl") (programs ["GREETER" [] ["01 WHO PIC X(5)."] "WHO" ["    DISPLAY \"HI \" WHO."]]))
      (is (= "HI GRACE\n"
             (with-out-str (cob/cobol-source (programs ["MAIN" [] nil nil ["    CALL \"GREETER\" USING \"GRACE\"."]])
                                             {:call-paths [(str dir)]}))))))
  (testing "PROCEDURE DIVISION USING names LINKAGE items only"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"USING X: not a 01/77 item of the LINKAGE SECTION"
                          (c/compile-source (programs ["P" ["01 X PIC 9."] nil "X" ["    GOBACK."]]))))))

(defn- screen-program [ws & proc]
  (str/join "\n" (concat [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. SCR."
                          "DATA DIVISION." "WORKING-STORAGE SECTION."]
                         ws ["PROCEDURE DIVISION."] proc)))

(deftest screen-io
  (testing "positions: AT LLCC / LLLCCC, LINE and COL with identifiers, several items per DISPLAY"
    (is (= ["X" "" "  AB    C" "" "    D"]
           (-> (cob/run-screens (cob/load-source (screen-program ["01 L PIC 99 VALUE 5." "01 C PIC 999 VALUE 5."]
                                                                 "    DISPLAY \"X\" AT 0101 \"A\" AT 0303 \"B\" AT 003004"
                                                                 "            \"C\" LINE 3 COL 9 WITH HIGHLIGHT FOREGROUND-COLOR 2"
                                                                 "    DISPLAY \"D\" AT LINE L COLUMN C."))
                               [])
               last str/split-lines))))
  (testing "BLANK SCREEN and ERASE EOL clear what was there"
    (is (= "NEW  KEEP"
           (last (cob/run-screens (cob/load-source (screen-program []
                                                                   "    DISPLAY \"OLD STUFF\" AT 0201 \"KEEP\" AT 0306"
                                                                   "    DISPLAY \"NEW\" AT 0101 WITH BLANK SCREEN \"KEEP\" AT 0106."))
                                  [])))))
  (testing "ACCEPT AT: numbers with sign and decimals, truncation, UPDATE, SECURE, PROMPT"
    (let [p (cob/load-source (screen-program ["01 AMT PIC S9(3)V99 VALUE 1.5." "01 NM PIC X(4) VALUE \"ADA\"."
                                              "01 PW PIC X(6)." "01 KEEP PIC 99 VALUE 42."]
                                             "    ACCEPT AMT AT 0101 WITH UPDATE"
                                             "    ACCEPT NM AT 0201"
                                             "    ACCEPT PW AT 0301 WITH SECURE"
                                             "    ACCEPT KEEP AT 0401 WITH UPDATE PROMPT \".\"."))
          screens (cob/run-screens p ["-12.34" "GRACEFUL" "s3cret" ""])]
      (is (= {:amt -12.34M :nm "GRAC" :pw "s3cret" :keep 42M}
             (select-keys (cob/fields p) [:amt :nm :pw :keep])))
      (is (= "1.50" (first (str/split-lines (first screens)))) "UPDATE shows the current value as a number")
      (is (= ["-12.34" "GRAC" "******" "42"] (str/split-lines (last screens))))
      (is (= "42" (last (str/split-lines (nth screens 3)))) "the prompt is only drawn past the value")))
  (testing "without a screen, DISPLAY AT prints lines and ACCEPT AT reads lines"
    (is (= "NAME?\nHELLO BOB  \n"
           (run-capturing (c/compile-source (screen-program ["01 NM PIC X(5)."]
                                                            "    DISPLAY \"NAME?\" AT 0101 WITH BLANK SCREEN"
                                                            "    ACCEPT NM AT 0107"
                                                            "    DISPLAY \"HELLO \" NM AT 0201."))
                          "BOB\n"))))
  (testing "the menu example"
    (let [screens (cob/run-screens (cob/load-program "examples/menu.cbl") ["2" "GRACE HOPPER" "" "1" "9"])]
      (is (re-find #"NAME : GRACE HOPPER\s+LIMIT:  1,500.00" (nth screens 4)))
      (is (= "GOODBYE" (last screens))))))

(defn- free-program [ws & proc]
  (str/join "\n" (concat [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                          "DATA DIVISION." "WORKING-STORAGE SECTION."]
                         ws ["PROCEDURE DIVISION."] proc)))

(defn- storage-hex [^Program p from to]
  (let [^bytes ws (.get (.getField (.programClass p) "WS") nil)]
    (str/join " " (map #(format "%02X" (bit-and % 0xFF)) (take (- to from) (drop from ws))))))

(deftest nucleus-corners
  (testing "a group moves as alphanumeric bytes into numeric and edited receivers, without conversion or editing"
    (is (= "12|123ABC \n"
           (run-src (free-program ["01 G." "   05 GA PIC X(3) VALUE \"123\"." "   05 GB PIC XXX VALUE \"ABC\"."
                                   "01 N PIC 99." "01 E PIC 0XXXXX0."]
                                  "    MOVE G TO N MOVE G TO E DISPLAY N \"|\" E.")))))
  (testing "insertion characters in a suppressed field take the fill character"
    (is (= "-***42|    5|0000012\n"
           (run-src (free-program ["01 X PIC -*B*99." "01 Y PIC Z/ZZ9." "01 Z PIC 0009999."]
                                  "    MOVE -42 TO X MOVE 5 TO Y MOVE 12 TO Z DISPLAY X \"|\" Y \"|\" Z.")))))
  (testing "REMAINDER uses the quotient truncated, even when it is stored ROUNDED"
    (is (= "0.315|0.00590\n"
           (run-src (free-program ["01 Q PIC 9V999." "01 R PIC 9V9(5)."]
                                  "    DIVIDE 10 INTO 3.1459 GIVING Q ROUNDED REMAINDER R DISPLAY Q \"|\" R.")))))
  (testing "INSPECT sees a signed DISPLAY item's digits, and keeps its sign"
    (is (= "00|01|-12347\n"
           (run-src (free-program ["01 S PIC S9(5) VALUE -12345." "01 C1 PIC 99 VALUE 0." "01 C2 PIC 99 VALUE 0."]
                                  "    INSPECT S TALLYING C1 FOR ALL \"-\" C2 FOR ALL \"5\""
                                  "    INSPECT S REPLACING ALL \"5\" BY \"7\" DISPLAY C1 \"|\" C2 \"|\" S."))))))

(deftest packed-and-binary-storage
  (let [p (cob/load-source (free-program ["01 P PIC S9(5)V99 COMP-3 VALUE 123.45."
                                          "01 N PIC S9(3) PACKED-DECIMAL VALUE -7."
                                          "01 U PIC 9(4) COMP-3 VALUE 42."
                                          "01 B PIC S9(4) COMP VALUE -2."
                                          "01 W PIC 9(9) BINARY VALUE 100000."
                                          "01 G USAGE COMP-3." "   05 G1 PIC 9." "   05 G2 PIC S99."
                                          "01 R PIC S9(7)V99 COMP-3."]
                                         "    COMPUTE R ROUNDED = P * 3 + N / 2"
                                         "    MOVE 123456 TO B"
                                         "    MOVE -1 TO G2"
                                         "    DISPLAY P \" \" N \" \" U \" \" B \" \" W \" \" R."))]
    (is (= "+00123.45 -007 0042 +3456 000100000 +0000366.85\n" (with-out-str (cob/run p))))
    (testing "byte layouts match IBM: packed nibbles with C/D/F sign, big-endian binary"
      (is (= "00 12 34 5C" (storage-hex p 0 4)))
      (is (= "00 7D" (storage-hex p 4 6)))
      (is (= "00 04 2F" (storage-hex p 6 9)) "unsigned packed uses an F sign nibble")
      (is (= "0D 80" (storage-hex p 9 11)) "COMP truncates to the PICTURE's digits (123456 -> 3456)")
      (is (= "00 01 86 A0" (storage-hex p 11 15)))
      (is (= "0F 00 1D" (storage-hex p 15 18)) "a group's USAGE applies to its items"))
    (testing "fields by name read packed values"
      (is (= {:p 123.45M :n -7M :u 42M :b 3456M :w 100000M :g {:g1 0M :g2 -1M} :r 366.85M}
             (dissoc (cob/fields p) :return-code)))))
  (testing "COMP-5 wraps at the binary size instead of the PICTURE"
    (is (= "-31073\n" (run-src (free-program ["01 C PIC S9(4) COMP-5."] "    MOVE 99999 TO C DISPLAY C."))
           )))
  (testing "INITIALIZE and MOVE ZERO write packed zeros, not character zeros"
    (let [p (cob/load-source (free-program ["01 P PIC S9(3) COMP-3 VALUE 5." "01 Q PIC 9(3) COMP-3 VALUE 5."]
                                           "    INITIALIZE P MOVE ZERO TO Q."))]
      (with-out-str (cob/run p))
      (is (= "00 0C 00 0F" (storage-hex p 0 4)))))
  (testing "floating point usages are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"COMP-1 \(floating point\) is not supported"
                          (c/compile-source (free-program ["01 F PIC 9(3) COMP-1."] "    STOP RUN."))))))

(deftest string-verbs
  (testing "STRING with POINTER continues where it left off; overflow keeps what fits"
    (is (= "AB-CD-E|08|OVERFLOW\n"
           (run-src (free-program ["01 T PIC X(7) VALUE SPACES." "01 P PIC 99 VALUE 1."]
                                  "    STRING \"AB\" \"-\" DELIMITED BY SIZE INTO T WITH POINTER P"
                                  "    STRING \"CD-EFG\" DELIMITED BY SIZE INTO T WITH POINTER P"
                                  "        ON OVERFLOW DISPLAY T \"|\" P \"|OVERFLOW\""
                                  "        NOT ON OVERFLOW DISPLAY \"NO\" END-STRING.")))))
  (testing "UNSTRING: DELIMITED BY ALL, numeric receivers, fixed widths without delimiters"
    (is (= "ONE|0042|3|+0007\nABC|DE\n"
           (run-src (free-program ["01 S PIC X(20) VALUE \"ONE   42  7\"." "01 A PIC X(3)." "01 B PIC 9(4)."
                                   "01 N PIC 9 VALUE 0." "01 C PIC S9(4)." "01 F1 PIC X(3)." "01 F2 PIC X(2)."
                                   "01 R PIC X(7) VALUE \"ABCDEFG\"."]
                                  "    UNSTRING S DELIMITED BY ALL SPACE INTO A B C TALLYING IN N"
                                  "    DISPLAY A \"|\" B \"|\" N \"|\" C"
                                  "    UNSTRING R INTO F1 F2"
                                  "    DISPLAY F1 \"|\" F2.")))))
  (testing "UNSTRING leaves receivers it never reaches alone, and reports leftover text as overflow"
    (is (= "A |ZZ\nP |OVERFLOW\n"
           (run-src (free-program ["01 X PIC X(2)." "01 Y PIC X(2) VALUE \"ZZ\"."
                                   "01 S1 PIC X VALUE \"A\"." "01 S2 PIC X(5) VALUE \"P,Q,R\"."]
                                  "    UNSTRING S1 DELIMITED BY \",\" INTO X Y DISPLAY X \"|\" Y"
                                  "    UNSTRING S2 DELIMITED BY \",\" INTO X"
                                  "        ON OVERFLOW DISPLAY X \"|OVERFLOW\" END-UNSTRING.")))))
  (testing "INSPECT regions: BEFORE/AFTER INITIAL, FIRST, CHARACTERS BY"
    (is (= "*.,1,2,3**|XX-B-A|2\n"
           (run-src (free-program ["01 S PIC X(10) VALUE \"A.,1,2,3,A\"." "01 T PIC X(6) VALUE \"AA-B-A\"."
                                   "01 N PIC 9 VALUE 0."]
                                  "    INSPECT S REPLACING ALL \"A\" BY \"*\" ALL \",\" BY \"*\" AFTER INITIAL \"3\""
                                  "    INSPECT T TALLYING N FOR ALL \"A\" BEFORE INITIAL \"-\""
                                  "    INSPECT T REPLACING CHARACTERS BY \"X\" BEFORE INITIAL \"-\""
                                  "    DISPLAY S \"|\" T \"|\" N.")))))
  (testing "INSPECT on a numeric DISPLAY item works on its digits"
    (is (= "  0042\n"
           (run-src (free-program ["01 N PIC 9(6) VALUE 42." "01 X PIC X(6)."]
                                  "    MOVE N TO X"
                                  "    INSPECT X REPLACING LEADING \"0\" BY SPACE"
                                  "    INSPECT X REPLACING FIRST \" \" BY \" \""
                                  "    DISPLAY X(1:2) N(3:4).")))))
  (testing "functions in expressions, conditions and MOVEs"
    (is (= "HELLO|5|1.5|Y\n"
           (run-src (free-program ["01 W PIC X(10) VALUE \"hello\"." "01 U PIC X(5)." "01 L PIC 9." "01 V PIC 9V9."]
                                  "    MOVE FUNCTION UPPER-CASE(W) TO U"
                                  "    COMPUTE L = FUNCTION LENGTH(FUNCTION TRIM(W))"
                                  "    COMPUTE V = FUNCTION NUMVAL(\"3\") / 2"
                                  "    DISPLAY U \"|\" L \"|\" V \"|\" WITH NO ADVANCING"
                                  "    IF FUNCTION REVERSE(U) = \"OLLEH\" DISPLAY \"Y\" ELSE DISPLAY \"N\" END-IF.")))))
  (testing "a ( after a function name opens its arguments; -5 in the arguments is a literal"
    (is (= "gizzard   |-01|+01|+02|+07|20\n"
           (run-src (free-program ["01 S PIC X(10)." "01 N PIC S99." "01 A PIC 99 VALUE 12."]
                                  "    MOVE FUNCTION LOWER-CASE(\"A\") TO S"
                                  "    MOVE FUNCTION LOWER-CASE(FUNCTION LOWER-CASE(\"giZZard\")) TO S"
                                  "    DISPLAY S \"|\" WITH NO ADVANCING"
                                  "    COMPUTE N = FUNCTION MOD(-11, -5) DISPLAY N \"|\" WITH NO ADVANCING"
                                  "    COMPUTE N = FUNCTION MOD(A - 5, 3) DISPLAY N \"|\" WITH NO ADVANCING"
                                  "    COMPUTE N = FUNCTION ORD(FUNCTION CHAR(2)) DISPLAY N \"|\" WITH NO ADVANCING"
                                  "    COMPUTE N = FUNCTION MAX(A - 5, (A + 1) / 13) DISPLAY N \"|\" WITH NO ADVANCING"
                                  "    DISPLAY FUNCTION CURRENT-DATE(1:2).")))))
  (testing "ALL subscripts in function arguments, and the statistical functions"
    (is (= ["9" "0" "25" "5" "4" "4.5" "9" "2" "5" "9.2" "3.03315" "40" "45" "C" "A"]
           (-> (run-src (free-program ["01 ARR VALUE \"40597\"." "   02 IND PIC 9 OCCURS 5."
                                       "01 GRID VALUE \"123456789\"." "   02 ROW OCCURS 3." "      03 CELL PIC 9 OCCURS 3."
                                       "01 LETTERS VALUE \"BCA\"." "   02 LETTER PIC X OCCURS 3."]
                                      "    DISPLAY FUNCTION MAX(IND(ALL))"
                                      "    DISPLAY FUNCTION MIN(IND(ALL))"
                                      "    DISPLAY FUNCTION SUM(IND(ALL))"
                                      "    DISPLAY FUNCTION MEAN(IND(ALL))"
                                      "    DISPLAY FUNCTION ORD-MAX(IND(ALL))"
                                      "    DISPLAY FUNCTION MIDRANGE(IND(ALL))"
                                      "    DISPLAY FUNCTION RANGE(IND(ALL))"
                                      "    DISPLAY FUNCTION ORD-MIN(IND(ALL))"
                                      "    DISPLAY FUNCTION MEDIAN(IND(ALL))"
                                      "    DISPLAY FUNCTION VARIANCE(IND(ALL))"
                                      "    DISPLAY FUNCTION STANDARD-DEVIATION(IND(ALL))(1:7)"
                                      "    DISPLAY FUNCTION SUM(CELL(ALL, 2) CELL(3, ALL) CELL(1, 1))"
                                      "    DISPLAY FUNCTION SUM(CELL(ALL, ALL))"
                                      "    DISPLAY FUNCTION MAX(LETTER(ALL))"
                                      "    DISPLAY FUNCTION MIN(LETTER(ALL))."))
               str/split-lines))))
  (testing "trigonometric, logarithmic, financial, date and random functions"
    (is (= ["3.14159" "3.14159" "1.0000" "1.0000" "1.0000" "3.0" "120" "0.25" "0.5762" "200"
            "1" "16010101" "146097" "20001231" "2000366" "146097" "0" "Y" "21"]
           (-> (run-src (free-program ["01 P PIC 9V9(5)." "01 R PIC 9V9(4)."
                                       "01 R1 PIC 9V9(9)." "01 R2 PIC 9V9(9)." "01 R3 PIC 9V9(9)."]
                                      "    COMPUTE P = FUNCTION ACOS(-1) DISPLAY P"
                                      "    COMPUTE P = 4 * FUNCTION ATAN(1) DISPLAY P"
                                      "    COMPUTE R ROUNDED = FUNCTION TAN(3.14159265358979 / 4) DISPLAY R"
                                      "    COMPUTE R ROUNDED = FUNCTION LOG(2.718281828459045) DISPLAY R"
                                      "    COMPUTE R ROUNDED = FUNCTION COS(0) * FUNCTION SIN(3.14159265358979 / 2) DISPLAY R"
                                      "    DISPLAY FUNCTION LOG10(1000)"
                                      "    DISPLAY FUNCTION FACTORIAL(5)"
                                      "    DISPLAY FUNCTION ANNUITY(0, 4)"
                                      "    COMPUTE R ROUNDED = FUNCTION ANNUITY(.1, 2) DISPLAY R"
                                      "    DISPLAY FUNCTION PRESENT-VALUE(.1, 110, 121)"
                                      "    DISPLAY FUNCTION INTEGER-OF-DATE(16010101)"
                                      "    DISPLAY FUNCTION DATE-OF-INTEGER(1)"
                                      "    DISPLAY FUNCTION INTEGER-OF-DATE(20001231)"
                                      "    DISPLAY FUNCTION DATE-OF-INTEGER(146097)"
                                      "    DISPLAY FUNCTION DAY-OF-INTEGER(146097)"
                                      "    DISPLAY FUNCTION INTEGER-OF-DAY(2000366)"
                                      "    DISPLAY FUNCTION INTEGER-OF-DATE(20010229)"
                                      "    COMPUTE R1 = FUNCTION RANDOM(5)"
                                      "    COMPUTE R2 = FUNCTION RANDOM"
                                      "    COMPUTE R3 = FUNCTION RANDOM(5)"
                                      "    IF R1 = R3 AND R1 NOT = R2 AND R2 < 1 DISPLAY \"Y\" ELSE DISPLAY \"N\" END-IF"
                                      "    DISPLAY FUNCTION LENGTH(FUNCTION WHEN-COMPILED)."))
               str/split-lines))))
  (testing "ALL subscripts are only allowed in function arguments"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"only allowed in function arguments"
                          (c/compile-source (free-program ["01 T." "   02 E PIC 9 OCCURS 3."] "    DISPLAY E(ALL)."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"OCCURS DEPENDING ON"
                          (c/compile-source (free-program ["01 K PIC 9 VALUE 2." "01 T." "   02 E PIC 9 OCCURS 1 TO 3 DEPENDING ON K."]
                                                          "    DISPLAY FUNCTION SUM(E(ALL)).")))))
  (testing "unknown functions are compile errors"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"FUNCTION FROB is not supported"
                          (c/compile-source (free-program ["01 X PIC 9."] "    COMPUTE X = FUNCTION FROB(1).")))))
  (testing "packed numbers sort by value"
    (is (= "-05 +03 +10 \n"
           (run-src (str/join "\n" [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                                    "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                                    "    SELECT S ASSIGN TO \"w\"." "DATA DIVISION." "FILE SECTION."
                                    "SD S." "01 SR." "   05 K PIC S99 COMP-3."
                                    "WORKING-STORAGE SECTION." "01 D PIC X."
                                    "PROCEDURE DIVISION." "M."
                                    "    SORT S ON ASCENDING KEY K INPUT PROCEDURE FEED OUTPUT PROCEDURE SHOW"
                                    "    DISPLAY \"\" STOP RUN."
                                    "FEED."
                                    "    MOVE 10 TO K RELEASE SR MOVE -5 TO K RELEASE SR MOVE 3 TO K RELEASE SR."
                                    "SHOW."
                                    "    MOVE \"N\" TO D"
                                    "    PERFORM UNTIL D = \"Y\""
                                    "        RETURN S AT END MOVE \"Y\" TO D"
                                    "            NOT AT END DISPLAY K \" \" WITH NO ADVANCING END-RETURN"
                                    "    END-PERFORM."]))))))

(deftest copies-validation-and-input
  (testing "ACCEPT FROM DATE, DAY, DAY-OF-WEEK, TIME and from a mnemonic device name"
    (let [src (str/join "\n" [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T." "ENVIRONMENT DIVISION."
                              "CONFIGURATION SECTION." "SPECIAL-NAMES. SYSIN IS KBD." "DATA DIVISION." "WORKING-STORAGE SECTION."
                              "01 D6 PIC 9(6). 01 D8 PIC X(8). 01 DY PIC 9(5). 01 DY7 PIC 9(7). 01 W PIC 9. 01 T PIC 9(8). 01 L PIC X(5)."
                              "PROCEDURE DIVISION."
                              "    ACCEPT D6 FROM DATE ACCEPT D8 FROM DATE YYYYMMDD ACCEPT DY FROM DAY ACCEPT DY7 FROM DAY YYYYDDD"
                              "    ACCEPT W FROM DAY-OF-WEEK ACCEPT T FROM TIME ACCEPT L FROM KBD"
                              "    DISPLAY D6 \" \" D8 \" \" DY \" \" DY7 \" \" W \" \" T \" [\" L \"]\" STOP RUN."])
          today (java.time.LocalDate/now)
          [_ d6 d8 dy dy7 w t l] (re-matches #"(\d{6}) (\d{8}) (\d{5}) (\d{7}) (\d) (\d{8}) \[(.*)\]\n"
                                             (run-capturing (c/compile-source src) "hello\n"))]
      (is (= (.format today java.time.format.DateTimeFormatter/BASIC_ISO_DATE) d8))
      (is (= (subs d8 2) d6))
      (is (= (format "%04d%03d" (.getYear today) (.getDayOfYear today)) dy7))
      (is (= (subs dy7 2) dy))
      (is (= (str (.getValue (.getDayOfWeek today))) w))
      (is (<= 0 (parse-long (subs t 0 2)) 23))
      (is (= "hello" l))))
  (testing "an item longer than an 80-column input record takes the full records that follow"
    (let [card #(format "%-80s" %)]
      (is (= "[A B CC] [D]\n[E] [F]\n"
             (run-capturing (c/compile-source (free-program ["01 L PIC X(170)." "01 S PIC X(5)." "01 T PIC X(90)."]
                                                            "    ACCEPT L ACCEPT S"
                                                            "    DISPLAY \"[\" L(1:1) L(80:2) L(160:2) L(161:1) \"] [\" S(1:1) \"]\""
                                                            "    ACCEPT T ACCEPT S DISPLAY \"[\" T(1:1) \"] [\" S(1:1) \"]\"."))
                            (str (card "A") "\n" (card "B") "\n" (card "C") "\n" "D\n" "E\n" "F\n"))))))
  (testing "ACCEPT into a numeric item: the accept switch"
    (let [src (free-program ["01 N9 PIC 9(9)." "01 N5 PIC 9(5)." "01 N5-BYTES REDEFINES N5 PIC X(5)." "01 X5 PIC X(5)."]
                            "    ACCEPT N9 ACCEPT N5 ACCEPT X5 DISPLAY N9 \"|\" N5-BYTES \"|\" X5 \"|\".")
          input "0123456789\n42\n42\n"]
      (is (= "012345678|00042|42   |\n" (run-capturing (c/compile-source src) input))
          "truncate-move (GnuCOBOL), the default: cut to the item's size, then moved as a number")
      (is (= "012345678|42   |42   |\n" (run-capturing (c/compile-source src {:options {:accept :characters}}) input))
          "characters (IBM): stored as they are")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Switch accept cannot be sideways \(one of: characters, truncate-move\)"
                            (c/compile-source src {:options {:accept :sideways}})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown compiler switch nosuch"
                            (c/compile-source src {:options {:nosuch :x}})))))
  (testing "ACCEPT FROM a name that is not a mnemonic is an error"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a mnemonic name"
                          (c/compile-source (free-program ["01 X PIC X."] "    ACCEPT X FROM NOWHERE.")))))
  (testing "program-factory copies have separate storage, and separate subprograms"
    (let [dir (doto (io/file (System/getProperty "java.io.tmpdir") (str "jobol-pool-" (System/nanoTime))) .mkdirs)
          main (io/file dir "main.cbl")]
      (spit main (programs ["MAIN" ["01 N PIC 99 VALUE 0."] nil nil ["    ADD 1 TO N CALL \"TICKER\" USING N GOBACK."]]))
      (spit (io/file dir "ticker.cbl") (programs ["TICKER" ["01 CALLS PIC 99 VALUE 0."] ["01 L-N PIC 99."] "L-N"
                                                   ["    ADD 1 TO CALLS COMPUTE L-N = L-N * 10 + CALLS GOBACK."]]))
      (let [make (cob/program-factory (str main))
            a (make)
            b (make)]
        (dotimes [_ 2] (with-out-str (cob/run a)))
        (with-out-str (cob/run b))
        (is (= 22M (:n (cob/fields a))) "copy A, second run: N = 12 * 10 + 2 (its TICKER ran twice), truncated to 99")
        (is (= 11M (:n (cob/fields b))) "copy B's TICKER has its own call count"))))
  (testing "check-fields reports what MOVE would silently lose"
    (let [p (cob/load-source (free-program ["01 REC." "   05 NAME PIC X(5)." "   05 AMT PIC 9(3)V99." "   05 QTY PIC S99."
                                            "01 TAB." "   05 ITEM PIC 9 OCCURS 2."]
                                           "    GOBACK."))]
      (is (= [] (cob/check-fields p {:rec {:name "ADA" :amt 999.99M :qty -5} :tab {:item [1 2]}})))
      (is (= ["REC.NAME: 6 characters, the field holds 5"
              "REC.AMT: 1234.5 has 4 integer digits, the field holds 3"
              "REC.QTY: 1.5 has more than 0 decimal places"
              "TAB.ITEM: 3 items, OCCURS 2"
              "NOPE: no such field"]
             (cob/check-fields p {:rec {:name "GRACEH" :amt 1234.5M :qty 1.5M} :tab {:item [1 2 3]} :nope 1})))
      (is (= ["REC.AMT: -1 is negative, the field is unsigned" "REC.NAME: character 'Ω' is not in Latin-1"]
             (cob/check-fields p {:rec {:amt -1 :name "Ω"}})))))
  (testing "a screen program asking for more input than given stops, with the screens so far"
    (let [e (try (cob/run-screens (cob/load-program "examples/menu.cbl") ["1"])
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :input-exhausted (:type (ex-data e))))
      (is (= {:file "menu.cbl" :line 39} (:origin (ex-data e))) "the ACCEPT that ran dry")
      (is (re-find #"CUSTOMER SHOWN" (last (:screens (ex-data e))))))))

(deftest tables-search-and-odo
  (testing "a signed literal starts a new subscript; a spaced + or - is relative subscripting"
    (is (= "8 1 5 8 2\n"
           (run-src (free-program ["01 GRID VALUE \"123456789\"." "   02 ROW OCCURS 3." "      03 E PIC 9 OCCURS 3."
                                   "01 S1 PIC 9 VALUE 1." "01 S2 PIC 9 VALUE 2."]
                                  "    DISPLAY E(+3 +2) \" \" E (S1  +1) \" \" E(S1 + 1, +2) \" \" E( +3; +2 ) \" \" E(S2 - 1 S2).")))))
  (testing "SEARCH ALL finds every entry of a sorted table and misses every gap"
    (is (= "50 FOUND 51 MISSED\n"
           (run-src (free-program ["01 T. 05 E OCCURS 50 ASCENDING KEY K INDEXED BY X. 10 K PIC 999."
                                   "01 I PIC 999." "01 F PIC 99 VALUE 0." "01 M PIC 99 VALUE 0."]
                                  "    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 50 COMPUTE K(I) = I * 2 END-PERFORM"
                                  "    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 101"
                                  "        SEARCH ALL E AT END ADD 1 TO M WHEN K(X) = I ADD 1 TO F END-SEARCH"
                                  "    END-PERFORM"
                                  "    DISPLAY F \" FOUND \" M \" MISSED\".")))))
  (testing "SEARCH ALL with a condition name on a key, alone or with a relation"
    (is (= "3 2\n"
           (run-src (free-program ["01 T VALUE \"C1B2B3A4\"." "  05 E OCCURS 4 DESCENDING KEY A ASCENDING KEY B INDEXED BY X."
                                   "    10 A PIC X. 88 A-IS-B VALUE \"B\"." "    10 B PIC 9. 88 B-IS-3 VALUE 3."]
                                  "    SEARCH ALL E WHEN A-IS-B (X) AND B-IS-3 (X) DISPLAY X \" \" WITH NO ADVANCING END-SEARCH"
                                  "    SEARCH ALL E WHEN A (X) = \"B\" AND B-IS-3 (X) CONTINUE END-SEARCH"
                                  "    SEARCH ALL E WHEN A-IS-B (X) AND B (X) = 2 DISPLAY X END-SEARCH.")))))
  (testing "SEARCH ALL with a descending major key and an ascending minor key, on a DEPENDING ON table"
    (is (= "B2 AT 3\nNOT FOUND\nNOT FOUND\n"
           (run-src (free-program ["01 T. 05 N PIC 9 VALUE 4."
                                   "    05 E OCCURS 1 TO 5 DEPENDING ON N DESCENDING KEY A ASCENDING KEY B INDEXED BY X."
                                   "       10 A PIC X. 10 B PIC 9."
                                   "01 T-INIT REDEFINES T PIC X(11)."
                                   "01 WA PIC X. 01 WB PIC 9."]
                                  "    MOVE \"4C1B1B2A1A2\" TO T-INIT"
                                  "    MOVE \"B\" TO WA MOVE 2 TO WB PERFORM FIND"
                                  "    MOVE \"A\" TO WA MOVE 2 TO WB PERFORM FIND"
                                  "    MOVE 5 TO N MOVE \"Z\" TO WA PERFORM FIND"
                                  "    STOP RUN."
                                  "FIND."
                                  "    SEARCH ALL E AT END DISPLAY \"NOT FOUND\""
                                  "        WHEN B(X) = WB AND A(X) = WA DISPLAY A(X) B(X) \" AT \" X END-SEARCH.")))
        "with N=4, entry 5 (A2) is outside the table"))
  (testing "SET UP/DOWN BY, SEARCH VARYING one of the table's own indexes, several WHENs, relative subscripts"
    (is (= "2 3 Y\n"
           (run-src (free-program ["01 T. 05 E PIC X OCCURS 5 INDEXED BY I J VALUE \"Q\"."
                                   "01 K USAGE INDEX."]
                                  "    MOVE \"Y\" TO E(3) SET I TO 5 SET I DOWN BY 4 SET J TO 1 SET J UP BY 1"
                                  "    SEARCH E VARYING J WHEN E(J) = \"Z\" DISPLAY \"Z\" WHEN E(J) = \"Y\" SET K TO J END-SEARCH"
                                  "    SUBTRACT 1 FROM K DISPLAY K \" \" J \" \" E(K + 1).")))))
  (testing "fields shows a DEPENDING ON table's current entries"
    (let [p (cob/load-source (free-program ["01 T. 05 N PIC 9 VALUE 2. 05 E PIC 9 OCCURS 0 TO 4 DEPENDING ON N."]
                                           "    GOBACK."))]
      (cob/set-fields! p {:t {:e [1 2 3]}})
      (is (= [1M 2M] (get-in (cob/fields p) [:t :e])))
      (cob/set-fields! p {:t {:n 0}})
      (is (= [] (get-in (cob/fields p) [:t :e])))))
  (testing "a WRITE of a variable record writes the current length"
    (let [path (temp-path ".txt")]
      (run-src (str/join "\n" [">>SOURCE FORMAT FREE" "IDENTIFICATION DIVISION." "PROGRAM-ID. T."
                               "ENVIRONMENT DIVISION." "INPUT-OUTPUT SECTION." "FILE-CONTROL."
                               (str "    SELECT F ASSIGN TO \"" path "\" ORGANIZATION LINE SEQUENTIAL.")
                               "DATA DIVISION." "FILE SECTION." "FD F."
                               "01 R. 05 N PIC 9. 05 V PIC X OCCURS 1 TO 5 DEPENDING ON N."
                               "PROCEDURE DIVISION."
                               "    OPEN OUTPUT F MOVE \"5ABCDE\" TO R WRITE R"
                               "    MOVE 2 TO N WRITE R CLOSE F STOP RUN."]))
      (is (= "5ABCDE\n2AB\n" (slurp path)))))
  (testing "errors"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Only the last item of a record can have OCCURS DEPENDING ON"
                          (c/compile-source (free-program ["01 T. 05 N PIC 9. 05 E PIC X OCCURS 1 TO 3 DEPENDING ON N. 05 Z PIC X."]
                                                          "    GOBACK."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"SEARCH: E needs INDEXED BY"
                          (c/compile-source (free-program ["01 T. 05 E PIC X OCCURS 3."]
                                                          "    SEARCH E WHEN E(1) = \"A\" CONTINUE END-SEARCH."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"WHEN must be KEY = value"
                          (c/compile-source (free-program ["01 T. 05 E OCCURS 3 ASCENDING K INDEXED BY X. 10 K PIC 9. 10 L PIC 9."]
                                                          "    SEARCH ALL E WHEN L(X) = 1 CONTINUE END-SEARCH."))))
    (let [e (try (run-src (free-program ["01 T. 05 N PIC 9 VALUE 7. 05 E PIC X OCCURS 1 TO 3 DEPENDING ON N." "01 C PIC X(3)."]
                                        "    MOVE T TO C."))
                 (catch Exception e e))]
      (is (re-find #"OCCURS DEPENDING ON value 7 out of range 0..3 for E" (str (ex-message e) (some-> e ex-cause ex-message)))))))

(deftest runnable-jar
  (let [jar (temp-path ".jar")
        {:keys [programs missing]} (c/write-jar! [(c/compile-file "examples/payroll.cbl")] jar
                                                 {:call-paths ["examples"]})]
    (is (= ["PAYROLL" "TAX_RATE" "NET_PAY"] programs) "NET-PAY found as examples/netpay.cbl")
    (is (= ["NO_SUCH_PROGRAM"] missing))
    (with-open [jf (java.util.jar.JarFile. ^String jar)]
      (is (= "PAYROLL" (.getValue (.getMainAttributes (.getManifest jf)) "Main-Class")))
      (is (some? (.getEntry jf "jobol/rt/Rt.class")))
      (is (some? (.getEntry jf "NET_PAY.class"))))))

(deftest size-error
  (is (= (str "SIZE 95\nOK 96\nDIV0 96\nROUNDED 0.0\nTRUNC 9.9\nPARTIAL 96 4\nIN IF\nELSE\n")
         (run-src (free-program ["01 A PIC 99 VALUE 95." "01 B PIC 9V9 VALUE 0." "01 Z PIC 9 VALUE 0."]
                                "    ADD 10 TO A ON SIZE ERROR DISPLAY \"SIZE \" A"
                                "      NOT ON SIZE ERROR DISPLAY \"OK\" END-ADD"
                                "    ADD 1 TO A SIZE ERROR DISPLAY \"SIZE\" NOT SIZE ERROR DISPLAY \"OK \" A END-ADD"
                                "    DIVIDE Z INTO A ON SIZE ERROR DISPLAY \"DIV0 \" A."
                                "    COMPUTE B ROUNDED = 9.96 ON SIZE ERROR DISPLAY \"ROUNDED \" B."
                                "    COMPUTE B = 9.96 ON SIZE ERROR DISPLAY \"X\" NOT ON SIZE ERROR DISPLAY \"TRUNC \" B."
                                "    ADD 4 TO A Z ON SIZE ERROR DISPLAY \"PARTIAL \" A \" \" Z."
                                "    IF A > 0 ADD 10 TO A ON SIZE ERROR DISPLAY \"IN IF\" ELSE DISPLAY \"NO\"."
                                "    IF A = 0 ADD 1 TO A ON SIZE ERROR DISPLAY \"NO\" ELSE DISPLAY \"ELSE\"."))))
  (testing "a numeric-edited receiver is checked against its digit positions"
    (is (= "SIZE\n 9.50\n"
           (run-src (free-program ["01 E PIC Z9.99." "01 E2 PIC $$9.99."]
                                  "    COMPUTE E = 100 ON SIZE ERROR DISPLAY \"SIZE\" END-COMPUTE"
                                  "    COMPUTE E = 9.5 ON SIZE ERROR DISPLAY \"NO\" END-COMPUTE DISPLAY E.")))))
  (testing "the result is computed once, before any receiver changes"
    (is (= "05 08 05|08 06\n"
           (run-src (free-program ["01 A PIC 99 VALUE 10." "01 B PIC 99." "01 C PIC 99." "01 D PIC 99 VALUE 2."]
                                  "    DIVIDE 2 INTO A GIVING B A C ON SIZE ERROR DISPLAY \"NO\" END-DIVIDE"
                                  "    MOVE 4 TO A ADD A TO A D DISPLAY B \" \" A \" \" C \"|\" A \" \" D.")))))
  (testing "without the phrase, high-order digits are truncated as before"
    (is (= "05\n" (run-src (free-program ["01 A PIC 99 VALUE 95."] "    ADD 10 TO A DISPLAY A."))))))

(deftest data-clauses
  (testing "INITIALIZE: alphanumeric-edited items get their insertions, FILLER is kept, REPLACING changes only the categories named"
    (is (= "[     /  ][000000][  $0.00][          ][Z]\n[     /  ][001234][  $0.00][AAAAAA    ][QQ][ZZ][-]\n"
           (run-src (free-program ["01 G." "  03 E PIC XXBXX/XX." "  03 N PIC 9(6)." "  03 NE PIC $(3)9.99." "  03 A PIC A(10)."
                                   "  03 T OCCURS 2. 05 X PIC XX." "  03 FILLER PIC X."
                                   "01 R REDEFINES G PIC X(36)." "01 V PIC 9(4) VALUE 1234."]
                                  "    MOVE ALL \"Z\" TO G INITIALIZE G"
                                  "    DISPLAY \"[\" E \"][\" N \"][\" NE \"][\" A \"][\" R(36:1) \"]\" MOVE \"-\" TO R(36:1)"
                                  "    MOVE \"QQ\" TO X(1) MOVE \"ZZ\" TO X(2) MOVE ALL \"*\" TO A"
                                  "    INITIALIZE G REPLACING NUMERIC DATA BY V ALPHABETIC BY \"AAAAAA\""
                                  "    INITIALIZE X(2) REPLACING ALPHANUMERIC BY \"ZZ\""
                                  "    DISPLAY \"[\" E \"][\" N \"][\" NE \"][\" A \"][\" X(1) \"][\" X(2) \"][\" R(36:1) \"]\".")))))
  (testing "an alphanumeric VALUE on a numeric DISPLAY item is stored as characters; not on a binary one"
    (is (= "007 8\n"
           (run-src (free-program ["77 D PIC 999 VALUE \"007\"."]
                                  "    DISPLAY D \" \" WITH NO ADVANCING ADD 1 TO D DISPLAY D(3:1)."))))
    (is (= "Y\n"
           (run-src (free-program ["01 S PIC 9(5) VALUE ZERO." "01 R PIC 9(9) BLANK ZERO."]
                                  "    MOVE S TO R IF R = \"         \" AND S = \"00000\" DISPLAY \"Y\"."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Alphanumeric VALUE for numeric item B"
                          (c/compile-source (free-program ["77 B PIC 99 COMP VALUE \"07\"."] "    STOP RUN.")))))
  (testing "P in edited and unstored pictures; a picture that ends in a period"
    (is (= "[ 12][123.] Q\n"
           (run-src (free-program ["01 A PIC 999PP VALUE 01200." "01 E PIC ZZZPP." "01 Q PIC P VALUE ZERO."
                                   "01 D PIC 999.."]
                                  "    MOVE A TO E MOVE 123 TO D"
                                  "    DISPLAY \"[\" E \"][\" D \"]\" WITH NO ADVANCING"
                                  "    IF Q = 0 DISPLAY \" Q\".")))))
  (testing "USAGE INDEX on a group applies to its elementary items"
    (is (= "4 7\n"
           (run-src (free-program ["01 G USAGE IS INDEX." "  02 I1." "  02 I2 USAGE INDEX."]
                                  "    SET I1 TO 4 SET I2 TO 7 SET I1 I2 UP BY 0"
                                  "    IF I1 = 4 AND I2 = 7 DISPLAY \"4 7\".")))))
  (testing "a period in a value list is a decimal point, not the end of the entry"
    (is (= "Y\n"
           (run-src (free-program ["77 N PIC 9V99 VALUE .11." "    88 C VALUE .01, .11, .21 .81."]
                                  "    IF C DISPLAY \"Y\".")))))
  (testing "SIGN LEADING / TRAILING, SEPARATE or not, also inherited from a group"
    (is (= "-05|05-|p5|-3\n-04 -04 +01 Y\n"
           (run-src (free-program ["01 G1." "  05 L PIC S99 SIGN LEADING SEPARATE CHARACTER."
                                   "01 G2." "  05 T PIC S99 SIGN IS TRAILING SEPARATE."
                                   "01 G3." "  05 O PIC S99 LEADING."
                                   "01 G4 SIGN LEADING SEPARATE." "  05 X PIC S9."]
                                  "    MOVE -5 TO L T O MOVE -3 TO X"
                                  "    DISPLAY G1 \"|\" G2 \"|\" G3 \"|\" G4"
                                  "    ADD 1 TO L T COMPUTE O = O + 6"
                                  "    DISPLAY L \" \" T \" \" O \" \" WITH NO ADVANCING"
                                  "    IF L IS NUMERIC AND T IS NUMERIC AND O NUMERIC AND G2 NOT NUMERIC DISPLAY \"Y\"."))))
    (is (= 3 (:size (first (get-in (data/analyze [{:level 1 :name "A" :pic "S99" :sign {:leading true :separate true}}])
                                   [:by-name "A"]))))))
  (testing "JUSTIFIED RIGHT and BLANK WHEN ZERO"
    (is (= "[   AB][CDEFG][   ][      ][005][  5.00][AB]\n"
           (run-src (free-program ["01 J PIC X(5) JUST RIGHT." "01 K PIC X(5) JUSTIFIED."
                                   "01 B PIC 9(3) BLANK WHEN ZERO." "01 E PIC ZZ9.99 BLANK ZERO."
                                   "01 B2 PIC 9(3) BLANK WHEN ZEROS." "01 E2 PIC ZZ9.99 BLANK WHEN ZERO."
                                   "01 J2 PIC X(5) JUSTIFIED RIGHT."]
                                  "    MOVE \"AB\" TO J MOVE \"ABCDEFG\" TO K MOVE 0 TO B E MOVE 5 TO B2 E2"
                                  "    MOVE \"ABC\" TO J2(1:2)"
                                  "    DISPLAY \"[\" J \"][\" K \"][\" B \"][\" E \"][\" B2 \"][\" E2 \"][\" J2(1:2) \"]\".")))))
  (testing "P scaling positions"
    (is (= "12000 12001 +.0012 12000 \n"
           (run-src (free-program ["01 P1 PIC 99PPP." "01 P2 PIC SVPP99." "01 P3 PIC SP(2)99." "01 N PIC 9(5)."
                                   "01 X PIC X(6)."]
                                  "    MOVE 12345 TO P1 MOVE .00123 TO P2 MOVE .0012 TO P3"
                                  "    COMPUTE N = P1 + 1 MOVE P1 TO X"
                                  "    IF P2 = P3 DISPLAY P1 \" \" N \" \" P2 \" \" X.")))))
  (testing "alphanumeric editing and SYNCHRONIZED"
    (is (= "AB CD/EF|0A\n"
           (run-src (free-program ["01 AE PIC XXBXX/XX." "01 A0 PIC 0X." "01 S PIC 9(4) COMP SYNC LEFT."]
                                  "    MOVE \"ABCDEF\" TO AE MOVE \"AB\" TO A0 DISPLAY AE \"|\" A0."))))))

(deftest goto-depending-on
  (is (= "b\nnone\na\n"
         (run-src (program ["01 K PIC 9."]
                           "    MOVE 2 TO K PERFORM T THRU T-X"
                           "    MOVE 5 TO K PERFORM T THRU T-X"
                           "    MOVE 1 TO K PERFORM T THRU T-X"
                           "    STOP RUN."
                           "T. GO TO A B C DEPENDING ON K."
                           "    DISPLAY \"none\" GO TO T-X."
                           "A. DISPLAY \"a\" GO TO T-X."
                           "B. DISPLAY \"b\" GO TO T-X."
                           "C. DISPLAY \"c\"."
                           "T-X. EXIT."))))
  (testing "paragraph and section names may be all digits"
    (is (= "4\n01\n"
           (run-src (program ["01 K PIC 9 VALUE 2."]
                             "    GO TO 3 4 5 DEPENDING ON K."
                             "3. DISPLAY \"3\"."
                             "4. DISPLAY \"4\" PERFORM 01."
                             "    STOP RUN."
                             "5. DISPLAY \"5\"."
                             "01. DISPLAY \"01\"."))))
  (testing "ALTER changes where a paragraph's GO TO goes; STOP literal shows the literal"
    (let [src (free-program ["01 K PIC 9."]
                            "M. PERFORM SW THRU SW-X ALTER G TO PROCEED TO B PERFORM SW THRU SW-X"
                            "   ALTER G TO A, H TO H3 PERFORM SW THRU SW-X PERFORM H2 THRU H2-X"
                            "   STOP \"PAUSE\" STOP RUN."
                            "SW. GO TO G."
                            "G. GO TO A."
                            "A. DISPLAY \"A\" GO TO SW-X."
                            "B. DISPLAY \"B\"."
                            "SW-X. EXIT."
                            "H2. GO TO H."
                            "H. GO TO."
                            "H3. DISPLAY \"H3\"."
                            "H2-X. EXIT.")
          p (c/compile-source src)]
      (is (= "A\nB\nA\nH3\nPAUSE\n" (run-capturing p "")))
      (is (= "A\nB\nA\nH3\nPAUSE\n" (run-capturing p "")) "a new run starts with nothing ALTERed")))
  (testing "a GO TO with no procedure name that was never ALTERed is an error"
    (is (re-find #"not ALTERed"
                 (try (run-src (free-program [] "M. GO TO H." "H. GO TO." "N. ALTER H TO N."))
                      (catch java.lang.reflect.InvocationTargetException e (.getMessage (.getCause e))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"needs an ALTER"
                          (c/compile-source (free-program [] "M. GO TO.")))))
  (testing "a paragraph name may be qualified by its section"
    (is (= "s2 s1 s2\n"
           (run-src (program ["01 K PIC 9 VALUE 0."]
                             "M SECTION."
                             "    PERFORM P OF S2 PERFORM P IN S1 GO TO P OF S2."
                             "S1 SECTION."
                             "P. DISPLAY \"s1 \" WITH NO ADVANCING."
                             "S2 SECTION."
                             "P. ADD 1 TO K IF K = 1 DISPLAY \"s2 \" WITH NO ADVANCING"
                             "    ELSE DISPLAY \"s2\" STOP RUN.")))))))

(deftest corresponding
  (is (= (str "ABC  507012-0\n" "ABC  514024-0\n" "ABC  507012-0\n" "SE\n" "ABC  599024-0\n")
         (run-src (program ["01 A."
                            "   05 X PIC 99 VALUE 12."
                            "   05 Y PIC X(3) VALUE \"ABC\"."
                            "   05 G."
                            "      10 Z PIC 9 VALUE 7."
                            "   05 FILLER PIC X VALUE \"F\"."
                            "   05 W PIC 9 VALUE 1."
                            "   05 R REDEFINES W PIC X."
                            "   05 T PIC 9 OCCURS 2."
                            "01 B."
                            "   05 Y PIC X(5)."
                            "   05 Q PIC 9 VALUE 5."
                            "   05 G."
                            "      10 Z PIC 99."
                            "   05 X PIC 999."
                            "   05 R PIC X VALUE \"-\"."
                            "   05 T PIC 9 VALUE 0."]
                           "    MOVE CORRESPONDING A TO B DISPLAY B"
                           "    ADD CORR A TO B DISPLAY B"
                           "    SUBTRACT CORR A FROM B ROUNDED DISPLAY B"
                           "    MOVE 99 TO Z OF B"
                           "    ADD CORR A TO B ON SIZE ERROR DISPLAY \"SE\" END-ADD"
                           "    DISPLAY B.")))))

(deftest evaluate-also
  (is (= "1X\nrange\nbig\nother\ntf\ngt\n"
         (run-src (program ["01 A PIC 9." "01 B PIC X." "01 C PIC 99." "   88 C-BIG VALUE 50 THRU 99."]
                           "    MOVE 1 TO A MOVE \"X\" TO B MOVE 0 TO C PERFORM E"
                           "    MOVE 3 TO A MOVE \"Z\" TO B MOVE 20 TO C PERFORM E"
                           "    MOVE \"Y\" TO B MOVE 60 TO C PERFORM E"
                           "    MOVE 9 TO A MOVE \"Q\" TO B MOVE 5 TO C PERFORM E"
                           "    EVALUATE TRUE ALSO FALSE"
                           "        WHEN A = 9 ALSO C-BIG DISPLAY \"tf\""
                           "    END-EVALUATE"
                           "    EVALUATE A > 5"
                           "        WHEN TRUE DISPLAY \"gt\""
                           "        WHEN FALSE DISPLAY \"le\""
                           "    END-EVALUATE"
                           "    STOP RUN."
                           "E. EVALUATE A ALSO B ALSO TRUE ALSO C-BIG"
                           "     WHEN 1 ALSO \"X\" ALSO ANY ALSO ANY"
                           "         DISPLAY \"1X\""
                           "     WHEN 2 THRU 4 ALSO NOT \"Y\" ALSO C > 10"
                           "         ALSO FALSE"
                           "         DISPLAY \"range\""
                           "     WHEN ANY ALSO ANY ALSO ANY ALSO TRUE"
                           "         DISPLAY \"big\""
                           "     WHEN OTHER DISPLAY \"other\""
                           "   END-EVALUATE.")))))

(deftest renames
  (is (= "AB123|123|AB123CD\n124\nXY999CD\n"
         (run-src (program ["01 REC."
                            "   05 F1 PIC X(2) VALUE \"AB\"."
                            "   05 F2 PIC 9(3) VALUE 123."
                            "   05 F3 PIC X(2) VALUE \"CD\"."
                            "66 R12 RENAMES F1 THRU F2."
                            "66 R2 RENAMES F2."
                            "66 RALL RENAMES F1 THROUGH F3."
                            "01 OTHER-REC PIC X(4) VALUE \"ZZZZ\"."]
                           "    DISPLAY R12 \"|\" R2 OF REC \"|\" RALL"
                           "    ADD 1 TO R2 DISPLAY F2"
                           "    MOVE \"XY999\" TO R12 DISPLAY REC.")))))

(defn- special-program [config data & proc]
  (let [indent #(str "       " %)]
    (str/join "\n" (concat (map indent ["IDENTIFICATION DIVISION." "PROGRAM-ID. T." "ENVIRONMENT DIVISION."
                                        "CONFIGURATION SECTION."])
                           (map indent config)
                           (map indent ["DATA DIVISION." "WORKING-STORAGE SECTION."])
                           (map indent data)
                           [(indent "PROCEDURE DIVISION.")]
                           (map indent proc)))))

(deftest special-names
  (testing "DECIMAL-POINT IS COMMA and CURRENCY SIGN: literals, editing and de-editing"
    (is (= " W1.234,50\n1234,50\n3086,25\n"
           (run-src (special-program ["SPECIAL-NAMES."
                                      "    CURRENCY SIGN IS \"W\""
                                      "    DECIMAL-POINT IS COMMA."]
                                     ["01 E PIC WWW.WW9,99." "01 N PIC 9(4)V99 VALUE 1234,5." "01 B PIC 9(4)V99."]
                                     "    MOVE N TO E DISPLAY E"
                                     "    MOVE E TO B DISPLAY B"
                                     "    COMPUTE B = N * 2,5 DISPLAY B.")))))
  (testing "CLASS, ALPHABET with PROGRAM COLLATING SEQUENCE, SYMBOLIC CHARACTERS, switches and SET switch"
    (let [src (special-program ["OBJECT-COMPUTER. X"
                                "    PROGRAM COLLATING SEQUENCE IS REV."
                                "SPECIAL-NAMES."
                                "    JOBOL-TEST-SW IS SW1 ON STATUS IS SW1-ON"
                                "        OFF STATUS IS SW1-OFF"
                                "    JOBOL-TEST-SW2 IS SW2 ON STATUS IS SW2-ON"
                                "    CLASS HEX IS \"0\" THRU \"9\" \"A\" THRU \"F\""
                                "    CLASS ORD-A IS 66"
                                "    ALPHABET REV IS \"Z\" THROUGH \"A\""
                                "    SYMBOLIC CHARACTERS STAR IS 43."]
                               ["01 H PIC X(4) VALUE \"1F0A\"." "01 G PIC X(2) VALUE \"AG\"." "01 C PIC X(3)."]
                               "    IF H IS HEX AND G IS NOT HEX DISPLAY \"hex\" END-IF"
                               "    IF G(1:1) IS ORD-A DISPLAY \"ord\" END-IF"
                               "    IF \"B\" < \"A\" DISPLAY \"rev\" END-IF"
                               "    MOVE LOW-VALUE TO C DISPLAY C"
                               "    MOVE STAR TO C DISPLAY C"
                               "    IF SW1-ON DISPLAY \"on\" END-IF"
                               "    IF SW1-OFF DISPLAY \"off\" END-IF"
                               "    SET SW2 TO ON"
                               "    IF SW2-ON DISPLAY \"set\" END-IF.")
          compiled (c/compile-source src)]
      (is (= "hex\nord\nrev\nZZZ\n***\noff\nset\n" (run-capturing compiled "")))
      (try (System/setProperty "JOBOL-TEST-SW" "ON")
           (is (str/ends-with? (run-capturing compiled "") "***\non\nset\n"))
           (finally (System/clearProperty "JOBOL-TEST-SW"))))))

(deftest next-sentence
  (is (= "NEXT\nELSE\n"
         (run-src (free-program ["01 A PIC 9 VALUE 1."]
                                "    IF A = 1 NEXT SENTENCE ELSE DISPLAY \"NO\" END-IF DISPLAY \"SKIPPED\"."
                                "    DISPLAY \"NEXT\"."
                                "    IF A = 2 NEXT SENTENCE ELSE DISPLAY \"ELSE\"."
                                "    PERFORM 3 TIMES IF A = 1 NEXT SENTENCE END-IF DISPLAY \"LOOP\" END-PERFORM.")))))

(deftest all-literal
  (is (= "ABABABA\nXYZX\nEQ\n[    ]\nAB\n3 A B\n"
         (run-src (free-program ["01 X PIC X(7) VALUE ALL \"AB\"." "01 Y PIC X(4)." "01 N PIC 9 VALUE 0."
                                 "01 P PIC X. 01 Q PIC X. 01 S PIC X(4) VALUE \"A**B\"."]
                                "    DISPLAY X MOVE ALL \"XYZ\" TO Y DISPLAY Y"
                                "    IF Y = ALL \"XYZ\" DISPLAY \"EQ\" END-IF"
                                "    MOVE ALL SPACES TO Y DISPLAY \"[\" Y \"]\""
                                "    DISPLAY ALL \"AB\""
                                "    INSPECT X TALLYING N FOR ALL \"AB\""
                                "    UNSTRING S DELIMITED BY ALL \"*\" INTO P Q"
                                "    DISPLAY N \" \" P \" \" Q.")))))

(deftest sign-conditions
  (is (= "1\n2\n3\n4\n"
         (run-src (free-program ["01 A PIC S99 VALUE -3." "01 Z PIC 9 VALUE 0." "01 P PIC 9V9 VALUE 0.5."]
                                "    IF A NEGATIVE DISPLAY \"1\" END-IF"
                                "    IF A IS NOT POSITIVE AND Z ZERO AND P POSITIVE DISPLAY \"2\" END-IF"
                                "    IF A + 4 POSITIVE AND NOT Z NOT ZERO DISPLAY \"3\" END-IF"
                                "    IF Z = ZEROS AND A NOT ZERO DISPLAY \"4\" END-IF"
                                "    IF A POSITIVE OR Z NOT ZERO DISPLAY \"bad\" END-IF.")))))

(deftest abbreviated-conditions
  (is (= "1\n2\n3\n4\n5\n6\n7\n"
         (run-src (free-program ["01 A PIC 9 VALUE 5." "01 B PIC 9 VALUE 3." "01 F PIC 9 VALUE 1. 88 F-ON VALUE 1."]
                                "    IF A = 1 OR 5 DISPLAY \"1\" END-IF"
                                "    IF A > 1 AND < 9 DISPLAY \"2\" END-IF"
                                "    IF A = 1 OR 2 OR 3 DISPLAY \"X\" ELSE DISPLAY \"3\" END-IF"
                                "    IF A > B AND F-ON DISPLAY \"4\" END-IF"
                                "    IF A = 7 OR B DISPLAY \"X\" ELSE DISPLAY \"5\" END-IF"
                                "    IF A NOT = 1 AND 2 DISPLAY \"6\" END-IF"
                                "    IF A > 1 AND IS NOT LESS THAN B DISPLAY \"7\" END-IF.")))))

(deftest sentence-scoped-statements
  (testing "EVALUATE and SEARCH may end at the period"
    (is (= "FIVE\n" (run-src (free-program ["01 A PIC 9 VALUE 5."]
                                           "    EVALUATE A WHEN 5 DISPLAY \"FIVE\" WHEN OTHER DISPLAY \"OTHER\"."
                                           "    GOBACK.")))))
  (testing "ELSE pairs with the nearest IF, which then ends at the outer ELSE"
    (is (= "INNER-ELSE\nOUTER-ELSE\n"
           (run-src (free-program ["01 A PIC 9 VALUE 5." "01 B PIC 9 VALUE 3."]
                                  "    IF A = 5 IF B = 4 DISPLAY \"X\" ELSE DISPLAY \"INNER-ELSE\""
                                  "    ELSE DISPLAY \"NO\"."
                                  "    IF A = 6 IF B = 3 DISPLAY \"X\" ELSE DISPLAY \"NO\""
                                  "    ELSE DISPLAY \"OUTER-ELSE\"."))))))

(deftest paragraphs-larger-than-a-method
  (let [adds (fn [n] (repeat n "    ADD 1 TO N."))
        src (apply free-program ["01 N PIC 9(5) VALUE 0." "01 M PIC 9 VALUE 0."]
                   (concat ["MAIN-PARA."
                            "    PERFORM BIG DISPLAY N"
                            "    MOVE 0 TO N ADD 1 TO M"
                            "    PERFORM BIG THRU AFTER-BIG DISPLAY N \" \" M"
                            "    GO TO FINISH."
                            "BIG."]
                           (adds 1200)
                           ["    IF M = 0 EXIT PARAGRAPH END-IF."]
                           (adds 1200)
                           ["AFTER-BIG."
                            "    ADD 1 TO M."
                            "FINISH."
                            "    DISPLAY \"DONE\"."]))
        compiled (c/compile-source src)
        methods (count (filter #(str/starts-with? (.getName ^java.lang.reflect.Method %) "P$")
                               (.getDeclaredMethods (c/load-class compiled))))]
    (is (< 4 methods) "BIG is split over several methods")
    (testing "PERFORM, THRU, EXIT PARAGRAPH and GO TO work across the split"
      (is (= "01200\n02400 2\nDONE\n" (run-capturing compiled ""))))))

(deftest parse-error-messages
  (let [msg (fn [src] (try (c/compile-source src) nil
                           (catch clojure.lang.ExceptionInfo e [(:type (ex-data e)) (:line (:origin (ex-data e))) (ex-message e)])))]
    (testing "names the word, shows where, and lists what would have been accepted"
      (let [src (free-program ["01 A PIC 9."] "    MOVE 1 TO A" "    DISPLAY A 2 \"X\" UPON.")
            [type line m] (msg src)]
        (is (= :parse-error type))
        (is (= (inc (count (take-while #(not (str/includes? % "UPON")) (str/split-lines src)))) line))
        (is (str/starts-with? m "Unexpected \".\"\n    DISPLAY A 2 \"X\" UPON.\n                        ^\nExpected a name"))))
    (testing "statement verbs are summarized"
      (is (re-find #"Expected .*\bOF\b.*, a statement$" (nth (msg (free-program ["01 A PIC 9."] "    MOVE 1 TO A 2.")) 2))))
    (testing "a construct jobol does not support yet"
      (is (str/starts-with? (nth (msg (free-source "IDENTIFICATION DIVISION." "PROGRAM-ID. T IS RECURSIVE." "PROCEDURE DIVISION." "    GOBACK.")) 2)
                            "RECURSIVE is not supported yet")))))

(deftest chunked-parsing
  (let [trees (fn [src file]
                (let [{:keys [text origins]} (preprocess-source src {:file file})]
                  (for [n [nil 1]]
                    (let [t (binding [parser/*chunk-chars* n] (parser/parse-text text))]
                      [t (ast/build t text origins)]))))
        error (fn [src n]
                (binding [parser/*chunk-chars* n]
                  (try (parser/parse src) nil
                       (catch clojure.lang.ExceptionInfo e [(:line (:origin (ex-data e))) (ex-message e)]))))
        corners (free-source
                 "IDENTIFICATION DIVISION." "PROGRAM-ID. OUTER." "DATA DIVISION." "FILE SECTION."
                 "SD S. 01 SR. 05 SK PIC X." "FD F. 01 FR PIC X(4)."
                 "WORKING-STORAGE SECTION."
                 "01 A PIC X(10) VALUE \"A. B\". 01 B PIC X(6) VALUE 'IT''S.'."
                 "01 G. 05 N PIC 9V9 VALUE 1.5. 88 ONE VALUE 1.0. 66 R RENAMES N."
                 "LINKAGE SECTION. 01 L PIC X."
                 "PROCEDURE DIVISION."
                 "DECLARATIVES." "D SECTION. USE AFTER ERROR PROCEDURE ON F." "D1. DISPLAY \"ERR. \"." "END DECLARATIVES."
                 "    DISPLAY \"LOOSE. \" A." "    IF N > 1 DISPLAY 1.5"
                 "    ."
                 "P1. MOVE 1 TO N. P2."
                 "S1 SECTION. DISPLAY 'IN S1.'. P3. DISPLAY B. P4."
                 "S2 SECTION."
                 "    PERFORM P1 STOP RUN."
                 "IDENTIFICATION DIVISION." "PROGRAM-ID. INNER." "DATA DIVISION. WORKING-STORAGE SECTION. 01 X PIC 9."
                 "PROCEDURE DIVISION. Q. DISPLAY X. GOBACK."
                 "END PROGRAM INNER."
                 "END PROGRAM OUTER.")]
    (testing "every unit parsed as its own chunk gives the tree and the AST (with lines) of a whole-program parse"
      (doseq [[src file] (cons [corners nil] (for [f (.listFiles (io/file "examples")) :when (str/ends-with? (str f) ".cbl")]
                                               [(slurp f) (str f)]))]
        (let [[whole chunked] (trees src file)]
          (is (vector? (first whole)))
          (is (= whole chunked)))))
    (testing "an error in a later chunk is reported as the whole-program parse reports it"
      (doseq [src [(free-program ["01 A PIC 9." "01 B PIC 9 VALUE ZORK."] "    MOVE 1 TO A.")
                   (free-program ["01 A PIC 9."] "    MOVE 1 TO A." "P2." "    DISPLAY A UPON." "P3. DISPLAY A.")
                   (free-program ["01 A PIC 9."] "    MOVE 1 TO A." "P2. ADD." "P3. DISPLAY A.")]]
        (is (some? (error src nil)))
        (is (= (error src nil) (error src 1)))))))

(deftest sql-text
  (let [a sql/analyze
        r (fn [n & quals] {:t :ref :name n :quals (vec quals)})
        m sql/marker]
    (testing "input host variables become markers; INTO lists become outputs, with indicators"
      (is (= {:kind :exec :sql (str "SELECT A, B  FROM T WHERE K = " m " AND X = ':Y'")
              :in [{:ref (r "WS-K")}]
              :out [{:ref (r "WS-A")} {:ref (r "WS-B") :ind (r "B-IND")}]}
             (a "SELECT A, B INTO :WS-A, :WS-B:B-IND FROM T WHERE K = :WS-K AND X = ':Y'"))))
    (testing "GROUP.NAME is NAME OF GROUP, INDICATOR is optional, :: casts and INSERT INTO stay"
      (is (= {:kind :exec :sql (str "INSERT INTO T VALUES (" m ", " m ") RETURNING X::INT")
              :in [{:ref (r "ID" "C")} {:ref (r "N") :ind (r "NI")}] :out []}
             (a "INSERT INTO T VALUES (:C.ID, :N INDICATOR :NI) RETURNING X::INT"))))
    (testing "a name does not take in a minus sign"
      (is (= [(r "A-1") (r "B")] (map :ref (:in (a "UPDATE T SET X = :A-1-:B"))))))
    (testing "statements jobol handles itself"
      (is (= {:kind :whenever :cond :not-found :goto "DONE"} (a "WHENEVER NOT FOUND GO TO DONE")))
      (is (= {:kind :whenever :cond :error :goto nil} (a "WHENEVER SQLERROR CONTINUE")))
      (is (= {:kind :commit} (a "COMMIT WORK")))
      (is (= {:kind :declare-section} (a "BEGIN DECLARE SECTION")))
      (is (= :unsupported (:kind (a "UPDATE T SET A = 1 WHERE CURRENT OF")))))
    (testing "positioned UPDATE and DELETE"
      (is (= {:kind :positioned :cursor "C1" :table "S.ACCT" :sql (str "UPDATE S.ACCT A SET BAL = BAL * " m)
              :in [{:ref (r "RATE")}] :delete false}
             (a "UPDATE S.ACCT A SET BAL = BAL * :RATE WHERE CURRENT OF C1")))
      (is (= {:kind :positioned :cursor "C1" :table "\"acct\"" :sql "DELETE FROM \"acct\"" :in [] :delete true}
             (a "DELETE FROM \"acct\" WHERE CURRENT OF C1"))))
    (testing "cursors"
      (is (= {:kind :declare-cursor :name "C1" :sql (str "SELECT A FROM T WHERE B > " m) :in [{:ref (r "MIN")}]
              :hold true :scroll true}
             (a "DECLARE C1 SCROLL CURSOR WITH HOLD FOR SELECT A FROM T WHERE B > :MIN")))
      (is (= {:kind :fetch :name "C1" :orientation :relative :step (r "N") :out [{:ref (r "A") :ind (r "AI")}]}
             (a "FETCH RELATIVE :N FROM C1 INTO :A:AI")))
      (is (= {:kind :fetch :name "C1" :orientation :next :step nil :out [{:ref (r "A")}]} (a "FETCH C1 INTO :A")))
      (is (= {:kind :open :name "C1"} (a "OPEN C1")))
      (is (= :unsupported (:kind (a "DECLARE C1 CURSOR FOR STMT1")))))))

(defn- with-database
  "Runs f with jobol's SQL connection pointed at a fresh in-memory H2 database; f gets a function
  that runs a query on it and returns the rows."
  [f]
  (let [url (str "jdbc:h2:mem:" (gensym "jobol") ";DB_CLOSE_DELAY=-1")
        query (fn [q] (with-open [c (java.sql.DriverManager/getConnection url)
                                  rs (.executeQuery (.createStatement c) q)]
                        (let [n (.getColumnCount (.getMetaData rs))]
                          (vec (for [_ (repeatedly #(.next rs)) :while _]
                                 (vec (for [i (range 1 (inc n))] (str (.getObject rs (int i))))))))))]
    (System/setProperty "jobol.sql.url" url)
    (try (f query) (finally (System/clearProperty "jobol.sql.url")))))

(def ^:private sql-data
  ["EXEC SQL INCLUDE SQLCA END-EXEC."
   "01 WS-ID PIC 9(4)." "01 WS-NAME PIC X(10)." "01 WS-BAL PIC S9(5)V99 COMP-3."
   "01 WS-NOTE. 49 WS-NOTE-LEN PIC S9(4) COMP-5. 49 WS-NOTE-TEXT PIC X(20)."
   "01 NOTE-IND PIC S9(4) COMP-5."
   "01 CUST-REC. 05 C-ID PIC 9(4). 05 C-NAME PIC X(10)."
   "01 SHOW-BAL PIC -(5)9.99." "01 T PIC X OCCURS 2." "01 I PIC 9 VALUE 3."])

(def ^:private create-cust
  ["    EXEC SQL CREATE TABLE CUST (ID INT PRIMARY KEY, NAME VARCHAR(10), BAL DECIMAL(7,2),"
   "        NOTE VARCHAR(20)) END-EXEC"])

(deftest embedded-sql
  (testing "INSERT, SELECT INTO, UPDATE and DELETE, host structures, VARCHAR, indicators and the SQLCA"
    (with-database
      (fn [_]
        (is (= (str/join "\n" ["INSERT +000000000 ROWS +000000001" "DUP -000000803 23505"
                                "GOT [ADA       ]     12.50 IND -0001"
                                "NOTE [PAID                ] LEN +0004 IND +0000"
                                "REC 0002 BOB       " "NONE +000000100 02000" "DELETE +000000100" ""])
               (run-src (apply free-program sql-data
                               (concat create-cust
                                       ["    MOVE 1 TO WS-ID MOVE \"ADA\" TO WS-NAME MOVE 12.5 TO WS-BAL"
                                        "    EXEC SQL INSERT INTO CUST (ID, NAME, BAL) VALUES (:WS-ID, :WS-NAME, :WS-BAL) END-EXEC"
                                        "    DISPLAY \"INSERT \" SQLCODE \" ROWS \" SQLERRD(3)"
                                        "    MOVE 2 TO C-ID MOVE \"BOB\" TO C-NAME"
                                        "    EXEC SQL INSERT INTO CUST (ID, NAME) VALUES (:CUST-REC) END-EXEC"
                                        "    EXEC SQL INSERT INTO CUST (ID, NAME) VALUES (:C-ID, 'X') END-EXEC"
                                        "    DISPLAY \"DUP \" SQLCODE \" \" SQLSTATE"
                                        "    EXEC SQL SELECT NAME, BAL, NOTE INTO :WS-NAME, :WS-BAL, :WS-NOTE :NOTE-IND"
                                        "        FROM CUST WHERE ID = :WS-ID END-EXEC"
                                        "    MOVE WS-BAL TO SHOW-BAL"
                                        "    DISPLAY \"GOT [\" WS-NAME \"] \" SHOW-BAL \" IND \" NOTE-IND"
                                        "    MOVE \"PAID\" TO WS-NOTE-TEXT MOVE 4 TO WS-NOTE-LEN"
                                        "    EXEC SQL UPDATE CUST SET NOTE = :WS-NOTE WHERE ID = :WS-ID END-EXEC"
                                        "    MOVE SPACES TO WS-NOTE-TEXT"
                                        "    EXEC SQL SELECT NOTE INTO :WS-NOTE:NOTE-IND FROM CUST WHERE ID = 1 END-EXEC"
                                        "    DISPLAY \"NOTE [\" WS-NOTE-TEXT \"] LEN \" WS-NOTE-LEN \" IND \" NOTE-IND"
                                        "    EXEC SQL SELECT ID, NAME INTO :CUST-REC FROM CUST WHERE ID = 2 END-EXEC"
                                        "    DISPLAY \"REC \" C-ID \" \" C-NAME"
                                        "    EXEC SQL SELECT NAME INTO :WS-NAME FROM CUST WHERE ID = 9 END-EXEC"
                                        "    DISPLAY \"NONE \" SQLCODE \" \" SQLSTATE"
                                        "    EXEC SQL DELETE FROM CUST WHERE ID = 77 END-EXEC"
                                        "    DISPLAY \"DELETE \" SQLCODE"
                                        "    STOP RUN."]))))))))
  (testing "a NULL into a host variable with no indicator, and a SELECT INTO with several rows"
    (with-database
      (fn [_]
        (is (= "-000000305 -000000811\n"
               (run-src (apply free-program sql-data
                               (concat create-cust
                                       ["    EXEC SQL INSERT INTO CUST (ID) VALUES (1), (2) END-EXEC"
                                        "    EXEC SQL SELECT NOTE INTO :WS-NAME FROM CUST WHERE ID = 1 END-EXEC"
                                        "    DISPLAY SQLCODE \" \" WITH NO ADVANCING"
                                        "    EXEC SQL SELECT ID INTO :WS-ID FROM CUST END-EXEC"
                                        "    DISPLAY SQLCODE STOP RUN."]))))))))
  (testing "WHENEVER applies to the statements after it in the text, not in the order they run"
    (with-database
      (fn [_]
        (is (= "FIRST +000000100\nCAUGHT\n"
               (run-src (apply free-program sql-data
                               (concat create-cust
                                       ["    PERFORM SETUP PERFORM LOOK"
                                        "    DISPLAY \"FIRST \" SQLCODE"
                                        "    PERFORM LOOK2 STOP RUN."
                                        "LOOK. EXEC SQL SELECT ID INTO :WS-ID FROM CUST END-EXEC."
                                        "SETUP. EXEC SQL WHENEVER NOT FOUND GO TO CAUGHT END-EXEC."
                                        "LOOK2. EXEC SQL SELECT ID INTO :WS-ID FROM CUST END-EXEC."
                                        "    DISPLAY \"NOT CAUGHT\" STOP RUN."
                                        "CAUGHT. DISPLAY \"CAUGHT\" STOP RUN."]))))))))
  (testing "the end of the run commits; a run that fails rolls back, and so does ROLLBACK"
    (with-database
      (fn [query]
        (run-src (apply free-program sql-data (concat create-cust ["    EXEC SQL INSERT INTO CUST (ID) VALUES (1) END-EXEC STOP RUN."])))
        (is (thrown? Exception
                     (run-src (apply free-program sql-data
                                     ["    EXEC SQL INSERT INTO CUST (ID) VALUES (2) END-EXEC"
                                      "    MOVE \"X\" TO T(I) STOP RUN."]))))
        (run-src (apply free-program sql-data
                        ["    EXEC SQL INSERT INTO CUST (ID) VALUES (3) END-EXEC"
                         "    EXEC SQL ROLLBACK END-EXEC"
                         "    EXEC SQL INSERT INTO CUST (ID) VALUES (4) END-EXEC"
                         "    EXEC SQL COMMIT WORK END-EXEC"
                         "    EXEC SQL INSERT INTO CUST (ID) VALUES (5) END-EXEC"
                         "    GOBACK."]))
        (is (= [["1"] ["4"] ["5"]] (query "SELECT ID FROM CUST ORDER BY ID"))))))
  (testing "with no database configured, statements fail with SQLCODE -900"
    (System/clearProperty "jobol.sql.url")
    (when-not (System/getenv "JOBOL_SQL_URL")
      (is (= "-000000900 08003\n"
             (run-src (apply free-program sql-data ["    EXEC SQL DELETE FROM CUST END-EXEC"
                                                    "    DISPLAY SQLCODE \" \" SQLSTATE STOP RUN."]))))))
  (testing "statements not supported yet say so, and so do cursors that are not declared"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"EXEC SQL PREPARE is not supported yet"
                          (c/compile-source (free-program ["01 A PIC X."] "    EXEC SQL PREPARE S1 FROM :A END-EXEC"
                                                          "    STOP RUN."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cursor C1 is not declared"
                          (c/compile-source (free-program ["01 A PIC X."] "    EXEC SQL DELETE FROM T WHERE CURRENT OF C1 END-EXEC"
                                                          "    STOP RUN."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"WHERE CURRENT OF C1 changes both T and U"
                          (c/compile-source (free-program ["01 A PIC X."] "    EXEC SQL DECLARE C1 CURSOR FOR SELECT A FROM T END-EXEC"
                                                          "    EXEC SQL DELETE FROM T WHERE CURRENT OF C1 END-EXEC"
                                                          "    EXEC SQL DELETE FROM U WHERE CURRENT OF C1 END-EXEC"
                                                          "    STOP RUN."))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cursor C9 is not declared"
                          (c/compile-source (free-program ["01 A PIC X."] "    EXEC SQL OPEN C9 END-EXEC STOP RUN."))))))

(deftest sql-cursors
  (testing "OPEN reads the host variables, FETCH to the end, -501/-502, COMMIT keeps only WITH HOLD cursors, scrolling"
    (with-database
      (fn [_]
        (is (= (str/join "\n" ["0002 BOB       " "0003 CY        " "0004 DEE       " "END +000000100"
                                "REOPEN -000000502" "CLOSE TWICE -000000501" "C1 AFTER COMMIT -000000501"
                                "LAST DEE       " "RELATIVE -2 BOB       " "FIRST ADA       " "PRIOR +000000100" ""])
               (run-src (free-program
                         ["EXEC SQL INCLUDE SQLCA END-EXEC."
                          "01 WS-MIN PIC 9(4)." "01 WS-ID PIC 9(4)." "01 WS-NAME PIC X(10)." "01 N PIC S9(4) COMP."
                          "    EXEC SQL DECLARE C1 CURSOR FOR"
                          "        SELECT ID, NAME FROM CUST WHERE ID > :WS-MIN ORDER BY ID END-EXEC."]
                         "    EXEC SQL CREATE TABLE CUST (ID INT PRIMARY KEY, NAME VARCHAR(10)) END-EXEC"
                         "    EXEC SQL INSERT INTO CUST VALUES (1, 'ADA'), (2, 'BOB'), (3, 'CY'), (4, 'DEE') END-EXEC"
                         "    MOVE 1 TO WS-MIN"
                         "    EXEC SQL OPEN C1 END-EXEC"
                         "    MOVE 3 TO WS-MIN"
                         "    PERFORM UNTIL SQLCODE NOT = 0"
                         "        EXEC SQL FETCH C1 INTO :WS-ID, :WS-NAME END-EXEC"
                         "        IF SQLCODE = 0 DISPLAY WS-ID \" \" WS-NAME END-IF"
                         "    END-PERFORM"
                         "    DISPLAY \"END \" SQLCODE"
                         "    EXEC SQL OPEN C1 END-EXEC"
                         "    DISPLAY \"REOPEN \" SQLCODE"
                         "    EXEC SQL CLOSE C1 END-EXEC"
                         "    EXEC SQL CLOSE C1 END-EXEC"
                         "    DISPLAY \"CLOSE TWICE \" SQLCODE"
                         "    EXEC SQL DECLARE C2 SCROLL CURSOR WITH HOLD FOR SELECT NAME FROM CUST ORDER BY ID END-EXEC"
                         "    EXEC SQL OPEN C2 END-EXEC"
                         "    EXEC SQL OPEN C1 END-EXEC"
                         "    EXEC SQL COMMIT END-EXEC"
                         "    EXEC SQL FETCH C1 INTO :WS-ID, :WS-NAME END-EXEC"
                         "    DISPLAY \"C1 AFTER COMMIT \" SQLCODE"
                         "    EXEC SQL FETCH LAST FROM C2 INTO :WS-NAME END-EXEC"
                         "    DISPLAY \"LAST \" WS-NAME"
                         "    MOVE -2 TO N"
                         "    EXEC SQL FETCH RELATIVE :N FROM C2 INTO :WS-NAME END-EXEC"
                         "    DISPLAY \"RELATIVE -2 \" WS-NAME"
                         "    EXEC SQL FETCH FIRST C2 INTO :WS-NAME END-EXEC"
                         "    DISPLAY \"FIRST \" WS-NAME"
                         "    EXEC SQL FETCH PRIOR C2 INTO :WS-NAME END-EXEC"
                         "    DISPLAY \"PRIOR \" SQLCODE"
                         "    STOP RUN.")))))))
  (testing "WHENEVER NOT FOUND ends a FETCH loop; a cursor left open is closed when the run ends"
    (with-database
      (fn [_]
        (let [src (free-program ["EXEC SQL INCLUDE SQLCA END-EXEC." "01 WS-ID PIC 9." "01 TOTAL PIC 99 VALUE 0."]
                                "    EXEC SQL CREATE TABLE IF NOT EXISTS T (ID INT) END-EXEC"
                                "    EXEC SQL DELETE FROM T END-EXEC"
                                "    EXEC SQL INSERT INTO T VALUES (1), (2), (3) END-EXEC"
                                "    EXEC SQL DECLARE C CURSOR FOR SELECT ID FROM T END-EXEC"
                                "    EXEC SQL OPEN C END-EXEC"
                                "    EXEC SQL WHENEVER NOT FOUND GO TO DONE END-EXEC"
                                "    PERFORM UNTIL TOTAL > 90"
                                "        EXEC SQL FETCH C INTO :WS-ID END-EXEC"
                                "        ADD WS-ID TO TOTAL"
                                "    END-PERFORM."
                                "DONE. DISPLAY TOTAL STOP RUN.")]
          (is (= "06\n" (run-src src)))
          (is (= "06\n" (run-src src) ) "a second run can OPEN the cursor again"))))))

(def ^:private positioned-program
  (free-program
   ["EXEC SQL INCLUDE SQLCA END-EXEC."
    "01 WS-BAL PIC S9(4)." "01 WS-ID PIC 9(4)." "01 WS-ST PIC X." "01 RATE PIC 9 VALUE 2."
    "    EXEC SQL DECLARE C1 CURSOR FOR SELECT BAL FROM ACCT FOR UPDATE OF BAL, ST END-EXEC."
    "    EXEC SQL DECLARE C2 CURSOR FOR SELECT X FROM NOKEY FOR UPDATE OF X END-EXEC."
    "    EXEC SQL DECLARE C3 CURSOR FOR SELECT ID, BAL, ST FROM ACCT ORDER BY ID END-EXEC."]
   "    EXEC SQL CREATE TABLE ACCT (ID INT PRIMARY KEY, BAL INT, ST CHAR(1)) END-EXEC"
   "    EXEC SQL CREATE TABLE NOKEY (X INT) END-EXEC"
   "    EXEC SQL INSERT INTO ACCT VALUES (1, 10, 'N'), (2, -5, 'N'), (3, 30, 'N') END-EXEC"
   "    EXEC SQL INSERT INTO NOKEY VALUES (1) END-EXEC"
   "    EXEC SQL UPDATE ACCT SET ST = 'Y' WHERE CURRENT OF C1 END-EXEC"
   "    DISPLAY \"NOT OPEN \" SQLCODE"
   "    EXEC SQL OPEN C1 END-EXEC"
   "    EXEC SQL UPDATE ACCT SET ST = 'Y' WHERE CURRENT OF C1 END-EXEC"
   "    DISPLAY \"NO FETCH YET \" SQLCODE"
   "    MOVE 0 TO SQLCODE"
   "    PERFORM UNTIL SQLCODE NOT = 0"
   "        EXEC SQL FETCH C1 INTO :WS-BAL END-EXEC"
   "        IF SQLCODE = 0"
   "            IF WS-BAL < 0"
   "                EXEC SQL DELETE FROM ACCT WHERE CURRENT OF C1 END-EXEC"
   "                DISPLAY \"DELETE \" SQLCODE \" \" SQLERRD(3)"
   "                EXEC SQL DELETE FROM ACCT WHERE CURRENT OF C1 END-EXEC"
   "                DISPLAY \"AGAIN \" SQLCODE"
   "                MOVE 0 TO SQLCODE"
   "            ELSE"
   "                EXEC SQL UPDATE ACCT SET BAL = BAL * :RATE, ST = 'Y' WHERE CURRENT OF C1 END-EXEC"
   "                DISPLAY \"UPDATE \" SQLCODE \" \" SQLERRD(3)"
   "            END-IF"
   "        END-IF"
   "    END-PERFORM"
   "    EXEC SQL CLOSE C1 END-EXEC"
   "    EXEC SQL OPEN C2 END-EXEC"
   "    EXEC SQL FETCH C2 INTO :WS-ID END-EXEC"
   "    EXEC SQL DELETE FROM NOKEY WHERE CURRENT OF C2 END-EXEC"
   "    DISPLAY \"NO KEY \" SQLCODE"
   "    EXEC SQL OPEN C3 END-EXEC"
   "    PERFORM UNTIL SQLCODE NOT = 0"
   "        EXEC SQL FETCH C3 INTO :WS-ID, :WS-BAL, :WS-ST END-EXEC"
   "        IF SQLCODE = 0 DISPLAY WS-ID \" \" WS-BAL \" \" WS-ST END-IF"
   "    END-PERFORM"
   "    STOP RUN."))

(defn- positioned-output [no-key]
  (str/join "\n" ["NOT OPEN -000000507" "NO FETCH YET -000000508" "UPDATE +000000000 +000000001"
                   "DELETE +000000000 +000000001" "AGAIN -000000508" "UPDATE +000000000 +000000001"
                   (str "NO KEY " no-key) "0001 +0020 Y" "0003 +0060 Y" ""]))

(deftest sql-positioned
  (testing "WHERE CURRENT OF by the table's key, when the driver has no positioned statements (H2): an
            expression and a column the cursor does not select, -507, -508 and -510 for a table without a key"
    (with-database
      (fn [_] (is (= (positioned-output "-000000510") (run-src positioned-program))))))
  (testing "WHERE CURRENT OF as written, for the cursor's name, when the driver has them (Derby)"
    (System/setProperty "derby.stream.error.file" (str (java.io.File/createTempFile "derby" ".log")))
    (System/setProperty "jobol.sql.url" (str "jdbc:derby:memory:" (gensym "jobol") ";create=true"))
    (try
      (is (= (positioned-output "+000000000") (run-src positioned-program)))
      (finally (System/clearProperty "jobol.sql.url")))))

(deftest ibm-extensions
  (testing "hexadecimal literals, in VALUE, condition names and conditions"
    (is (= "ABC  |12|NULL|HEX\n"
           (run-src (program ["01 A PIC X(5) VALUE X'414243'." "01 H PIC X(2) VALUE x\"3132\"."
                              "01 F PIC X VALUE X'00'. 88 F-NULL VALUE X'00'."]
                             "    DISPLAY A \"|\" H \"|\" WITH NO ADVANCING"
                             "    IF F-NULL DISPLAY \"NULL|\" WITH NO ADVANCING END-IF"
                             "    IF A = X'4142432020' DISPLAY \"HEX\" END-IF.")))))
  (testing "LENGTH OF: the bytes an item takes, wherever a number can go"
    (is (= "0017 5 4\n02\n01\n0010\n"
           (run-src (program ["01 G. 05 A PIC X(5). 05 T PIC S9(7) COMP-3 OCCURS 3." "01 N PIC 9(4)." "01 I PIC 99."]
                             "    MOVE LENGTH OF G TO N"
                             "    DISPLAY N \" \" LENGTH OF A \" \" LENGTH OF T (2)"
                             "    PERFORM VARYING I FROM LENGTH OF I BY -1 UNTIL I = 0"
                             "        DISPLAY I"
                             "    END-PERFORM"
                             "    COMPUTE N = LENGTH OF A * 2 DISPLAY N.")))))
  (testing "a program with an item named LENGTH keeps it"
    (is (= "7\n" (run-src (program ["01 G. 05 LENGTH PIC 9 VALUE 7."] "    DISPLAY LENGTH OF G."))))))
