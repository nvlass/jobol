(ns jobol.compiler-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [jobol.compiler :as c]
            [jobol.preprocess :refer [preprocess]])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream PrintStream]
           [jobol.rt Rt]))

(defn- run-capturing [compiled ^String stdin]
  (let [out (ByteArrayOutputStream.)
        old-out System/out
        old-in System/in]
    (System/setOut (PrintStream. out true "ISO-8859-1"))
    (System/setIn (ByteArrayInputStream. (.getBytes stdin "ISO-8859-1")))
    (try
      (c/run-compiled compiled)
      (finally
        (System/setOut old-out)
        (System/setIn old-in)))
    (.toString out "ISO-8859-1")))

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
      (is (= (slurp expected)
             (run-capturing (c/compile-file path) (if (.exists in) (slurp in) "")))))))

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
              [7M "+ZZ9" "+  7"]]))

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
    (is (= "\nDISPLAY 'x'  " (preprocess ">>SOURCE FORMAT FREE\ndisplay 'x'  *> hi")))))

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
                             "    END-PERFORM."))))))

(deftest group-moves-and-redefines
  (is (= "AB12\n12\nXYZW\n"
         (run-src (program ["01 G."
                            "   05 G1 PIC XX VALUE \"AB\"."
                            "   05 G2 PIC 99 VALUE 12."
                            "   05 G2X REDEFINES G2 PIC XX."
                            "01 H PIC X(4)."]
                           "    MOVE G TO H DISPLAY H"
                           "    DISPLAY G2X"
                           "    MOVE \"XYZW\" TO G DISPLAY G.")))))

(deftest compile-errors-carry-line-numbers
  (let [e (try (c/compile-source (program ["01 X PIC 9."] "    MOVE 1 TO X" "    ADD 1 TO NOPE."))
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= 8 (:line (ex-data e))))
    (is (re-find #"Undefined data item NOPE" (ex-message e)))))
