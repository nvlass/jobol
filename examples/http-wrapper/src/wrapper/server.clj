(ns wrapper.server
  "A usage pattern for putting COBOL programs behind HTTP with jobol. Each numbered PITFALL comment
  points at one of the things that go wrong when legacy programs meet concurrent requests; see
  README.md next to this project for the full list."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [jobol.repl :as cob]
            [org.httpkit.server :as http])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent ArrayBlockingQueue ExecutionException TimeUnit)))

;; ---------------------------------------------------------------- program pools

;; PITFALL 1: a compiled COBOL program has exactly one copy of its storage (it is static, just as
;; it was one block of memory on the mainframe). Two requests running the same loaded program at
;; once would overwrite each other's fields. program-factory compiles once and loads independent
;; copies, each with its own storage, open files and CALLed subprograms; a pool hands one copy to
;; one request at a time.

(defn make-pool [path opts size]
  (let [make (cob/program-factory path opts)
        q (ArrayBlockingQueue. size)]
    (dotimes [_ size] (.add q (make)))
    {:name (.getName (io/file path)) :make make :queue q :schema (make)}))

(defn- unwrap [^Throwable e]
  (if (instance? ExecutionException e) (.getCause e) e))

(defn with-program
  "Borrows a copy, resets it, and runs (f program) with a time limit."
  [{:keys [make ^ArrayBlockingQueue queue name]} timeout-ms f]
  (let [p (or (.poll queue 2 TimeUnit/SECONDS)
              (throw (ex-info (str name ": all copies busy") {:status 503})))
        ;; PITFALL 2: storage persists between runs (like a CALLed subprogram's). Without a reset,
        ;; one customer's leftover fields show up in the next customer's answer.
        work (future (cob/reset p) (f p))
        result (try (deref work timeout-ms ::timeout)
                    (catch Throwable e (.offer queue p) (throw (unwrap e))))]
    (if (= result ::timeout)
      ;; PITFALL 3: a looping program cannot be stopped from outside; JVM threads are not killable
      ;; and the COBOL code never checks for interruption. We give up on that copy (it keeps
      ;; burning a thread until it ends) and put a fresh one in the pool.
      (do (future-cancel work)
          (.offer queue (make))
          (throw (ex-info (str name ": timed out after " timeout-ms " ms") {:status 504})))
      (do (.offer queue p) result))))

;; ---------------------------------------------------------------- endpoints

(defn- lines [s] (vec (remove str/blank? (str/split-lines s))))

(defn- bad-request [problems]
  (throw (ex-info "invalid input" {:status 422 :body {:errors problems}})))

(defn- checked
  "PITFALL 4: MOVE truncates silently: 1234567 into PIC 9(5) becomes 34567, a 30-character name
  into PIC X(20) loses its tail. Validate against the program's own field definitions first."
  [pool values]
  (let [problems (cob/check-fields (:schema pool) values)]
    (if (seq problems) (bad-request problems) values)))

(defn loan [{:keys [loan]} body]
  (let [values (checked loan {:loan-request (select-keys body [:principal :annual-rate :years])})]
    (with-program loan 2000
      (fn [p]
        (let [log (with-out-str (cob/run p values))
              {:keys [return-code loan-result]} (cob/fields p)]
          ;; PITFALL 5: the program reports failure through RETURN-CODE, not an exception.
          (if (zero? return-code)
            {:status 200 :body (assoc loan-result :log (lines log))}
            {:status 422 :body {:error "the program rejected the request" :return-code return-code}}))))))

(defn- record
  "PITFALL 6: a COBOL input file is a fixed record layout, not CSV: REGION is columns 1-10 and the
  amount is 9 digits with an implied decimal point (PIC 9(7)V99), so 12.5 is written 000001250."
  [{:keys [region amount]}]
  (format "%-10.10s%09d" (str region) (.longValueExact (.movePointRight (bigdec amount) 2))))

(defn report [{:keys [report]} body]
  ;; PITFALL 7: ASSIGN TO "sales.txt" (or a DD_ environment variable, which is process-wide) would
  ;; make every concurrent request read and write the same file. The program assigns its files to
  ;; data items, and each request gets its own directory.
  (let [dir (Files/createTempDirectory "jobol-report" (make-array FileAttribute 0))
        in (io/file (str dir) "sales.txt")
        out (io/file (str dir) "report.txt")
        values (checked report {:in-path (str in) :out-path (str out)})]
    (try
      (spit in (str/join (map #(str (record %) "\n") (:sales body))))
      (with-program report 5000
        (fn [p]
          (let [log (with-out-str (cob/run p values))
                rc (:return-code (cob/fields p))]
            {:status (if (< rc 8) 200 500)
             :body {:return-code rc :report (lines (slurp out)) :log (lines log)}})))
      (finally
        (run! io/delete-file (reverse (file-seq (io/file (str dir)))))))))

(defn menu [{:keys [menu]} body]
  ;; PITFALL 8: an interactive program reads the keyboard. Here the keystrokes come with the request
  ;; and the screens go back as text. When the keystrokes run out, a menu loop would otherwise read
  ;; empty answers forever; run-screens stops it instead.
  (with-program menu 2000
    (fn [p]
      (try
        {:status 200 :body {:screens (cob/run-screens p (mapv str (:keys body)))}}
        (catch clojure.lang.ExceptionInfo e
          (if (= :input-exhausted (:type (ex-data e)))
            {:status 422 :body {:error "the program wanted more keystrokes"
                                :waiting-at (:origin (ex-data e))
                                :screens (:screens (ex-data e))}}
            (throw e)))))))

;; ---------------------------------------------------------------- HTTP plumbing

(defn- read-json [req]
  ;; PITFALL 9: JSON numbers must not pass through doubles: 0.1 + 0.2 is not 0.3, and COBOL
  ;; arithmetic is exact decimal. :bigdec keeps them as BigDecimals end to end.
  (some-> (:body req) slurp not-empty (json/read-str :key-fn keyword :bigdec true)))

(defn- respond [{:keys [status body]}]
  {:status status
   :headers {"Content-Type" "application/json"}
   :body (json/write-str body)})

(defn app [pools]
  (fn [{:keys [request-method uri] :as req}]
    (respond
     (try
       (let [handler (case [request-method uri]
                       [:post "/api/loan"] loan
                       [:post "/api/report"] report
                       [:post "/api/menu"] menu
                       nil)]
         (if handler
           (handler pools (read-json req))
           {:status 404 :body {:error "not found"}}))
       (catch clojure.lang.ExceptionInfo e
         (let [{:keys [status body origin]} (ex-data e)]
           ;; Runtime errors come back with the COBOL source line that failed.
           {:status (or status 500)
            :body (or body (cond-> {:error (ex-message e)} origin (assoc :at origin)))}))
       (catch Exception e
         {:status 400 :body {:error (str (.getSimpleName (class e)) ": " (ex-message e))}})))))

(defn start [{:keys [port pool-size] :or {port 8080 pool-size 4}}]
  (let [pools {:loan (make-pool "cobol/loan.cbl" {} pool-size)
               :report (make-pool "cobol/report.cbl" {} pool-size)
               :menu (make-pool "../menu.cbl" {} pool-size)}]
    (http/run-server (app pools) {:port port})))

(defn -main [& [port]]
  (start {:port (if port (parse-long port) 8080)})
  (println "jobol http wrapper on port" (or port 8080)))
