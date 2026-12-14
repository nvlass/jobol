(ns jobol.options
  "Compiler switches for behaviour that differs between COBOL compilers."
  (:require [clojure.string :as str]))

(def switches
  {:format {:values #{:auto :fixed :free}
           :default :auto
           :doc (str "Source format. auto: fixed when every line has an indicator in column 7 and most have digits or "
                     "spaces in columns 1-6, else free. fixed (IBM): columns 1-6 sequence, 7 indicator, 8-72 code. "
                     "free: no columns.")}
   :tab-width {:values (set (range 1 13))
               :default 8
               :doc "Columns between tab stops, for source that contains tabs (GnuCOBOL's -ftab-width)."}
   :accept {:values #{:truncate-move :characters}
            :default :truncate-move
            :doc (str "ACCEPT into a numeric DISPLAY item. truncate-move (GnuCOBOL): the input is cut to the item's size, "
                      "then MOVEd as a number, so \"42\" into 9(5) is 00042. characters (IBM, strict COBOL-85): the "
                      "characters are stored left-justified with no conversion, so \"42\" is \"42   \".")}})

(defn defaults [] (update-vals switches :default))

(defn resolve-options
  "The defaults with the given switches applied; an unknown switch or value is an error."
  [opts]
  (doseq [[k v] opts]
    (let [{:keys [values]} (or (switches k)
                               (throw (ex-info (str "Unknown compiler switch " (name k) " (known: "
                                                    (str/join ", " (map name (keys switches))) ")")
                                               {:type :usage})))]
      (when-not (values v)
        (throw (ex-info (str "Switch " (name k) " cannot be " (str/replace (str v) ":" "") " (one of: "
                             (str/join ", " (map #(str/replace (str %) ":" "") (sort-by str values))) ")")
                        {:type :usage})))))
  (merge (defaults) opts))

(defn parse-switch
  "\"accept=characters\" -> [:accept :characters]."
  [^String s]
  (let [[k v] (str/split s #"=" 2)]
    (when (str/blank? v) (throw (ex-info (str "A switch is name=value, not " s) {:type :usage})))
    [(keyword k) (if (re-matches #"[0-9]+" v) (parse-long v) (keyword v))]))
