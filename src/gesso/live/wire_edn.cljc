(ns gesso.live.wire-edn
  "Decode one portable EDN value, never silently ignore a second value."
  (:require #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as edn])
            #?(:cljs [cljs.tools.reader.reader-types :as reader-types]))
  #?(:clj (:import [java.io PushbackReader StringReader])))

(defn read-one! [text]
  (let [input #?(:clj (PushbackReader. (StringReader. text))
                 :cljs (reader-types/string-push-back-reader text))
        eof #?(:clj (Object.) :cljs (js-obj))
        value (edn/read {:eof eof} input)]
    (when-not (and (not (identical? eof value))
                   (identical? eof (edn/read {:eof eof} input)))
      (throw (ex-info "Expected exactly one EDN value."
                      {:error/type ::invalid-envelope})))
    value))
