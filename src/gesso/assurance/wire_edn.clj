(ns gesso.assurance.wire-edn
  "Shared JVM print contract for existing assurance EDN wire formats.
   Does not canonicalize unordered values or validate EDN admissibility.")

(defmacro with-print-settings
  "Evaluate body with the historical readable wire print settings.
   Enclose canonical ordering as well as printing when a format needs it."
  [& body]
  `(binding [*print-length* nil
             *print-level* nil
             *print-readably* true
             *print-dup* false
             *print-meta* false
             *print-namespace-maps* true]
     ~@body))

(defn encode
  "Print a wire value without inheriting diagnostic print settings."
  [value]
  (with-print-settings (pr-str value)))
