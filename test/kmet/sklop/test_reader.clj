(ns kmet.sklop.test-reader
  "Read source files without loading them, for the self-containment guard.")

(defn read-ns-form
  "The ns form of the source file at PATH, or nil when the first form is not
   an ns form."
  [path _context]
  (let [form (read-string {:read-cond :allow :features #{:bb :clj}} (slurp path))]
    (when (and (seq? form) (= 'ns (first form))) form)))
