;; tbd.runner — the CLI runner with the exit-code contract and the
;; selection/diagnostic modes the runner.edn + meta/*.feature files specify.
;; Thin over tbd's parse/run primitives; distinct from g/run! (which
;; faraday.bdd.run keeps and prints a flat report).
;;
;; run! takes STEP-DEFS (the consumer's [regex fn] vector — faraday.bdd.steps or
;; the dogfood defs) plus a spec-dir and optional target (a dir or one file),
;; and returns {:results [...] :counts {...} :exit n}. It prints nothing; the
;; caller prints via report/json-report and exits with :exit.
;;
;; -main is the ONE step-def-free entry: --check-triangulation only, exit 3.
;; Exit codes: 0 green, 1 scenario fail, 3 missing var, 4 missing step def.
(ns tbd.runner
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [tbd :as g]
            [tbd.triangulate :as tri]))

(defn feature-files
  "The .feature files under spec-dir, or under target when it is a dir or file."
  [spec-dir target]
  (if (and target (str/ends-with? target ".feature"))
    [target]
    (->> (file-seq (io/file (or target spec-dir)))
         (filter #(str/ends-with? (.getName ^java.io.File %) ".feature"))
         (map #(.getPath ^java.io.File %))
         (sort-by str))))

(defn- run-feature
  "Run one parsed feature's scenarios against step-defs; collect per-step
  results with file/line/scenario so diagnostics can name them."
  [step-defs f]
  (let [file (:file f)]
    (mapcat
      (fn [s]
        (let [instances (if (seq (:examples s)) (g/examples->rows (:examples s)) [{}])]
          (mapcat
            (fn [bindings]
              (map (fn [st]
                     (let [text (g/subst (:text st) bindings)
                           r (g/run-step step-defs text)]
                       {:file file :line (or (:line st) 0) :scenario (:name s)
                        :step text :status (:status r) :error (:error r)}))
                   (concat (:background f) (:steps s))))
            instances)))
      (:scenarios f))))

(defn run!
  "Run the .feature files under spec-dir (or target) against step-defs. Returns
  {:results [...] :counts {...} :exit n}; :exit 4 = an undefined step, 1 = a
  failing step, else 0. Pending steps do not fail."
  [step-defs spec-dir target]
  (let [files (feature-files spec-dir target)
        results (mapcat #(run-feature step-defs (g/parse-feature %)) files)
        counts (frequencies (map :status results))]
    {:results results :counts counts
     :exit (cond
             (pos? (count (filter #(= :undefined (:status %)) results))) 4
             (pos? (count (filter #(= :fail (:status %)) results))) 1
             :else 0)}))

(defn report
  "Print a human report for a run! result map."
  [r]
  (doseq [{:keys [file line scenario step status error]} (:results r)]
    (println (str "  " ({:pass "✓" :pending "-" :fail "✗" :undefined "?"} status) " " step))
    (when (= :fail status) (println (str "    FAIL: " error)))
    (when (= :undefined status)
      (println (str "    UNDEFINED: " (pr-str step) " (" file ":" line ")"))))
  (let [c (:counts r)]
    (println (str "TOTAL: " (:pass c 0) " covered, " (:pending c 0) " stubbed, "
                  (:fail c 0) " fail, " (:undefined c 0) " undefined"))))

;; -- a dependency-free JSON writer for the failure report --------------------
(defn- jstr [s] (str "\"" (str/replace (str s) "\"" "\\\"") "\""))

(defn- json-failure [m]
  (str "{\"kind\":" (jstr (name (:status m)))
       ",\"file\":" (jstr (:file m))
       ",\"line\":" (:line m)
       ",\"scenario\":" (jstr (:scenario m))
       ",\"step\":" (jstr (:step m))
       (when (:error m) (str ",\"error\":" (jstr (:error m))))
       "}"))

(defn json-report
  "Print a run! result as one JSON object: {\"exit\":n,\"failures\":[...]}."
  [r]
  (let [fs (filter #(#{:fail :undefined} (:status %)) (:results r))]
    (println (str "{\"exit\":" (:exit r)
                  ",\"failures\":[" (str/join "," (map json-failure fs)) "]}"))))

(defn -main [& args]
  ;; The only step-def-free operation: triangulation check. (Running scenarios
  ;; needs the consumer's step-defs, which is run!/report/json-report.)
  (let [target (first (remove #(str/starts-with? % "--") args))
        spec-dir (if (and target (str/ends-with? target ".feature")) "." (or target "spec"))]
    (when (some #(= % "--check-triangulation") args)
      (let [{:keys [missing ok]} (tri/check! spec-dir)]
        (if ok
          (println "triangulate: OK")
          (do
            (doseq [{:keys [file line kind target]} missing]
              (println (str "missing " kind " " target " (" file ":" line ")")))
            (System/exit 3)))))))
