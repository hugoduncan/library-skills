#!/usr/bin/env bb

;; clj-async-profiler examples
;; Run with: bb examples.clj
;;
;; clj-async-profiler needs a JVM (JDK) with the attach API, so it cannot run
;; inside Babashka itself. This script uses babashka.process to launch a JVM via
;; the `clojure` CLI and evaluates the profiling code there.
;; Requires: clojure CLI, a JDK, Linux or macOS.

(ns examples
  (:require [babashka.process :refer [shell]]))

(def output-dir
  (str (System/getProperty "java.io.tmpdir") "/clj-async-profiler-examples"))

(def deps
  "{:deps {com.clojure-goes-fast/clj-async-profiler {:mvn/version \"1.9.0\"}}}")

(def jvm-code
  '(do
     (require '[clj-async-profiler.core :as prof])

     (defn section [s] (println (str "\n--- " s " ---")))

     (defn work [n] (reduce + (map #(* % %) (range n))))

     (prof/clear-results)

     (section "status before profiling")
     (print (prof/status))

     (section "list-event-types (silent)")
     (println (take 5 (prof/list-event-types {:silent? true})))

     (section "profile macro: CPU")
     (let [ret (prof/profile {:title "cpu: work"}
                 (dotimes [_ 300] (work 100000))
                 (work 10))]
       (println "body return value:" ret))

     (section "manual start/stop with alloc event")
     (prof/start {:event :alloc})
     (dotimes [_ 50] (into [] (map str) (range 50000)))
     (println "flamegraph:" (str (prof/stop {:title "alloc: map str"})))

     (section "stop when not running -> ex-info")
     (try (prof/stop)
          (catch clojure.lang.ExceptionInfo e
            (println "caught:" (str/trim (ex-message e)))))

     (section "second CPU run for diffgraph")
     (prof/profile {:title "cpu: work (bigger)"}
       (dotimes [_ 300] (work 200000)))

     (section "generate-diffgraph run 1 vs run 3")
     (println "diffgraph:" (str (prof/generate-diffgraph 1 3 {})))

     (section "diff of mismatched events -> ex-info")
     (try (prof/generate-diffgraph 1 2 {})
          (catch clojure.lang.ExceptionInfo e
            (println "caught:" (ex-message e) (ex-data e))))

     (section "re-render run 1 reversed, filtered, denoised via :transform")
     (println "flamegraph:"
              (str (prof/generate-flamegraph
                    1 {:title "cpu: reversed"
                       :transform #(str/replace % #"--\d+" "")
                       :config {:reverse true
                                :transforms [{:type :filter :what "user/work"}
                                             {:type :highlight :what "Numbers"
                                              :color "#ff8800"}]}})))

     (section "results")
     (doseq [f (sort (.list (java.io.File. (str (System/getProperty "clj-async-profiler.output-dir")
                                                "/clj-async-profiler/results"))))]
       (println " " f))
     (shutdown-agents)))

(println "=== clj-async-profiler examples ===")
(println "Output dir:" output-dir)

(shell "clojure"
       "-J-Djdk.attach.allowAttachSelf"
       "-J-XX:+UnlockDiagnosticVMOptions"
       "-J-XX:+DebugNonSafepoints"
       (str "-J-Dclj-async-profiler.output-dir=" output-dir)
       "-Sdeps" deps
       "-M" "-e" (str "(require '[clojure.string :as str]) "
                      (pr-str jvm-code)))

(println "\nOpen the HTML files above in a browser, or run (prof/serve-ui 8080) in a REPL.")
(println "=== done ===")
